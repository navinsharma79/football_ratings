# =============================================================================
# 49_preseason_injury_fade.R
# Preseason model (user, 2026-12-09): two builds on the adopted two-season base.
# 1. Injury-adjusted last season. s−1's rating was produced by whoever was
#    available; a team that lost key non-QB players for long stretches is
#    better than its rating if they come back. From s−1 play-by-play (no
#    roster data: nflverse rosters leak, see R/48):
#      players with t in t's first game of s−1 (QB excluded: qbp compares
#      this year's starter with last year's QB play); value/game
#      v = Σ value / (games + 8) (R/25 production, shrunk to 0);
#      missed = t's games − games credited; normal = league mean missed
#      fraction among such players;
#      inj_unit = Σ v × (missed − normal × team games) / team games
#    Who returns: (a) all of them (fully preseason); (b) only players
#    credited in t's first game of s (game-day active list, as R/48).
#    A game without a stat credit counts as missed, which overstates misses
#    for depth players (28% of games); "key" versions use only each team's
#    top 3 offensive / top 6 defensive players by v, for whom no credit
#    almost always means they did not play.
# 2. Smooth fade. One blend over weeks 1-17 instead of per-bucket fits:
#      margin ~ pre + pre·h(n) + xepa + xepa·h(n) + qbv + qbc + home,
#      n = games played before this one, h(n) = K/(K + n)
#    (7 weights vs ~20). K chosen in an inner LOSO over the other seasons.
# Output: data/processed/preseason_injury_fade_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
NV <- file.path(PROJ_ROOT, "data", "external", "nflverse")
qbs <- suppressWarnings(read_parquet(file.path(NV, "players.parquet"))) |> filter(position %in% "QB") |> pull(gsis_id)

# --- player-game participation and value (as R/25 / R/48) ------------------------------------------------
DEFC <- c("sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id", "interception_player_id",
          "pass_defense_1_player_id", "pass_defense_2_player_id", "forced_fumble_player_1_player_id", "forced_fumble_player_2_player_id")
TACK <- c("solo_tackle_1_player_id", "solo_tackle_2_player_id", "assist_tackle_1_player_id", "assist_tackle_2_player_id",
          "assist_tackle_3_player_id", "assist_tackle_4_player_id", "tackle_with_assist_1_player_id", "tackle_with_assist_2_player_id")
raw <- map_dfr(2001:2015, \(y) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", y)),
      col_select = any_of(c("game_id", "play_id", "season", "season_type", "week", "posteam", "defteam", "play_type", "epa",
                            "complete_pass", "receiver_player_id", "rusher_player_id", DEFC, TACK))) |>
  filter(season_type == "REG", play_type %in% c("pass", "run"), !is.na(epa), !is.na(posteam)))
lgx <- raw |> group_by(season) |> summarise(lg_run = mean(epa[play_type == "run"]), lg_catch = mean(epa[complete_pass %in% 1]))
off_pg <- bind_rows(
    raw |> filter(play_type == "run", !is.na(rusher_player_id), !rusher_player_id %in% qbs) |> transmute(season, week, game_id, team = posteam, pid = rusher_player_id, epa, kind = "run"),
    raw |> filter(complete_pass %in% 1, !is.na(receiver_player_id), !receiver_player_id %in% qbs) |> transmute(season, week, game_id, team = posteam, pid = receiver_player_id, epa, kind = "catch")) |>
  left_join(lgx, by = "season") |> mutate(v = epa - ifelse(kind == "run", lg_run, lg_catch)) |>
  group_by(season, week, game_id, team, pid) |> summarise(v = sum(v), .groups = "drop")
dcr <- raw |> select(season, game_id, play_id, epa, all_of(DEFC)) |> pivot_longer(all_of(DEFC), values_to = "pid") |> filter(!is.na(pid)) |>
  distinct(season, game_id, play_id, epa, pid) |> group_by(play_id, game_id) |> mutate(share = 1 / n()) |> ungroup()
def_pres <- raw |> select(season, week, game_id, team = defteam, all_of(c(DEFC, TACK))) |> pivot_longer(-c(season, week, game_id, team), values_to = "pid") |>
  filter(!is.na(pid)) |> distinct(season, week, game_id, team, pid)
def_pg <- def_pres |> left_join(dcr |> group_by(season, game_id, pid) |> summarise(v = sum(-epa * share), .groups = "drop"), by = c("season", "game_id", "pid")) |>
  mutate(v = coalesce(v, 0))
tg <- bind_rows(raw |> distinct(season, week, game_id, team = posteam), raw |> distinct(season, week, game_id, team = defteam)) |> distinct()
rm(raw, dcr, def_pres); invisible(gc())
first_wk <- tg |> group_by(season, team) |> summarise(w1 = min(week), n_games = n(), .groups = "drop")
PGS <- list(off = off_pg, def = def_pg)

inj <- imap_dfr(PGS, function(pg, unit) {
  # players with t in t's first game of the season, their games and value
  base <- pg |> inner_join(first_wk, by = c("season", "team")) |> filter(week == w1) |> distinct(season, team, pid)
  pl <- pg |> semi_join(base, by = c("season", "team", "pid")) |> group_by(season, team, pid) |> summarise(g = n(), sv = sum(v), .groups = "drop") |>
    left_join(first_wk, by = c("season", "team")) |> mutate(v = sv / (g + 8), missed = n_games - g)
  normal <- pl |> group_by(season) |> summarise(norm = mean(missed / n_games))
  pl <- pl |> group_by(season, team) |> mutate(key = rank(-v, ties.method = "first") <= (if (unit == "off") 3 else 6)) |> ungroup()
  nk <- pl |> filter(key) |> group_by(season) |> summarise(norm_k = mean(missed / n_games))
  pl |> left_join(normal, by = "season") |> left_join(nk, by = "season") |> mutate(unit = unit, xs = missed - norm * n_games, xs_k = ifelse(key, missed - norm_k * n_games, 0))
})
cat(sprintf("Key players missed %.1f%% of games (offense) and %.1f%% (defense)\n",
  100 * mean((inj$missed / inj$n_games)[inj$key & inj$unit == "off"]), 100 * mean((inj$missed / inj$n_games)[inj$key & inj$unit == "def"])))
cat(sprintf("Players with their team from game 1: %.1f offense, %.1f defense per team-season; missed %.1f%% of games on average\n",
  sum(inj$unit == "off") / n_distinct(paste(inj$season[inj$unit == "off"], inj$team[inj$unit == "off"])),
  sum(inj$unit == "def") / n_distinct(paste(inj$season[inj$unit == "def"], inj$team[inj$unit == "def"])), 100 * mean(inj$missed / inj$n_games)))
back <- bind_rows(map(PGS, \(pg) pg |> inner_join(first_wk, by = c("season", "team")) |> filter(week == w1) |> distinct(season, team, pid))) |> distinct()  # first-game players of each season
INJ <- inj |> mutate(target = season + 1) |>
  left_join(back |> transmute(target = season, team, pid, back_same = TRUE), by = c("target", "team", "pid")) |>
  mutate(back_same = coalesce(back_same, FALSE)) |>
  group_by(season = target, team, unit) |>
  summarise(all = sum(v * xs) / first(n_games), ret = sum(v * xs * back_same) / first(n_games),
            key = sum(v * xs_k) / first(n_games), keyret = sum(v * xs_k * back_same) / first(n_games), .groups = "drop") |>
  pivot_wider(names_from = unit, values_from = c(all, ret, key, keyret), names_glue = "inj_{.value}_{unit}", values_fill = 0) |>
  group_by(season) |> mutate(across(starts_with("inj_"), \(x) (x - mean(x)) / sd(x))) |> ungroup()
cat(sprintf("Missing-value terms: r(all, returning only) offense %.2f, defense %.2f\n", cor(INJ$inj_all_off, INJ$inj_ret_off), cor(INJ$inj_all_def, INJ$inj_ret_def)))
yy <- INJ |> left_join(PRI |> select(season, team, p_tot), by = c("season", "team")) |> left_join(PRI |> transmute(season = season - 1, team, nxt = p_tot), by = c("season", "team")) |> filter(!is.na(nxt), !is.na(p_tot))
pr <- \(v) cor(resid(lm(nxt ~ p_tot, yy)), resid(lm(reformulate("p_tot", v), yy)))
cat("Partial r with this season's rating given last season's:", paste(grep("^inj_", names(INJ), value = TRUE), round(map_dbl(grep("^inj_", names(INJ), value = TRUE), pr), 3), sep = " ", collapse = "; "), "\n")

difI <- function(v) { h <- G |> select(season, team = home_team) |> left_join(INJ, by = c("season", "team")); a <- G |> select(season, team = away_team) |> left_join(INJ, by = c("season", "team"))
  coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
for (v in grep("^inj_", names(INJ), value = TRUE)) G[[v]] <- difI(v)
G$inj1_all <- G$inj_all_off + G$inj_all_def; G$inj1_ret <- G$inj_ret_off + G$inj_ret_def        # one-weight sums (names distinct from spec names)
G$inj1_key <- G$inj_key_off + G$inj_key_def; G$inj1_keyret <- G$inj_keyret_off + G$inj_keyret_def
B2 <- c("p_xepa", "p2_tot", "qbp")
SPECS <- list(base = B2, inj_all = c(B2, "inj_all_off", "inj_all_def"), inj_ret = c(B2, "inj_ret_off", "inj_ret_def"),
              inj_all_1w = c(B2, "inj1_all"), inj_ret_1w = c(B2, "inj1_ret"),
              inj_key = c(B2, "inj_key_off", "inj_key_def"), inj_key_1w = c(B2, "inj1_key"), inj_keyret_1w = c(B2, "inj1_keyret"))
stopifnot(!any(names(SPECS) %in% names(G)))           # spec outputs must not overwrite features
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients (points per sd of missing value)")
for (n in names(FA)) cat(sprintf("%-11s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
for (n in names(SPECS)) { G[[paste0("pre_", n)]] <- FA[[n]]$pred; G[[n]] <- stageB(FA[[n]]$pred) }

# --- 2. smooth fade ----------------------------------------------------------------------------------------
G <- G |> group_by(season, home_team) |> ungroup()
gp <- bind_rows(G |> transmute(game_id, season, week, team = home_team), G |> transmute(game_id, season, week, team = away_team)) |>
  group_by(season, team) |> arrange(week, .by_group = TRUE) |> mutate(n = row_number() - 1) |> ungroup()
G$n <- (gp$n[match(paste(G$game_id, G$home_team), paste(gp$game_id, gp$team))] + gp$n[match(paste(G$game_id, G$away_team), paste(gp$game_id, gp$team))]) / 2
KS <- c(1, 2, 4, 8, 16)
smooth_X <- function(pre, K) { h <- K / (K + G$n); cbind(pre = pre, pre_h = pre * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
smooth_fit <- function(pre) {
  pred <- numeric(nrow(G)); ks <- numeric(length(SEAS))
  for (j in seq_along(SEAS)) { s <- SEAS[j]; tr <- G$season != s
    inner <- map_dbl(KS, function(K) { X <- smooth_X(pre, K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & G$season != i; b <- G$season == i; cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) })
    K <- KS[which.max(inner)]; ks[j] <- K; X <- smooth_X(pre, K)
    cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; te <- G$season == s; pred[te] <- X[te, colnames(X) != "home"] %*% cf[colnames(X) != "home"] }
  list(pred = pred, K = ks)
}
SM <- smooth_fit(G$pre_base); G$smooth_base <- SM$pred
cat("Smooth fade: K picked per held-out season:", paste(SM$K, collapse = " "), "\n")
Kf <- as.numeric(names(which.max(table(SM$K)))); Xf <- smooth_X(G$pre_base, Kf); cff <- lm.fit(Xf, G$margin)$coefficients
cat(sprintf("Full-data fit (K = %g): preseason weight = %.2f + %.2f·h(n), xEPA weight = %.2f + %.2f·h(n)\n", Kf, cff["pre"], cff["pre_h"], cff["xepa"], cff["xepa_h"]))
cat("Implied weights by games played:\n")
print(tibble(n = c(0, 1, 3, 5, 7, 9, 12, 15)) |> mutate(h = Kf / (Kf + n), pre_w = cff["pre"] + cff["pre_h"] * h, xepa_w = ifelse(n == 0, NA, cff["xepa"] + cff["xepa_h"] * h)) |>
  mutate(across(where(is.double), \(x) round(x, 2))))
for (n in c("inj_all_1w", "inj_ret_1w")) G[[paste0("smooth_", n)]] <- smooth_fit(G[[paste0("pre_", n)]])$pred

# --- scoring ---------------------------------------------------------------------------------------------
sc <- make_scorer(G, all_label = "1-17"); sc2 <- make_scorer(G |> filter(week >= 2), all_label = "2-17")
M <- c(paste0("pre_", names(SPECS)), names(SPECS), "smooth_base", "smooth_inj_all_1w", "smooth_inj_ret_1w", "spread_line")
tab <- bind_rows(map_dfr(M, sc$summ), sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"), sc$summ("smooth_base", nf_seasons, "smooth_base (2009-15)"))
cli::cli_h1("Injury-adjusted last season and smooth fade, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(tab), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")),
                   map(setdiff(names(SPECS), "base"), \(n) sc$pair(n, "base")),
                   sc$pair("smooth_base", "base"), sc$pair("smooth_inj_all_1w", "smooth_base"), sc$pair("smooth_inj_ret_1w", "smooth_base"),
                   sc$pair("smooth_base", "spread_line"), sc$pair("smooth_base", "nfelo_live", nf_seasons) |> mutate(b = "nfelo_live (2009-15)"))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "9-12", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("Weeks 2-17 (returning-player version uses first-game participants)")
print(bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc2$pair(paste0("pre_", n), "pre_base"))) |> filter(bucket == "2-17") |> mutate(across(where(is.double), \(x) round(x, 4))))
write_parquet(G, file.path(PROJ_ROOT, "data", "processed", "preseason_injury_fade_dev.parquet"))
cli::cli_alert_success("Wrote preseason_injury_fade_dev.parquet")
