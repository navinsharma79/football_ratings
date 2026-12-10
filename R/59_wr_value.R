# =============================================================================
# 59_wr_value.R
# WR/TE value on the longer sample (follow-up to R/56, 2026-12-10).
# R/56 found WR/TE per-target stats partly travel with the player (year to
# year r 0.15 for movers vs 0.33 for stayers) and a small team effect of
# the change in receiver quality (t 2.0), but on 2010-15 only because
# incomplete passes had no receiver ids in 2003-08. R/58 recovers those ids
# from the play descriptions (99.98% agreement where nflverse has them).
# Here:
#   1. WR/TE reliability and year to year (stayers vs movers) on 2001-15
#   2. team offense in s ~ offense in s−1 + change in WR/TE quality,
#      2003-15 (13 seasons), RB alongside as in R/56
#   3. the change in WR/TE quality as a term in the preseason rating
#      (stage A, adopted two-season base p_xepa + p2_tot + qbp) and through
#      the adopted smooth fade; scored on DEV 2003-15
# Theory: last season's rating credits the receivers the team had. When
# better (worse) receivers arrive or leave, the rating misses the change;
# the QB term already handles the passer. Quality = opp-adjusted EPA per
# target over s−2..s−1, shrunk to league average with K from the split-half
# reliability; rookies and unknowns at average. Roster in s = receivers
# credited with a target in the team's first game (honest roster; see the
# nflverse roster leak note), weighted by their s−1 targets (min 10); the
# old roster = s−1 targets.
# Output: data/processed/wr_value_dev.parquet (team-season deltas)
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
BF <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "target_backfill_dev.parquet")) |> mutate(play_id = as.numeric(play_id))
P <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "dev_plays.parquet")) |>
  select(season, week, game_id, play_id, posteam, defteam, play_type, qb_scramble, qb_kneel, sack, rusher_player_id, receiver_player_id,
         epa, success, yards_gained, complete_pass, cp) |> collect() |>
  mutate(play_id = as.numeric(play_id)) |> left_join(BF, by = c("game_id", "play_id")) |>
  mutate(receiver_player_id = coalesce(receiver_player_id, receiver_bf))
stopifnot(all(P$season %in% DEV_SEASONS))
POS <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |> select(id = gsis_id, position) |> filter(!is.na(id)) |> distinct(id, .keep_all = TRUE)
z <- \(x) coalesce(as.numeric(x), 0)

RU <- P |> filter(play_type == "run", z(qb_scramble) == 0, z(qb_kneel) == 0, !is.na(rusher_player_id), !is.na(epa)) |>
  left_join(POS, by = c("rusher_player_id" = "id")) |> filter(position %in% c("RB", "FB")) |>
  group_by(season, defteam) |> mutate(epa_adj = epa - mean(epa)) |> ungroup() |>
  transmute(season, week, game_id, team = posteam, id = rusher_player_id, epa = epa_adj)
TG <- P |> filter(play_type == "pass", z(sack) == 0, !is.na(receiver_player_id), !is.na(epa)) |>
  left_join(POS, by = c("receiver_player_id" = "id")) |> filter(position %in% c("WR", "TE")) |>
  group_by(season, defteam) |> mutate(epa_adj = epa - mean(epa)) |> ungroup() |>
  transmute(season, week, game_id, team = posteam, id = receiver_player_id, comp = z(complete_pass), epa = epa_adj, success = z(success),
            cox = ifelse(!is.na(cp), comp - cp, NA))
cat("WR/TE targets per season (incompletions share):\n")
print(TG |> group_by(season) |> summarise(targets = n(), inc_share = round(mean(comp == 0), 3)) |> pivot_wider(names_from = season, values_from = c(targets, inc_share)) |> t() |> head(30) |> t(), width = 250)

# --- 1. reliability and year to year -----------------------------------------------------------------------
half_r <- function(d, v, minh) { x <- d |> filter(!is.na(.data[[v]])) |> mutate(h = week %% 2) |> group_by(season, id, h) |> summarise(m = mean(.data[[v]]), n = n(), .groups = "drop") |>
  pivot_wider(names_from = h, values_from = c(m, n)) |> filter(n_0 >= minh, n_1 >= minh)
  r <- cor(x$m_0, x$m_1); nb <- mean(c(x$n_0, x$n_1)); tibble(stat = v, players = nrow(x), n_half = round(nb), r_split = r, K = nb * (1 - r) / r) }
ps <- function(d, v, min_n) d |> filter(!is.na(.data[[v]])) |> group_by(season, id) |> summarise(team = names(which.max(table(team))), m = mean(.data[[v]]), n = n(), .groups = "drop") |> filter(n >= min_n)
yoy <- function(d, v, min_n) { x <- ps(d, v, min_n); y <- x |> inner_join(x |> mutate(season = season - 1), by = c("season", "id"), suffix = c("", "_nx")); st <- y$team == y$team_nx
  tibble(stat = v, r_all = cor(y$m, y$m_nx), r_stayed = cor(y$m[st], y$m_nx[st]), r_moved = cor(y$m[!st], y$m_nx[!st]), stayed = sum(st), moved = sum(!st)) }
periods <- list(`2001-15` = 2001:2015, `2003-08 (backfilled)` = 2003:2008, `2009-15` = 2009:2015)
cli::cli_h1("1. WR/TE per-target stats")
REL <- imap_dfr(periods, \(ss, p) map_dfr(c("epa", "success", "cox"), \(v) half_r(TG |> filter(season %in% ss), v, 25)) |> mutate(period = p))
print(REL |> mutate(across(c(r_split, K), \(x) round(x, 3))), n = Inf, width = 200)
YOY <- imap_dfr(periods, \(ss, p) map_dfr(c("epa", "success", "cox"), \(v) yoy(TG |> filter(season %in% ss), v, 40)) |> mutate(period = p))
print(YOY |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)

# --- 2. team level ---------------------------------------------------------------------------------------------
K_WR <- REL$K[REL$period == "2001-15" & REL$stat == "epa"]
K_RB <- 290                                                                    # R/56 split-half, RB EPA/carry
val_tab <- function(d, K, s) d |> filter(season %in% (s - 2):(s - 1)) |> group_by(id) |>
  summarise(v = sum(epa) / (n() + K), o_prev = sum(season == s - 1), .groups = "drop")
team_games <- P |> filter(!is.na(posteam)) |> distinct(season, posteam, game_id, week) |> group_by(season, posteam) |> arrange(week, .by_group = TRUE) |> mutate(k = row_number()) |> ungroup()
skill_delta <- function(d, K, seasons, k = 1, wmin = 10) map_dfr(seasons, function(s) {
  vt <- val_tab(d, K, s)
  old <- d |> filter(season == s - 1) |> count(team, id, name = "o") |> left_join(vt, by = "id") |> group_by(team) |> summarise(old = sum(o * coalesce(v, 0)) / sum(o))
  gk <- team_games |> filter(season == s, k == !!k)
  new <- d |> filter(season == s, game_id %in% gk$game_id) |> distinct(team, id) |> left_join(vt, by = "id") |>
    mutate(w = pmax(coalesce(o_prev, 0), wmin)) |> filter(w > 0) |> group_by(team) |> summarise(new = sum(w * coalesce(v, 0)) / sum(w), returning = mean(!is.na(v) & coalesce(o_prev, 0) > 0))
  old |> inner_join(new, by = "team") |> mutate(season = s, delta = new - old)
})
TD_WR <- skill_delta(TG, K_WR, 2003:2015); TD_RB <- skill_delta(RU, K_RB, 2003:2015)
team_off <- P |> filter(play_type %in% c("pass", "run"), !is.na(epa)) |> group_by(season, defteam) |> mutate(e = epa - mean(epa)) |> ungroup() |>
  group_by(season, team = posteam) |> summarise(off = mean(e), .groups = "drop")
TT <- team_off |> mutate(season = season + 1) |> rename(off_prev = off) |> inner_join(team_off, by = c("season", "team")) |>
  inner_join(TD_WR |> select(season, team, d_wr = delta, wr_new = new, wr_old = old), by = c("season", "team")) |>
  left_join(TD_RB |> select(season, team, d_rb = delta), by = c("season", "team"))
fit_one <- function(d, terms, label) { m <- lm(reformulate(c("off_prev", terms), "off"), d); s <- summary(m)$coefficients
  loso <- map_dbl(unique(d$season), \(yr) { tr <- d$season != yr; a <- lm(off ~ off_prev, d[tr, ]); b <- lm(reformulate(c("off_prev", terms), "off"), d[tr, ])
    c(cor(predict(b, d[!tr, ]), d$off[!tr]) - cor(predict(a, d[!tr, ]), d$off[!tr])) })
  tibble(model = label, n = nrow(d), term = terms, coef_per_sd = s[terms, 1] * map_dbl(terms, \(t) sd(d[[t]])), t = s[terms, 3], loso_dr = mean(loso)) }
cli::cli_h1("2. Team offense (opp-adjusted EPA/play) ~ last season + change in WR/TE quality, K_WR {round(K_WR)}")
print(bind_rows(fit_one(TT, "d_wr", "WR/TE 2003-15"), fit_one(TT |> filter(season <= 2008), "d_wr", "WR/TE 2003-08"),
                fit_one(TT |> filter(season >= 2010), "d_wr", "WR/TE 2010-15"), fit_one(TT, c("d_wr", "d_rb"), "WR + RB 2003-15"),
                fit_one(TT, c("wr_new", "wr_old"), "new and old rosters 2003-15")) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
cat(sprintf("sd offense %.3f, sd d_wr %.4f; r(d_wr, off_prev) %.3f\n", sd(TT$off), sd(TT$d_wr), cor(TT$d_wr, TT$off_prev)))

# --- 3. preseason rating ----------------------------------------------------------------------------------------
side <- function(tbl, v) { h <- G |> select(season, team = home_team) |> left_join(tbl, by = c("season", "team")); a <- G |> select(season, team = away_team) |> left_join(tbl, by = c("season", "team"))
  coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
G$d_wr <- side(TT, "d_wr") / sd(TT$d_wr); G$d_rb <- side(TT, "d_rb") / sd(TT$d_rb, na.rm = TRUE)
B2 <- c("p_xepa", "p2_tot", "qbp")
SPECS <- list(base = B2, wr = c(B2, "d_wr"), rb = c(B2, "d_rb"), wr_rb = c(B2, "d_wr", "d_rb"))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients (points per sd of the team-level delta), all seasons")
for (n in names(FA)) cat(sprintf("%-6s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
for (n in names(SPECS)) { G[[paste0("pre_", n)]] <- FA[[n]]$pred; G[[paste0("blend_", n)]] <- stageB_smooth(FA[[n]]$pred) }
sc <- make_scorer(G, all_label = "1-17")
cli::cli_h1("3. WR/TE change in the preseason rating, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(map_dfr(c(paste0("pre_", names(SPECS)), paste0("blend_", names(SPECS))), sc$summ)), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")), map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("blend_", n), "blend_base")))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)

# --- 4. leak check and level spec --------------------------------------------------------------------------------
# The roster comes from receivers targeted in the team's first game, the same game that week 1 scores. Who gets a
# target depends on that game's script (trailing teams spread the ball), so week 1 may be flattered. Check: build the
# roster from game 2 instead; if the gain follows the roster's game (week 2 up, week 1 down), it is a leak. Also
# wmin = 0: receivers without s−1 targets drop out, so a target in game 1 only marks a known receiver as present.
G$wk <- G$week
dvar <- function(k, wmin, col = "delta") { td <- skill_delta(TG, K_WR, 2003:2015, k = k, wmin = wmin) |> mutate(level = new)
  x <- side(td, col); x / sd(x) }
G$d_wr_g2 <- dvar(2, 10); G$d_wr_w0 <- dvar(1, 0); G$wr_new <- dvar(1, 10, "level"); G$wr_new_g2 <- dvar(2, 10, "level")
S4 <- list(base = B2, g1 = c(B2, "d_wr"), g2 = c(B2, "d_wr_g2"), g1_w0 = c(B2, "d_wr_w0"), lvl_g1 = c(B2, "wr_new"), lvl_g2 = c(B2, "wr_new_g2"))
P4 <- map(S4, \(x) stageA(x)$pred)
set.seed(59)
wk_d <- function(a, w) { i <- which(G$wk == w); ss <- unique(G$season[i])
  d0 <- cor(P4[[a]][i], G$margin[i]) - cor(P4$base[i], G$margin[i])
  bs <- replicate(1000, { b <- unlist(lapply(sample(ss, replace = TRUE), \(s) i[G$season[i] == s])); cor(P4[[a]][b], G$margin[b]) - cor(P4$base[b], G$margin[b]) })
  sprintf("%+.4f [%+.3f, %+.3f]", d0, quantile(bs, .05), quantile(bs, .95)) }
cli::cli_h1("4. Leak check: preseason rating Δr vs base by week, roster from game 1 vs game 2 (90% season bootstrap)")
print(tibble(spec = names(S4)[-1]) |> mutate(wk1 = map_chr(spec, \(a) wk_d(a, 1)), wk2 = map_chr(spec, \(a) wk_d(a, 2)), wk3 = map_chr(spec, \(a) wk_d(a, 3)),
  wk4_17 = map_chr(spec, \(a) { i <- G$wk >= 4; sprintf("%+.4f", cor(P4[[a]][i], G$margin[i]) - cor(P4$base[i], G$margin[i])) })), width = 200)
cat(sprintf("r(d_wr from game 1, from game 2) %.3f; r(g1, g1 wmin 0) %.3f\n", cor(G$d_wr, G$d_wr_g2), cor(G$d_wr, G$d_wr_w0)))
write_parquet(TT, file.path(PROJ_ROOT, "data", "processed", "wr_value_dev.parquet"))
cli::cli_alert_success("Wrote wr_value_dev.parquet")
