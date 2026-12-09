# =============================================================================
# 48_player_model.R
# Preseason model: quality-weighted roster and draft capital (user, 2026-12-09).
# Player model (non-QB), one regression per group, three separable parts
# (user: age and draft as separate models; estimated jointly so age and
# experience don't double count):
#   track record  decayed past value/game × reliability (as in 25_player_value)
#   age           age, age² around 27 (veteran curve)
#   draft         Fitzgerald-Spielberger pick value (OTC chart via nflverse
#                 nfldata, /3000) × experience year (1, 2, 3, 4+), plus year
#                 main effects: the development curve (user: rookies take
#                 years, e.g. a high pick improving each year to year 3)
# Groups and value/game (from play-by-play, as in R/25):
#   off  RB/WR/TE: Σ(EPA − league mean) on rushes and catches
#   def  credited −EPA on sacks, INTs, passes defensed, forced fumbles
#   (no OL production measure)
# Target: value/game in season s, players with ≥ 4 games, WLS by games,
# coefficients LOSO by season. Chart check: FS vs Stuart vs log(pick).
# Team terms (pre-week-1, QB-free), from t's week-1 roster in s:
#   talent_off / talent_def  Σ of the top 5 / top 11 predicted value/game
#                            among rostered players by unit (z within season)
#   talent change            minus the same for t's week-1 roster in s−1
#   dc0..dc3                 FS value of players drafted 0-3 years before s
#                            still on t's roster (all non-QB positions incl.
#                            OL): multi-season draft capital (user)
# Roster source. nflverse weekly rosters LEAK: among players who played
# week 1, the week-1 roster lists as active 96% of those still playing for
# the team in week 14+ but ~20% of those who weren't (statuses reflect later
# events). Main source is therefore "played": players credited with a rush,
# catch, tackle, sack, INT, pass defensed or forced fumble in t's first game
# of s (the active list is public 90 minutes before kickoff; in-game
# leakage into week 1 itself is small, and weeks 2-17 are scored too).
# The nflverse week-1 roster (ACT/INA/SUS/PUP/NON, and with IR) is kept
# only to show the size of the leak.
# Stage A/B from 46 on the adopted two-season base.
# Output: data/processed/player_model_dev.parquet, player_model_team_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
NV <- file.path(PROJ_ROOT, "data", "external", "nflverse")
TEAM_MAP <- c(OAK = "LV", SD = "LAC", STL = "LA", ARZ = "ARI", BLT = "BAL", CLV = "CLE", HST = "HOU", SL = "LA", JAC = "JAX")
fix_team <- \(x) ifelse(x %in% names(TEAM_MAP), TEAM_MAP[x], x)
qa <- \(f) suppressWarnings(read_parquet(f))
YR <- 2001:2015

dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "draft_values", "draft_values.csv"), show_col_types = FALSE)
fs_val <- \(pk) { v <- dv$otc[match(pk, dv$pick)] / 3000; ifelse(is.na(pk), 0, coalesce(v, min(dv$otc) / 3000)) }
st_val <- \(pk) { v <- dv$stuart[match(pk, dv$pick)] / 34.6; ifelse(is.na(pk), 0, coalesce(v, 0)) }
plx <- qa(file.path(NV, "players.parquet")) |>
  transmute(pid = gsis_id, pos = position, birth = as.Date(birth_date), pick = as.numeric(draft_pick),
            first = as.integer(coalesce(as.numeric(rookie_season), as.numeric(draft_year)))) |> distinct(pid, .keep_all = TRUE)

# --- player-game production (as R/25) ----------------------------------------------------------------
DEFC <- c("sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id", "interception_player_id",
          "pass_defense_1_player_id", "pass_defense_2_player_id", "forced_fumble_player_1_player_id", "forced_fumble_player_2_player_id")
TACK <- c("solo_tackle_1_player_id", "solo_tackle_2_player_id", "assist_tackle_1_player_id", "assist_tackle_2_player_id",
          "assist_tackle_3_player_id", "assist_tackle_4_player_id", "tackle_with_assist_1_player_id", "tackle_with_assist_2_player_id")
raw <- map_dfr(YR, \(y) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", y)),
      col_select = any_of(c("game_id", "play_id", "season", "season_type", "posteam", "defteam", "play_type", "epa",
                            "complete_pass", "receiver_player_id", "rusher_player_id", DEFC, TACK))) |>
  filter(season_type == "REG", play_type %in% c("pass", "run"), !is.na(epa), !is.na(posteam)))
qbs <- plx$pid[plx$pos %in% "QB"]
lgx <- raw |> group_by(season) |> summarise(lg_run = mean(epa[play_type == "run"]), lg_catch = mean(epa[complete_pass %in% 1]))
off_pg <- bind_rows(
    raw |> filter(play_type == "run", !is.na(rusher_player_id), !rusher_player_id %in% qbs) |> transmute(season, game_id, team = posteam, pid = rusher_player_id, epa, kind = "run"),
    raw |> filter(complete_pass %in% 1, !is.na(receiver_player_id)) |> transmute(season, game_id, team = posteam, pid = receiver_player_id, epa, kind = "catch")) |>
  left_join(lgx, by = "season") |> mutate(v = epa - ifelse(kind == "run", lg_run, lg_catch)) |>
  group_by(season, game_id, team, pid) |> summarise(v = sum(v), .groups = "drop")
dcr <- raw |> select(season, game_id, play_id, epa, all_of(DEFC)) |> pivot_longer(all_of(DEFC), values_to = "pid") |> filter(!is.na(pid)) |>
  distinct(season, game_id, play_id, epa, pid) |> group_by(play_id, game_id) |> mutate(share = 1 / n()) |> ungroup()
def_pres <- raw |> select(season, game_id, team = defteam, all_of(c(DEFC, TACK))) |> pivot_longer(-c(season, game_id, team), values_to = "pid") |> filter(!is.na(pid)) |> distinct(season, game_id, team, pid)
def_pg <- def_pres |> left_join(dcr |> group_by(season, game_id, pid) |> summarise(v = sum(-epa * share), .groups = "drop"), by = c("season", "game_id", "pid")) |>
  mutate(v = coalesce(v, 0))
first_game <- raw |> distinct(season, game_id, team = posteam) |> bind_rows(raw |> distinct(season, game_id, team = defteam)) |> distinct() |>
  mutate(wk = as.integer(substr(game_id, 6, 7))) |> group_by(season, team) |> slice_min(wk, n = 1, with_ties = FALSE) |> ungroup() |> select(season, team, game_id)
rm(raw, dcr, def_pres); invisible(gc())
PLAYED <- bind_rows(off_pg |> semi_join(first_game, by = c("season", "team", "game_id")) |> transmute(season, team, pid, grp = "off"),
                    def_pg |> semi_join(first_game, by = c("season", "team", "game_id")) |> transmute(season, team, pid, grp = "def")) |>
  filter(season >= 2002) |> distinct(season, pid, grp, .keep_all = TRUE)
cat(sprintf("Played in team's first game: %.1f offensive skill and %.1f defensive players per team\n",
  sum(PLAYED$grp == "off") / n_distinct(paste(PLAYED$season, PLAYED$team)), sum(PLAYED$grp == "def") / n_distinct(paste(PLAYED$season, PLAYED$team))))
ST <- map(list(off = off_pg, def = def_pg), \(pg) pg |> group_by(pid, season) |> summarise(g = n(), s = sum(v), .groups = "drop"))

# --- player model: features for (pid, season) from seasons < season ------------------------------------
DECAY <- 0.6; KREL <- 8
feats <- function(st, keys) {                       # keys: pid, season (target); history strictly before
  h <- keys |> inner_join(st |> rename(hs = season), by = "pid", relationship = "many-to-many") |> filter(hs < season) |>
    mutate(w = DECAY^(season - hs - 1)) |> group_by(pid, season) |> summarise(pg = sum(w * g), pv = sum(w * s) / sum(w * g), .groups = "drop")
  keys |> left_join(h, by = c("pid", "season")) |> left_join(plx, by = "pid") |>
    mutate(rel = coalesce(pg, 0) / (coalesce(pg, 0) + KREL), x_pv = rel * coalesce(pv, 0), x_rel = rel,
           age_c = coalesce(as.numeric(as.Date(sprintf("%d-09-01", season)) - birth) / 365.25, 26) - 27, x_age = age_c, x_age2 = age_c^2,
           ex = pmin(pmax(season - coalesce(first, season) + 1, 1), 4),
           e1 = as.numeric(ex == 1), e2 = as.numeric(ex == 2), e3 = as.numeric(ex == 3),
           fs = fs_val(pick), stv = st_val(pick), lp = ifelse(is.na(pick), log(260), log(pick)),
           fs1 = fs * e1, fs2 = fs * e2, fs3 = fs * e3, fs4 = fs * (ex == 4),
           st1 = stv * e1, st2 = stv * e2, st3 = stv * e3, st4 = stv * (ex == 4),
           lp1 = lp * e1, lp2 = lp * e2, lp3 = lp * e3, lp4 = lp * (ex == 4))
}
XB <- c("x_pv", "x_rel", "x_age", "x_age2", "e1", "e2", "e3")
CHARTS <- list(fs = c(XB, "fs1", "fs2", "fs3", "fs4"), stuart = c(XB, "st1", "st2", "st3", "st4"), logpick = c(XB, "lp1", "lp2", "lp3", "lp4"),
               none = XB)
PM <- imap(ST, function(st, grp) {
  d <- feats(st, st |> filter(season >= 2002) |> select(pid, season)) |> left_join(st, by = c("pid", "season")) |> filter(g >= 4) |> mutate(y = s / g)
  r_of <- map_dbl(CHARTS, function(X) { p <- numeric(nrow(d))
    for (s in unique(d$season)) { i <- d$season == s; f <- lm(reformulate(X, "y"), d[!i, ], weights = g); p[i] <- predict(f, d[i, ]) }
    cov.wt(cbind(p, d$y), wt = d$g, cor = TRUE)$cor[1, 2] })
  full <- lm(reformulate(CHARTS$fs, "y"), d, weights = g)
  list(r = r_of, coef = coef(full), n = nrow(d),
       fits = map(set_names(2002:2015), \(s) lm(reformulate(CHARTS$fs, "y"), d |> filter(season != s), weights = g)))
})
cli::cli_h2("Player model (value/game, LOSO r by pick chart)")
iwalk(PM, \(m, g) cat(sprintf("%s (n %d): %s\n", g, m$n, paste(names(m$r), round(m$r, 4), sep = "=", collapse = " "))))
iwalk(PM, \(m, g) { cf <- m$coef
  cat(sprintf("%s development curve, no track record (value/game vs undrafted, same exp year): pick 1: yr1 %+.3f yr2 %+.3f yr3 %+.3f yr4+ %+.3f; pick 32: yr1 %+.3f yr2 %+.3f yr3 %+.3f yr4+ %+.3f\n",
    g, cf["fs1"], cf["fs2"], cf["fs3"], cf["fs4"], cf["fs1"] * fs_val(32), cf["fs2"] * fs_val(32), cf["fs3"] * fs_val(32), cf["fs4"] * fs_val(32)))
  cat(sprintf("%s aging (vs 27): 24 %+.3f, 30 %+.3f, 33 %+.3f\n", g, cf["x_age"] * -3 + cf["x_age2"] * 9, cf["x_age"] * 3 + cf["x_age2"] * 9, cf["x_age"] * 6 + cf["x_age2"] * 36)) })

# --- week-1 rosters and team terms ----------------------------------------------------------------------
RW <- map_dfr(2002:2015, \(y) qa(file.path(NV, "rosters_weekly", sprintf("roster_weekly_%d.parquet", y))) |>
  filter(game_type == "REG") |> filter(week == min(week)) |>
  transmute(season = as.integer(season), team = fix_team(team), pid = gsis_id, status, position)) |> filter(!is.na(pid), position != "QB")
OFFPOS <- c("RB", "FB", "WR", "TE", "HB"); OLPOS <- c("T", "G", "C", "OT", "OG", "OL", "LT", "LG", "RT", "RG")
DEFPOS <- c("DE", "DT", "NT", "LB", "ILB", "OLB", "MLB", "CB", "S", "SS", "FS", "DB", "DL", "EDGE")
ACTIVE <- c("ACT", "INA", "SUS", "PUP", "NON")
team_terms <- function(keep = NULL) {
  ro <- if (is.null(keep)) PLAYED |> mutate(position = NA_character_) else RW |> filter(status %in% keep) |> distinct(season, pid, .keep_all = TRUE)
  if (!is.null(keep)) ro <- ro |> mutate(grp = case_when(position %in% OFFPOS ~ "off", position %in% DEFPOS ~ "def"))
  pv <- map_dfr(names(PM), function(grp_) {
    grp <- grp_; k <- ro |> filter(grp == grp_)
    f <- feats(ST[[grp]], k |> select(pid, season))
    f$pred <- map_dbl(seq_len(nrow(f)), \(i) 0); for (s in unique(f$season)) { i <- f$season == s; f$pred[i] <- predict(PM[[grp]]$fits[[as.character(s)]], f[i, ]) }
    k |> left_join(f |> select(pid, season, pred), by = c("pid", "season")) })
  N <- c(off = 5, def = 11)
  tal <- pv |> group_by(season, team, grp) |> arrange(desc(pred), .by_group = TRUE) |> summarise(t = sum(head(pred, N[grp[1]])), .groups = "drop") |>
    pivot_wider(names_from = grp, values_from = t, names_prefix = "talent_")
  dcr_ <- if (is.null(keep)) ro else RW |> filter(status %in% keep, !position %in% c("K", "P", "LS")) |> distinct(season, pid, .keep_all = TRUE)
  dc <- dcr_ |> left_join(plx |> select(pid, pick, first), by = "pid") |> mutate(k = season - first) |> filter(k %in% 0:3, !is.na(pick)) |>
    group_by(season, team, k) |> summarise(v = sum(fs_val(pick)), .groups = "drop") |> pivot_wider(names_from = k, values_from = v, names_prefix = "dc", values_fill = 0)
  out <- tal |> left_join(dc, by = c("season", "team")) |> mutate(across(starts_with("dc"), \(v) coalesce(v, 0)))
  out |> left_join(out |> transmute(season = season + 1, team, lag_off = talent_off, lag_def = talent_def), by = c("season", "team")) |>
    mutate(chg_off = talent_off - lag_off, chg_def = talent_def - lag_def) |>
    group_by(season) |> mutate(across(c(talent_off, talent_def, chg_off, chg_def, starts_with("dc")), \(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE))) |> ungroup()
}
TT <- list(main = team_terms(NULL), leaky = team_terms(ACTIVE), leaky_ir = team_terms(c(ACTIVE, "RES")))
write_parquet(TT$main, file.path(PROJ_ROOT, "data", "processed", "player_model_team_dev.parquet"))
yy <- TT$main |> filter(season >= 2003) |> left_join(PRI |> transmute(season = season - 1, team, nxt_off = p_off, nxt_def = p_def), by = c("season", "team")) |>
  left_join(PRI |> select(season, team, p_off, p_def), by = c("season", "team")) |> filter(!is.na(nxt_off))
cat(sprintf("Team talent vs this season's unit rating: offense r %.3f (last season's rating %.3f); defense r %.3f (%.3f)\n",
            cor(yy$talent_off, yy$nxt_off), cor(yy$p_off, yy$nxt_off), cor(yy$talent_def, yy$nxt_def), cor(yy$p_def, yy$nxt_def)))
cat(sprintf("Partial: talent given last season's rating, offense %.3f, defense %.3f\n",
            cor(resid(lm(nxt_off ~ p_off, yy)), resid(lm(talent_off ~ p_off, yy))), cor(resid(lm(nxt_def ~ p_def, yy)), resid(lm(talent_def ~ p_def, yy)))))

# --- stage A / B --------------------------------------------------------------------------------------
difT <- function(tt, v) { h <- G |> select(season, team = home_team) |> left_join(tt, by = c("season", "team")); a <- G |> select(season, team = away_team) |> left_join(tt, by = c("season", "team"))
  coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
TV <- c("talent_off", "talent_def", "chg_off", "chg_def", "dc0", "dc1", "dc2", "dc3")
for (v in TV) { G[[v]] <- difT(TT$main, v); G[[paste0(v, "_lk")]] <- difT(TT$leaky, v); G[[paste0(v, "_ir")]] <- difT(TT$leaky_ir, v) }
B2 <- c("p_xepa", "p2_tot", "qbp")
SPECS <- list(base = B2, talent = c(B2, "talent_off", "talent_def"), leaky_roster = c(B2, "talent_off_lk", "talent_def_lk"), leaky_roster_ir = c(B2, "talent_off_ir", "talent_def_ir"),
              change = c(B2, "chg_off", "chg_def"), draft = c(B2, "dc0", "dc1", "dc2", "dc3"),
              talent_draft = c(B2, "talent_off", "talent_def", "dc0", "dc1", "dc2", "dc3"))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients (points per sd), all seasons")
for (n in names(FA)) cat(sprintf("%-13s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
for (n in names(SPECS)) { G[[paste0("pre_", n)]] <- FA[[n]]$pred; G[[n]] <- stageB(FA[[n]]$pred) }
sc <- make_scorer(G, all_label = "1-17")
sc2 <- make_scorer(G |> filter(week >= 2), all_label = "2-17")
tab <- map_dfr(c(paste0("pre_", names(SPECS)), names(SPECS), "spread_line"), sc$summ)
cli::cli_h1("Quality-weighted roster and draft capital, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(tab), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")), map(setdiff(names(SPECS), "base"), \(n) sc$pair(n, "base")))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "9-12", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("Weeks 2-17 only (no in-game leakage from the first game)")
print(bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc2$pair(paste0("pre_", n), "pre_base"))) |> filter(bucket == "2-17") |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
write_parquet(pairs, file.path(PROJ_ROOT, "data", "processed", "player_model_dev.parquet"))
cli::cli_alert_success("Wrote player_model_dev.parquet, player_model_team_dev.parquet")
