# =============================================================================
# 47_preseason_roster.R
# Preseason model, pieces 3-6 (user plan, 2026-12-09). Pre-week-1 information
# only; no market inputs; QBs excluded everywhere (qbp prices the starter).
#   ret   returning share: fraction of team t's s−1 starter-weeks (depth chart
#         starters, by unit) held by players on t's week-1 roster in s
#         (injured-reserve players count: user, hurt for week 1 ≠ gone)
#   tr    transported rating: each rostered player carries his s−1 team's
#         unit rating, weighted by his share of that team's starts; everyone
#         back = last season's rating, departures pull toward average,
#         arrivals bring their old team's level
#   age   mean age (Sept 1) of t's projected week-1 starters by unit, minus
#         the league mean (players peak ~26-28: old units decline)
#   hc    new head coach (first game of s vs last game of s−1), alone and
#         times last season's rating (extra regression)
#   draft rookies on the week-1 roster by unit, valued by pick
#         (34.6 − 6.0·ln(pick), an approximation of the AV-by-pick curve)
# Snap counts (2012+) validate starter-weeks as a stand-in for playing time.
# Coordinators: user is collecting them (PFR blocks scripted access).
# Stage A/B from 46_preseason_last.R; new base = "two" (s−1 and s−2).
# Output: data/processed/preseason_roster_features_dev.parquet,
#         data/processed/preseason_roster_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
NV <- file.path(PROJ_ROOT, "data", "external", "nflverse")
TEAM_MAP <- c(OAK = "LV", SD = "LAC", STL = "LA", ARZ = "ARI", BLT = "BAL", CLV = "CLE", HST = "HOU", SL = "LA", JAC = "JAX")
fix_team <- \(x) ifelse(x %in% names(TEAM_MAP), TEAM_MAP[x], x)
qa <- \(f) suppressWarnings(read_parquet(f))
YRS <- 2001:2015; TS <- 2002:2015                                    # depth charts from 2001; targets from 2002

DC <- map_dfr(YRS, \(y) qa(file.path(NV, "depth_charts", sprintf("depth_charts_%d.parquet", y)))) |>
  filter(game_type == "REG", depth_team == "1", formation %in% c("Offense", "Defense"), position != "QB") |>
  transmute(season = as.integer(season), week = as.integer(week), team = fix_team(club_code), unit = ifelse(formation == "Offense", "off", "def"), gsis_id, position) |>
  distinct()
SHARE <- DC |> count(season, team, unit, gsis_id, name = "wk") |> group_by(season, team, unit) |> mutate(w = wk / sum(wk)) |> ungroup()
RW <- map_dfr(TS, \(y) qa(file.path(NV, "rosters_weekly", sprintf("roster_weekly_%d.parquet", y))) |>
  filter(game_type == "REG") |> filter(week == min(week)) |>
  transmute(season = as.integer(season), team = fix_team(team), gsis_id, status, position, birth_date = as.Date(birth_date),
            rookie = coalesce(as.integer(rookie_year) == season, as.integer(years_exp) == 0, FALSE), draft_number = as.numeric(draft_number)))
cat("Week-1 roster statuses (all seasons):\n"); print(sort(table(RW$status), decreasing = TRUE))
KEEP <- c("ACT", "RES", "INA", "SUS", "PUP", "NON", "RSN", "RSR")
R1 <- RW |> filter(status %in% KEEP, !is.na(gsis_id)) |> distinct(season, gsis_id, .keep_all = TRUE)
cat(sprintf("Week-1 rosters: %d player-seasons, %.1f per team\n", nrow(R1), nrow(R1) / n_distinct(paste(R1$season, R1$team))))

# --- snap-count check (2012-15): starter-week share vs offense/defense snap share ---------------------------
SN <- map_dfr(2012:2015, \(y) qa(file.path(NV, "snap_counts", sprintf("snap_counts_%d.parquet", y)))) |> filter(game_type == "REG") |>
  mutate(team = fix_team(team)) |> group_by(season, team, pfr_player_id) |> summarise(o = sum(offense_snaps), d = sum(defense_snaps), .groups = "drop")
ids <- qa(file.path(NV, "players.parquet")) |> select(any_of(c("gsis_id", "pfr_id"))) |> filter(!is.na(gsis_id), !is.na(pfr_id)) |> distinct(gsis_id, .keep_all = TRUE)
chk <- SHARE |> filter(season >= 2012) |> left_join(ids, by = "gsis_id") |> left_join(SN, by = c("season", "team", "pfr_id" = "pfr_player_id")) |>
  group_by(season, team, unit) |> mutate(snap = ifelse(unit == "off", o, d), snap_w = snap / sum(snap, na.rm = TRUE)) |> ungroup()
cat(sprintf("Snap check 2012-15: %.0f%% of starters matched; r(starter-week share, snap share) = %.3f\n",
            100 * mean(!is.na(chk$snap)), cor(chk$w, chk$snap_w, use = "complete")))

# --- features per team-season -----------------------------------------------------------------------------
unit_rating <- PRI |> select(season, team, off = p_off, def = p_def)          # s−1 unit ratings, keyed by target season s
OFFPOS <- c("RB", "FB", "WR", "TE", "T", "G", "C", "OT", "OG", "OL", "LT", "LG", "RT", "RG", "HB")
DEFPOS <- c("DE", "DT", "NT", "LB", "ILB", "OLB", "MLB", "CB", "S", "SS", "FS", "DB", "DL", "EDGE")
FEAT <- map_dfr(TS[TS >= 2003 | TS == 2002], function(s) {
  ro <- R1 |> filter(season == s)
  prev <- SHARE |> filter(season == s - 1) |> rename(old = team)
  ur <- unit_rating |> filter(season == s) |> pivot_longer(c(off, def), names_to = "unit", values_to = "r") |> rename(old = team)
  x <- prev |> inner_join(ro |> select(gsis_id, team), by = "gsis_id") |> left_join(ur |> select(old, unit, r), by = c("old", "unit"))
  rt <- x |> group_by(team, unit) |> summarise(tr = sum(w * coalesce(r, 0)), .groups = "drop")
  rr <- x |> filter(team == old) |> group_by(team, unit) |> summarise(ret = sum(w), .groups = "drop")
  wk1 <- DC |> filter(season == s) |> filter(week == min(week)) |> left_join(R1 |> filter(season == s) |> select(gsis_id, birth_date), by = "gsis_id") |>
    left_join(RW |> filter(season == s) |> distinct(gsis_id, bd2 = birth_date), by = "gsis_id") |>
    mutate(age = as.numeric(as.Date(sprintf("%d-09-01", s)) - coalesce(birth_date, bd2)) / 365.25)
  ag <- wk1 |> group_by(team, unit) |> summarise(age = mean(age, na.rm = TRUE), age_na = mean(is.na(age)), .groups = "drop")
  dr <- ro |> filter(rookie, !is.na(draft_number)) |> mutate(unit = case_when(position %in% OFFPOS ~ "off", position %in% DEFPOS ~ "def")) |>
    filter(!is.na(unit)) |> group_by(team, unit) |> summarise(draft = sum(pmax(0, 34.6 - 6.0 * log(draft_number)) / 34.6), .groups = "drop")
  out <- expand_grid(team = H$A[[as.character(s)]]$teams, unit = c("off", "def")) |>
    left_join(rt, by = c("team", "unit")) |> left_join(rr, by = c("team", "unit")) |> left_join(ag, by = c("team", "unit")) |> left_join(dr, by = c("team", "unit")) |>
    mutate(across(c(tr, ret, draft), \(v) coalesce(v, 0)), season = s)
  out
}) |> group_by(season, unit) |> mutate(age = age - mean(age, na.rm = TRUE), draft = draft - mean(draft)) |> ungroup() |>
  pivot_wider(names_from = unit, values_from = c(tr, ret, age, age_na, draft))
cat(sprintf("Ages missing: %.1f%% of starters\n", 100 * mean(c(FEAT$age_na_off, FEAT$age_na_def))))
sch <- qa(file.path(NV, "schedules", "games_all.parquet")) |> filter(game_type == "REG", season %in% 2001:2015) |>
  transmute(season, week, team = fix_team(home_team), coach = home_coach) |>
  bind_rows(qa(file.path(NV, "schedules", "games_all.parquet")) |> filter(game_type == "REG", season %in% 2001:2015) |> transmute(season, week, team = fix_team(away_team), coach = away_coach))
hc <- sch |> group_by(season, team) |> summarise(first = coach[which.min(week)], last = coach[which.max(week)], .groups = "drop")
hc <- hc |> left_join(hc |> transmute(season = season + 1, team, prev_last = last), by = c("season", "team")) |> mutate(new_hc = as.numeric(first != prev_last))
FEAT <- FEAT |> left_join(hc |> select(season, team, new_hc), by = c("season", "team")) |> left_join(PRI |> select(season, team, p_off, p_def, p_tot), by = c("season", "team")) |>
  mutate(new_hc = coalesce(new_hc, 0), across(starts_with("age_"), \(v) coalesce(v, 0)), across(c(p_off, p_def, p_tot), \(v) coalesce(v, 0)),
         cont_off = p_off * (ret_off - mean(ret_off)), cont_def = p_def * (ret_def - mean(ret_def)), hc_x = new_hc * p_tot)
cat(sprintf("Returning share (non-QB starter-weeks): offense %.2f, defense %.2f; new head coach %.0f%% of team-seasons\n",
            mean(FEAT$ret_off), mean(FEAT$ret_def), 100 * mean(FEAT$new_hc)))
cat(sprintf("r(tr, last season's unit rating): offense %.3f, defense %.3f\n", cor(FEAT$tr_off, FEAT$p_off), cor(FEAT$tr_def, FEAT$p_def)))
write_parquet(FEAT, file.path(PROJ_ROOT, "data", "processed", "preseason_roster_features_dev.parquet"))

# year-to-year: does the roster version of last season predict this season's rating better?
nx <- PRI |> transmute(season = season - 1, team, nxt_off = p_off, nxt_def = p_def)       # season s's own end-of-season unit ratings
yy <- FEAT |> mutate(season0 = season) |> left_join(PRI |> transmute(season = season - 1, team, nxt_off = p_off, nxt_def = p_def), by = c("season", "team")) |> filter(!is.na(nxt_off))
cat(sprintf("Predicting this season's unit rating: offense, last season r %.3f vs transported %.3f; defense %.3f vs %.3f\n",
            cor(yy$p_off, yy$nxt_off), cor(yy$tr_off, yy$nxt_off), cor(yy$p_def, yy$nxt_def), cor(yy$tr_def, yy$nxt_def)))

# --- stage A / B ------------------------------------------------------------------------------------------
difF <- function(v) { h <- G |> select(season, team = home_team) |> left_join(FEAT, by = c("season", "team")); a <- G |> select(season, team = away_team) |> left_join(FEAT, by = c("season", "team"))
  coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
FV <- c("tr_off", "tr_def", "cont_off", "cont_def", "age_off", "age_def", "new_hc", "hc_x", "draft_off", "draft_def")
for (v in FV) G[[v]] <- difF(v)
B2 <- c("p_xepa", "p2_tot", "qbp")
SPECS <- list(base = B2, cont = c(B2, "cont_off", "cont_def"), trans = c("tr_off", "tr_def", "p2_tot", "qbp"), trans_plus = c(B2, "tr_off", "tr_def"),
              age = c(B2, "age_off", "age_def"), hc = c(B2, "new_hc", "hc_x"), draft = c(B2, "draft_off", "draft_def"))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients, all seasons")
for (n in names(FA)) cat(sprintf("%-11s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
for (n in names(SPECS)) { G[[paste0("pre_", n)]] <- FA[[n]]$pred; G[[n]] <- stageB(FA[[n]]$pred) }
sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(map_dfr(c(paste0("pre_", names(SPECS)), names(SPECS), "spread_line"), sc$summ), sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"))
cli::cli_h1("Preseason roster pieces, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(tab), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")), map(setdiff(names(SPECS), "base"), \(n) sc$pair(n, "base")))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(G, file.path(PROJ_ROOT, "data", "processed", "preseason_roster_dev.parquet"))
cli::cli_alert_success("Wrote preseason_roster_dev.parquet")
