# =============================================================================
# 99_season_games.R
# One season, game by game, for checking the R/83 correlations by hand
# (user, 2026-12-19). Every scored game of the season (rest games are left out,
# as in R/83) with the home margin and each method's pregame prediction, all
# from information through the week before:
#   dvoa, dave, wei_dvoa  FO's total DVOA, DAVE, weighted DVOA through w−1,
#                         home − away, in DVOA percentage points (NA where FO's
#                         table for w−1 doesn't exist or doesn't print it)
#   fo                    FO's forecast at the time: DAVE, else weighted, else total
#   wepa, xepa, epa       in-season ratings through w−1, home − away, points per
#                         play scale of the harness (NA in week 1)
#   blend                 the adopted weekly blend (points, without the home constant)
#   nfelo                 nfelo_dif_base (Elo points, home − away, as published)
#   fte_elo, fte_qb       FiveThirtyEight Elo and QB Elo as points (25 Elo a point)
#   spread                closing spread, home margin (positive = home favored)
# Each method also gets a _pts column: its prediction as a home margin in
# points, from margin ~ a + b·x fit on the other DEV seasons (2001–15 less this
# one). That is a straight line, so r is the same as for the raw column; the
# spread is left as it is.
# r in the scorer: within season × week bucket (1, 2–4, 5–8, 9–12, 13–17), on the
# games where the method exists, then averaged over seasons. The per-bucket r of
# this season is printed so the CSV can be checked against it.
# Usage: Rscript R/99_season_games.R [season]   (default 2014: FO tables for every week)
# Output: data/processed/season_games_<season>.csv (gitignored: FO data)
# =============================================================================

SEASON <- as.integer(commandArgs(trailingOnly = TRUE)[1]); if (is.na(SEASON)) SEASON <- 2014L
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
stopifnot(SEASON %in% SEAS)
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$blend <- stageB_smooth(A$pred)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% SEAS)
key <- \(s, w, t) paste(s, w, t)
gd <- function(col) { v <- setNames(dv[[col]], key(dv$season, dv$through_week, dv$team))
  100 * (v[key(G$season, G$week - 1, G$home_team)] - v[key(G$season, G$week - 1, G$away_team)]) }
FTE <- read_csv(file.path(PROJ_ROOT, "data", "external", "fte", "nfl_elo.csv"), show_col_types = FALSE) |>
  filter(season %in% SEAS, is.na(playoff)) |>
  mutate(across(c(team1, team2), \(x) recode(x, LAR = "LA", OAK = "LV", WSH = "WAS")),
         fte_elo = 400 * log10(elo_prob1 / (1 - elo_prob1)) / 25, fte_qb = 400 * log10(qbelo_prob1 / (1 - qbelo_prob1)) / 25,
         m1 = score1 - score2)
fk <- \(s, h, a, m) paste(s, h, a, m)
fe_h <- match(fk(G$season, G$home_team, G$away_team, G$margin), fk(FTE$season, FTE$team1, FTE$team2, FTE$m1))
fe_a <- match(fk(G$season, G$away_team, G$home_team, -G$margin), fk(FTE$season, FTE$team1, FTE$team2, FTE$m1))
G <- G |> mutate(dvoa = gd("total_dvoa"), dave = gd("dave"), wei_dvoa = gd("wei_dvoa"), fo = coalesce(dave, wei_dvoa, dvoa),
                 wepa = wepa_adj, epa = plain, nfelo = nfelo_live, spread = spread_line,
                 fte_elo = coalesce(FTE$fte_elo[fe_h], -FTE$fte_elo[fe_a]), fte_qb = coalesce(FTE$fte_qb[fe_h], -FTE$fte_qb[fe_a])) |>
  mutate(across(c(wepa, xepa, epa), \(x) if_else(week == 1, NA_real_, x)))   # stored as 0 in week 1 (no games yet); the scorer skips them
M <- c("dvoa", "dave", "wei_dvoa", "fo", "wepa", "xepa", "epa", "blend", "nfelo", "fte_elo", "fte_qb", "spread")
for (m in setdiff(M, "spread")) {
  tr <- G$season != SEASON & !is.na(G[[m]]); cf <- coef(lm(G$margin[tr] ~ G[[m]][tr]))
  G[[paste0(m, "_pts")]] <- cf[1] + cf[2] * G[[m]]
  cli::cli_alert_info("{m}: points = {round(cf[1], 2)} + {signif(cf[2], 3)} × {m} (fit on {sum(tr)} games, other DEV seasons)")
}
S <- G |> filter(season == SEASON) |> arrange(week, game_id)
OUT <- S |> transmute(season, week, bucket = as.character(bucket), game_id, away_team, home_team, neutral = home == 0,
                      margin, across(all_of(M)), across(paste0(setdiff(M, "spread"), "_pts"))) |>
  mutate(across(all_of(M), \(x) signif(x, 4)), across(ends_with("_pts"), \(x) round(x, 2)))   # rounded for reading; r moves < 0.001
f <- file.path(PROJ_ROOT, "data", "processed", sprintf("season_games_%d.csv", SEASON))
write_csv(OUT, f, na = "")
cli::cli_alert_success("Wrote {f}: {nrow(OUT)} games ({sum(startsWith(REST_GAMES, paste0(SEASON, '_')))} rest games left out: {paste(REST_GAMES[startsWith(REST_GAMES, paste0(SEASON, '_'))], collapse = ', ')})")
cli::cli_h2("{SEASON}: r(prediction, home margin) by week bucket, on the games where each exists")
R <- map_dfr(M, \(m) OUT |> filter(!is.na(.data[[m]])) |> group_by(bucket) |> summarise(r = cor(.data[[m]], margin), n = n(), .groups = "drop") |> mutate(method = m))
# pooled: one r over all the season's games where the method exists; season: the scorer's figure, the plain
# average of the week-group r's (each group counts once, as in the README tables)
SUM <- R |> group_by(method) |> summarise(season = mean(r), .groups = "drop") |>
  left_join(map_dfr(M, \(m) { d <- OUT |> filter(!is.na(.data[[m]])); tibble(method = m, pooled = cor(d[[m]], d$margin), n_all = nrow(d)) }), by = "method")
print(R |> select(-n) |> pivot_wider(names_from = bucket, values_from = r) |> select(method, any_of(c("1", "2-4", "5-8", "9-12", "13-17"))) |>
        left_join(SUM |> select(method, pooled, season), by = "method") |> arrange(match(method, M)) |>
        mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
print(R |> select(-r) |> pivot_wider(names_from = bucket, values_from = n) |> select(method, any_of(c("1", "2-4", "5-8", "9-12", "13-17"))) |>
        left_join(SUM |> select(method, all = n_all), by = "method") |> arrange(match(method, M)), n = Inf)
