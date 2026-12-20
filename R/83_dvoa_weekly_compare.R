# =============================================================================
# 83_dvoa_weekly_compare.R
# xEPA, wEPA and the blend against point-in-time weekly DVOA (user, 2026-12-12).
# Each game in week w is predicted from information through week w−1:
#   dvoa     FO total DVOA through week w−1, home − away (dvoa_weekly.csv;
#            only weeks with an archived table, so the game set is DVOA's)
#   xepa     in-season xEPA through w−1 (weekly harness, ridge 60 plays)
#   wepa     nfelo's wEPA through w−1, same opponent adjustment and ridge
#   blend    the adopted weekly prediction (preseason + xEPA + QB terms)
#   nfelo    nfelo's live pregame rating (2009–15), spread = closing line
# Like for like: xEPA and wEPA vs DVOA are all in-season only. The blend has
# preseason and QB information that DVOA lacks (FO's DAVE would be its match).
# Also: does DVOA add to xEPA or the blend? margin ~ x + dvoa, fit leaving the
# season out, vs margin ~ x.
# Score: r(prediction, home margin) within season × week bucket, averaged
# (R/46 scorer), on the games where DVOA exists; rest games out.
# Rerun 2026-12-18 (user: a table of the blend against EPA, DVOA and nfelo): the blend is
#   now the adopted one (pass/run/other xEPA, home-field terms), plain EPA
#   through w−1 (same opponent adjustment and ridge as xEPA) is added, and so are
#   paired differences of the blend against each. The 2026-12-12 numbers came
#   from the blend of that date. Also added: FiveThirtyEight's Elo (nfl_elo.csv,
#   Wayback copy of 2023-04-27 in data/external/fte/), pregame, as a point spread
#   (logit of the win probability, 25 Elo points a point):
#     fte_elo  plain Elo: preseason = last final rating reverted 1/3 to 1505
#              (checked: exact for all 478 team-seasons 2001-15), no market input
#     fte_qb   QB-adjusted Elo: preseason 2/3 Vegas win totals ("for seasons since
#              1990", 538's methodology page): market-informed, like nfelo may be
#   Both were tuned by 538 on all of history (in-sample for these seasons).
#   A second table scores all games, weeks 1-17, without the DVOA filter.
# 2026-12-19 (user: the blend should be compared with DAVE, not DVOA): the blend's
#   FO counterpart is FO's forecast, as in R/94:
#     dave  DAVE through w−1 (preseason projection + DVOA; printed through week 7)
#     fo    FO's forecast at the time: DAVE, else weighted DVOA, else total DVOA
#   The blend is paired with fo on the DVOA game set and with dave on the games
#   where DAVE exists. xEPA and wEPA stay paired with total DVOA (in-season only).
# 2026-12-19 (user: score by points error and game-weighted r): every table is
#   also scored with R/_points_scorer.R: RMSE in points (each method calibrated
#   to a home margin per week bucket, LOSO; the closing spread also as quoted)
#   and r within season × bucket weighted by games, so every game counts once.
#   Tables: points_scores_dev.parquet.
# Output: data/processed/dvoa_weekly_compare_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
stopifnot(all(c("xepa", "wepa_adj", "plain") %in% names(G)))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$blend <- stageB_smooth(A$pred)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |>
  filter(season %in% 2001:2015)
key <- \(s, w, t) paste(s, w, t)
gd <- function(D, col) { v <- setNames(dv[[col]], key(dv$season, dv$through_week, dv$team))
  100 * (v[key(D$season, D$week - 1, D$home_team)] - v[key(D$season, D$week - 1, D$away_team)]) }
FTE <- read_csv(file.path(PROJ_ROOT, "data", "external", "fte", "nfl_elo.csv"), show_col_types = FALSE) |>
  filter(season %in% 2001:2015, is.na(playoff)) |>
  mutate(across(c(team1, team2), \(x) recode(x, LAR = "LA", OAK = "LV", WSH = "WAS")),
         fte_elo = 400 * log10(elo_prob1 / (1 - elo_prob1)) / 25, fte_qb = 400 * log10(qbelo_prob1 / (1 - qbelo_prob1)) / 25)
# key: season, teams and final margin (2005 has two SF–ARI and two ATL–NO games with the same 538 home team;
# the margin only identifies the game, it is not an input)
FTE <- FTE |> mutate(m1 = score1 - score2)
stopifnot(!anyDuplicated(FTE[c("season", "team1", "team2", "m1")]))
fk <- \(s, h, a, m) paste(s, h, a, m)
fe_h <- match(fk(G$season, G$home_team, G$away_team, G$margin), fk(FTE$season, FTE$team1, FTE$team2, FTE$m1))
fe_a <- match(fk(G$season, G$away_team, G$home_team, -G$margin), fk(FTE$season, FTE$team1, FTE$team2, FTE$m1))   # 538 lists the other team first
G <- G |> mutate(fte_elo = coalesce(FTE$fte_elo[fe_h], -FTE$fte_elo[fe_a]), fte_qb = coalesce(FTE$fte_qb[fe_h], -FTE$fte_qb[fe_a]))
cat(sprintf("538 Elo matched: %d of %d games (%d with the teams listed the other way)\n", sum(!is.na(G$fte_elo)), nrow(G), sum(is.na(fe_h) & !is.na(fe_a))))
stopifnot(!anyNA(G$fte_elo), !anyNA(G$fte_qb))
G0 <- G |> mutate(dvoa = gd(G, "total_dvoa"), dave = gd(G, "dave"), wei = gd(G, "wei_dvoa"), fo = coalesce(dave, wei, dvoa),
                  wepa = wepa_adj, epa = plain)
G <- G0 |> filter(!is.na(dvoa))
cat(sprintf("Games with DVOA through the previous week: %d (2009–15: %d), seasons %s\n", nrow(G), sum(G$season >= 2009),
            paste(sort(unique(G$season)), collapse = " ")))
print(G |> count(season, bucket) |> pivot_wider(names_from = bucket, values_from = n, values_fill = 0), n = Inf)

combo <- function(x) { p <- numeric(nrow(G)); X <- cbind(1, G[[x]], G$dvoa)
  for (s in unique(G$season)) { tr <- G$season != s; cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; p[!tr] <- X[!tr, 2:3] %*% cf[2:3] }
  p }
G$xepa_dvoa <- combo("xepa"); G$blend_dvoa <- combo("blend")
sc <- make_scorer(G, all_label = "2-17")
M <- c("epa", "dvoa", "fo", "xepa", "wepa", "blend", "xepa_dvoa", "blend_dvoa", "fte_elo", "fte_qb")
for (lab in c("2009–15", "all seasons with DVOA (2003–15)")) {
  keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Predicting next week's margin, {lab}, rest games out")
  tab <- bind_rows(map_dfr(M, \(m) sc$summ(m, keep, m)), sc$summ("spread_line", keep, "spread"),
                   if (lab == "2009–15") sc$summ("nfelo_live", keep, "nfelo"))
  print(sc$wide(tab) |> left_join(tab |> filter(bucket == "2-17") |> select(method, n_seasons), by = "method"), width = 200)
  print(bind_rows(sc$pair("xepa", "dvoa", keep), sc$pair("wepa", "dvoa", keep), sc$pair("xepa", "wepa", keep), sc$pair("blend", "fo", keep), sc$pair("fo", "dvoa", keep),
                  sc$pair("xepa_dvoa", "xepa", keep), sc$pair("blend_dvoa", "blend", keep),
                  sc$pair("xepa", "epa", keep), sc$pair("blend", "epa", keep), sc$pair("blend", "fte_elo", keep), sc$pair("blend", "fte_qb", keep),
                  if (lab == "2009–15") sc$pair("blend", "nfelo_live", keep), sc$pair("blend", "spread_line", keep)) |>
          mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
}
# the games where DAVE exists (games in weeks 2-8; 2009-15 nearly all of them)
GD <- G |> filter(!is.na(dave)); scd <- make_scorer(GD, all_label = "2-8")
cli::cli_h2("Games with DAVE through the previous week: {nrow(GD)} ({sum(GD$season >= 2009)} in 2009–15), weeks {paste(sort(unique(GD$week)), collapse = ' ')}")
print(GD |> count(season, bucket) |> pivot_wider(names_from = bucket, values_from = n, values_fill = 0), n = Inf)
for (lab in c("2009–15", "all seasons with DAVE")) {
  keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Games with DAVE, {lab}, rest games out")
  tab <- bind_rows(map_dfr(c("dave", "dvoa", "epa", "xepa", "blend", "fte_elo", "fte_qb"), \(m) scd$summ(m, keep, m)), scd$summ("spread_line", keep, "spread"),
                   if (lab == "2009–15") scd$summ("nfelo_live", keep, "nfelo"))
  print(scd$wide(tab) |> left_join(tab |> filter(bucket == "2-8") |> select(method, n_seasons), by = "method"), width = 200)
  print(bind_rows(scd$pair("blend", "dave", keep), scd$pair("dave", "dvoa", keep), scd$pair("fte_qb", "dave", keep),
                  if (lab == "2009–15") scd$pair("nfelo_live", "dave", keep)) |>
          mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
}
# all games, weeks 1-17, no DVOA filter (EPA and xEPA have no week-1 value: their 1-17 average is over weeks 2-17)
sc0 <- make_scorer(G0, all_label = "1-17")
for (lab in c("2009–15", "2003–15")) {
  keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("All games, weeks 1–17, {lab}, rest games out")
  tab <- bind_rows(map_dfr(c("epa", "xepa", "blend", "fte_elo", "fte_qb"), \(m) sc0$summ(m, keep, m)), sc0$summ("spread_line", keep, "spread"),
                   if (lab == "2009–15") sc0$summ("nfelo_live", keep, "nfelo"))
  print(sc0$wide(tab) |> left_join(tab |> filter(bucket == "1-17") |> select(method, n_seasons), by = "method"), width = 200)
  print(bind_rows(sc0$pair("blend", "epa", keep), sc0$pair("blend", "fte_elo", keep), sc0$pair("blend", "fte_qb", keep),
                  if (lab == "2009–15") sc0$pair("blend", "nfelo_live", keep), sc0$pair("blend", "spread_line", keep)) |>
          mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
}
cli::cli_h2("Weight on DVOA (percentage points) when added, all seasons with DVOA")
for (x in c("xepa", "blend")) print(round(lm(margin ~ G[[x]] + dvoa, data = G)$coefficients, 3))
# ---- game-weighted scoring: RMSE in points and game-weighted r ----
source(file.path(PROJ_ROOT, "R", "_points_scorer.R"))
PTS <- list()
pts_section <- function(D, title, methods, pairs, nf_only = character(0)) {
  scp <- make_scorer_pts(D |> mutate(spread_quoted = spread_line))
  for (lab in c("2009–15", "all seasons")) {
    keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
    ms <- if (lab == "2009–15") methods else setdiff(methods, nf_only)
    cli::cli_h2("{title}, {lab}: RMSE (points) and game-weighted r")
    tab <- map_dfr(ms, \(m) scp$summ(m, keep, m))
    cat("RMSE, points (lower is better)\n"); print(scp$wide(tab, "rmse"), n = Inf, width = 200)
    cat("game-weighted r\n"); print(scp$wide(tab, "r_w") |> filter(method != "home_only"), n = Inf, width = 200)
    cat("games\n"); print(tab |> select(method, bucket, games) |> pivot_wider(names_from = bucket, values_from = games), n = Inf, width = 200)
    pr <- map_dfr(pairs, \(ab) if (lab != "2009–15" && any(ab %in% nf_only)) NULL else scp$pair(ab[1], ab[2], keep))
    cat("paired: a − b (RMSE: negative = a better; r: positive = a better), 95% intervals\n")
    print(pr |> filter(bucket %in% c("1", "2-4", "5-8", "9-12", "13-17", "2-17", "1-17")) |>
            mutate(across(c(d_rmse, rmse_lo, rmse_hi), \(x) round(x, 3)), across(c(d_rw, rw_lo, rw_hi), \(x) round(x, 4))), n = Inf, width = 200)
    PTS[[paste(title, lab)]] <<- bind_rows(tab |> mutate(kind = "level"), pr |> mutate(kind = "pair")) |> mutate(set = title, seasons = lab)
  }
}
G0p <- G0 |> mutate(across(c(epa, xepa, wepa), \(x) if_else(week == 1, NA_real_, x)))   # 0 in week 1: no games yet
pts_section(G0p, "All games, weeks 1–17", c("home_only", "blend", "xepa", "epa", "fte_elo", "fte_qb", "nfelo_live", "spread_line", "spread_quoted"),
            list(c("blend", "epa"), c("xepa", "epa"), c("blend", "fte_elo"), c("blend", "fte_qb"), c("blend", "nfelo_live"), c("blend", "spread_line"), c("blend", "spread_quoted")),
            nf_only = "nfelo_live")
pts_section(G, "Games with DVOA, weeks 2–17", c("home_only", "blend", "fo", "dvoa", "xepa", "wepa", "epa", "fte_elo", "fte_qb", "nfelo_live", "spread_line"),
            list(c("blend", "fo"), c("blend", "dvoa"), c("fo", "dvoa"), c("xepa", "dvoa"), c("xepa", "wepa"), c("xepa", "epa"), c("blend", "epa"), c("blend", "fte_elo"),
                 c("blend", "fte_qb"), c("blend", "nfelo_live"), c("blend", "spread_line")), nf_only = "nfelo_live")
pts_section(GD, "Games with DAVE, weeks 2–8", c("home_only", "blend", "dave", "dvoa", "fte_qb", "nfelo_live", "spread_line"),
            list(c("blend", "dave"), c("dave", "dvoa"), c("fte_qb", "dave"), c("nfelo_live", "dave"), c("blend", "nfelo_live")), nf_only = "nfelo_live")
write_parquet(bind_rows(PTS), file.path(PROJ_ROOT, "data", "processed", "points_scores_dev.parquet"))
write_parquet(G |> select(game_id, season, week, bucket, margin, all_of(M), dave, wei, spread_line, nfelo_live), file.path(PROJ_ROOT, "data", "processed", "dvoa_weekly_compare_dev.parquet"))
