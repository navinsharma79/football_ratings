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
# Output: data/processed/dvoa_weekly_compare_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
stopifnot(all(c("xepa", "wepa_adj") %in% names(G)))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$blend <- stageB_smooth(A$pred)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |>
  filter(season %in% 2001:2015)
key <- \(s, w, t) paste(s, w, t)
dvk <- setNames(dv$total_dvoa, key(dv$season, dv$through_week, dv$team))
G <- G |> mutate(dvoa = 100 * (dvk[key(season, week - 1, home_team)] - dvk[key(season, week - 1, away_team)]),
                 wepa = wepa_adj) |> filter(!is.na(dvoa))
cat(sprintf("Games with DVOA through the previous week: %d (2009–15: %d), seasons %s\n", nrow(G), sum(G$season >= 2009),
            paste(sort(unique(G$season)), collapse = " ")))
print(G |> count(season, bucket) |> pivot_wider(names_from = bucket, values_from = n, values_fill = 0), n = Inf)

combo <- function(x) { p <- numeric(nrow(G)); X <- cbind(1, G[[x]], G$dvoa)
  for (s in unique(G$season)) { tr <- G$season != s; cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; p[!tr] <- X[!tr, 2:3] %*% cf[2:3] }
  p }
G$xepa_dvoa <- combo("xepa"); G$blend_dvoa <- combo("blend")
sc <- make_scorer(G, all_label = "2-17")
M <- c("dvoa", "xepa", "wepa", "blend", "xepa_dvoa", "blend_dvoa")
for (lab in c("2009–15", "all seasons with DVOA (2003–15)")) {
  keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Predicting next week's margin, {lab}, rest games out")
  tab <- bind_rows(map_dfr(M, \(m) sc$summ(m, keep, m)), sc$summ("spread_line", keep, "spread"),
                   if (lab == "2009–15") sc$summ("nfelo_live", keep, "nfelo"))
  print(sc$wide(tab) |> left_join(tab |> filter(bucket == "2-17") |> select(method, n_seasons), by = "method"), width = 200)
  print(bind_rows(sc$pair("xepa", "dvoa", keep), sc$pair("wepa", "dvoa", keep), sc$pair("xepa", "wepa", keep), sc$pair("blend", "dvoa", keep),
                  sc$pair("xepa_dvoa", "xepa", keep), sc$pair("blend_dvoa", "blend", keep)) |>
          mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
}
cli::cli_h2("Weight on DVOA (percentage points) when added, all seasons with DVOA")
for (x in c("xepa", "blend")) print(round(lm(margin ~ G[[x]] + dvoa, data = G)$coefficients, 3))
write_parquet(G |> select(game_id, season, week, bucket, margin, all_of(M), spread_line, nfelo_live), file.path(PROJ_ROOT, "data", "processed", "dvoa_weekly_compare_dev.parquet"))
