# =============================================================================
# 94_dave_weighted.R
# FO's forecasting versions of DVOA against the blend (user, 2026-12-12).
# R/83 compared the blend with pure DVOA, which has no preseason information.
# FO's own forecasts are:
#   dave   DAVE: preseason projection blended with DVOA, printed in early weeks
#          (like for like with the blend's preseason + in-season fade)
#   wei    weighted DVOA: discounts early weeks to predict the rest of the
#          season, printed from about week 8 (FO's counterpart to our fade)
#   fo     FO's best forecast at the time: DAVE where printed, else weighted,
#          else total DVOA
# Each game in week w uses FO's table through week w−1, home − away; rest games
# out; DEV only. Scored on the games where each FO number exists:
#   r levels of FO's number, total DVOA, xEPA, wEPA, the blend, nfelo, spread
#   paired differences (blend − FO, nfelo − FO)
#   does FO's number add to the blend? margin ~ blend + FO, fit leaving the
#   season out, vs the blend
#   R/88's late-season residual: weeks 9–17, margin ~ xEPA + total DVOA +
#   weighted DVOA (standardized): does weighting explain FO's late signal?
# Output: data/processed/dave_weighted_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$blend <- stageB_smooth(A$pred)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
stopifnot("dave" %in% names(dv))
key <- \(s, w, t) paste(s, w, t)
gd <- function(col) { v <- setNames(dv[[col]], key(dv$season, dv$through_week, dv$team))
  100 * (v[key(G$season, G$week - 1, G$home_team)] - v[key(G$season, G$week - 1, G$away_team)]) }
G <- G |> mutate(dvoa = gd("total_dvoa"), wei = gd("wei_dvoa"), dave = gd("dave"), wepa = wepa_adj,
                 fo = coalesce(dave, wei, dvoa)) |> filter(!is.na(dvoa))
cli::cli_h2("Games with each FO number (week of the game)")
print(G |> group_by(bucket) |> summarise(dvoa = n(), dave = sum(!is.na(dave)), wei = sum(!is.na(wei)), seasons_dave = n_distinct(season[!is.na(dave)]),
                                         seasons_wei = n_distinct(season[!is.na(wei)])), n = Inf)
cli::cli_alert_info("weeks with DAVE: {paste(sort(unique(G$week[!is.na(G$dave)])), collapse = ' ')}; weighted: {paste(sort(unique(G$week[!is.na(G$wei)])), collapse = ' ')}")

addon <- function(D, x, f) { p <- numeric(nrow(D)); X <- cbind(1, D[[x]], D[[f]])
  for (s in unique(D$season)) { tr <- D$season != s; cf <- lm.fit(X[tr, ], D$margin[tr])$coefficients; p[!tr] <- X[!tr, 2:3] %*% cf[2:3] }
  p }
M <- c("xepa", "wepa", "blend", "dvoa")
k9 <- \(d) d$season[1] >= 2009
OUT <- list()
for (f in c("dave", "wei", "fo")) {
  D <- G |> filter(!is.na(.data[[f]])); D$blend_plus <- addon(D, "blend", f); D$xepa_plus <- addon(D, "xepa", f)
  sc <- make_scorer(D, all_label = "all")
  for (lab in c("2009–15", "all DEV seasons")) {
    keep <- if (lab == "2009–15") k9 else \(d) TRUE
    cli::cli_h1("{f}: games where it exists, {lab}")
    tab <- bind_rows(sc$summ(f, keep, f), map_dfr(M, \(m) sc$summ(m, keep, m)), sc$summ("spread_line", keep, "spread"),
                     if (lab == "2009–15") sc$summ("nfelo_live", keep, "nfelo"))
    print(sc$wide(tab) |> left_join(tab |> filter(bucket == "all") |> select(method, n_seasons), by = "method"), width = 200)
    PR <- bind_rows(sc$pair("blend", f, keep), sc$pair("xepa", f, keep), sc$pair("wepa", f, keep), sc$pair(f, "dvoa", keep),
                    if (lab == "2009–15") sc$pair("nfelo_live", f, keep), sc$pair("blend_plus", "blend", keep), sc$pair("xepa_plus", "xepa", keep))
    print(PR |> mutate(across(where(is.double), \(x) round(x, 4))) |> select(a, b, bucket, d, lo, hi, p), n = Inf, width = 200)
    OUT[[paste(f, lab)]] <- PR |> mutate(fo = f, seasons = lab)
  }
}

cli::cli_h1("Late-season residual (R/88): weeks 9–17, standardized coefficients")
L <- G |> filter(week >= 9, !is.na(wei)) |> mutate(across(c(xepa, dvoa, wei, blend), \(x) as.vector(scale(x))))
for (fm in list(margin ~ xepa + dvoa, margin ~ xepa + wei, margin ~ xepa + dvoa + wei, margin ~ blend + dvoa + wei))
  print(round(summary(lm(fm, L))$coefficients[-1, c(1, 4), drop = FALSE], 3))
cli::cli_alert_info("r(total, weighted DVOA) weeks 9–17: {round(cor(L$dvoa, L$wei), 3)}; games {nrow(L)}, seasons {n_distinct(L$season)}")

write_parquet(bind_rows(OUT), file.path(PROJ_ROOT, "data", "processed", "dave_weighted_dev.parquet"))
cli::cli_alert_success("Wrote dave_weighted_dev.parquet")
