# =============================================================================
# 79_third_split.R
# Split test for the offense third-down piece (user, 2026-12-11): the
# candidate piece only in the in-season xEPA rating; last season's ratings
# (the preseason model) keep the adopted piece. R/78 showed the QB target
# loses in week 1 because last season's rating, pulled toward last season's
# QB projection, carries that QB into a season where qbp prices the change.
# Blend: the adopted preseason rating (stage A, LOSO) + in-season xEPA from
# the candidate run (R/78 weekly files, candidate's own LOSO weights) + the
# adopted QB terms; smooth fade refit LOSO. DEV 2003–15, rest games out.
# Output: data/processed/third_split_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
PROC <- file.path(PROJ_ROOT, "data", "processed")
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre_adopted <- A$pred
x0 <- G$xepa; G$blend_adopted <- stageB_smooth(A$pred)
TAGS <- c(qb1 = "_t3qb1", both05 = "_t3both05", team05 = "_t3team05")
for (nm in names(TAGS)) {
  f <- read_parquet(file.path(PROC, paste0("third_weekly_preds", TAGS[[nm]], ".parquet")))
  m <- match(G$game_id, f$game_id); stopifnot(!anyNA(m))
  G[[paste0("xepa_", nm)]] <- f$xepa[m]; G[[paste0("blend_full_", nm)]] <- f$blend[m]     # R/78: candidate everywhere
  G$xepa <- f$xepa[m]; G[[paste0("blend_split_", nm)]] <- stageB_smooth(A$pred); G$xepa <- x0
  h <- 16 / (16 + G$n); X <- cbind(pre = A$pred, pre_h = A$pred * h, xepa = f$xepa[m], xepa_h = f$xepa[m] * h, qbv = G$qbv, qbc = G$qbc, home = G$home)
  cat(sprintf("%-7s fade at K 16 (split): %s\n", nm, paste(colnames(X), round(lm.fit(X, G$margin)$coefficients, 3), collapse = " ")))
}
stopifnot(identical(G$xepa, x0))
sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(sc$summ("blend_adopted"), map_dfr(names(TAGS), \(nm) sc$summ(paste0("blend_split_", nm))),
                 map_dfr(names(TAGS), \(nm) sc$summ(paste0("blend_full_", nm))), sc$summ("spread_line"))
cli::cli_h2("DEV 2003–15, rest games out: split (candidate in-season only) vs full (candidate everywhere, R/78)")
print(sc$wide(tab), width = 200)
cli::cli_h2("Paired differences vs adopted")
print(bind_rows(map(names(TAGS), \(nm) sc$pair(paste0("blend_split_", nm), "blend_adopted")), sc$pair("blend_split_qb1", "blend_split_team05")) |>
        mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
d <- G |> group_by(season, bucket) |> summarise(across(starts_with("blend_"), \(x) cor(x, margin)), .groups = "drop") |> group_by(season) |>
  summarise(across(starts_with("blend_split"), \(x) mean(x - blend_adopted)))
cat("Seasons with a gain (split vs adopted):", paste(names(TAGS), map_int(names(TAGS), \(nm) sum(d[[paste0("blend_split_", nm)]] > 0)), sep = " ", collapse = ", "), "of", nrow(d),
    "| 2003–08 / 2009–15:", paste(names(TAGS), map_chr(names(TAGS), \(nm) { v <- d[[paste0("blend_split_", nm)]]; sprintf("%+.4f / %+.4f", mean(v[d$season <= 2008]), mean(v[d$season > 2008])) }), collapse = "; "), "\n")
write_parquet(G |> select(game_id, season, week, margin, n, starts_with("blend_"), starts_with("xepa_"), pre_adopted, qbv, qbc, spread_line),
              file.path(PROC, "third_split_dev.parquet"))
