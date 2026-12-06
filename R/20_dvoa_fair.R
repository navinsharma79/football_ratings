# =============================================================================
# 20_dvoa_fair.R
# Like-for-like DVOA comparison on DEV (seasons with a week-13 snapshot:
# 2003-2006, 2008, 2010, 2012): each rating gets the same add-ons, fit the same
# way (LOSO over these 7 seasons, within-season z-scores):
#   R alone | R + schedule | R + QB model + QB change + schedule
# for R ∈ {week-13 DVOA, week-13 weighted DVOA, plain EPA opp-adj, nfelo opp-adj}.
# View A only (DVOA snapshots exist only at week 13).
# Output: data/processed/dvoa_fair_dev.parquet
# =============================================================================

options(hyp_team_lib = TRUE, hyp_qb_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "18_qb_model.R"))
stopifnot(H_SPLIT == "DEV")

dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_wk13.csv"), show_col_types = FALSE) |>
  filter(season %in% DEV_SEASONS)
ss <- as.character(sort(unique(dv$season)))
from_dvoa <- function(col) map(ss, \(s) { d <- dv |> filter(season == as.integer(s))
  setNames(d[[col]][match(H$A[[s]]$teams, d$team)], H$A[[s]]$teams) }) |> set_names(ss)

RATINGS <- list(dvoa = from_dvoa("total_dvoa"), wdvoa = from_dvoa("wei_dvoa"),
                plain = ratings_named(rate(H, BASES$plain, "A", as.integer(ss))),
                nfelo = ratings_named(rate(H, BASES$nfelo, "A", as.integer(ss))))
stopifnot(!anyNA(unlist(RATINGS)))
qbm <- qb_features_model("A", 1600)

ADDONS <- list(alone = character(0), sched = "opp_target", qb_sched = c("qb_delta_m", "qb_change", "opp_target"))
res <- imap_dfr(RATINGS, function(R, rn) {
  f <- team_features("A", R) |> select(season, team, qb_change, opp_target) |> left_join(qbm, by = c("season", "team"))
  imap_dfr(ADDONS, function(cols, an) {
    pr <- if (length(cols)) loso_combine(R, f, cols, "A") else map(R, unname)
    sc <- score(H, pr, "A")
    tibble(rating = rn, addon = an, r = mean(sc$r), boot = list(rowMeans(sc$boot)))
  })
})
ref <- res |> filter(rating == "dvoa")
out <- res |> left_join(ref |> select(addon, boot_ref = boot), by = "addon") |>
  mutate(d_vs_dvoa = map2_dbl(boot, boot_ref, \(a, b) mean(a - b)),
         lo = map2_dbl(boot, boot_ref, \(a, b) quantile(a - b, .025)),
         hi = map2_dbl(boot, boot_ref, \(a, b) quantile(a - b, .975)),
         p_gt_dvoa = map2_dbl(boot, boot_ref, \(a, b) mean(a > b))) |>
  select(rating, addon, r, d_vs_dvoa, lo, hi, p_gt_dvoa)
cli::cli_h2("DEV {paste(ss, collapse = ' ')}: same add-ons for every rating (Δ vs DVOA with the same add-on)")
print(out |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
write_parquet(out, file.path(PROJ_ROOT, "data", "processed", "dvoa_fair_dev.parquet"))
