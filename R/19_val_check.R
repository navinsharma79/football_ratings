# =============================================================================
# 19_val_check.R
# The single VAL check of the pre-declared finalists (analysis/overnight_log.md,
# commit 0ad5715). Two modes, separate processes:
#
#   Rscript R/19_val_check.R freeze
#       DEV only. Fit and save everything VAL will use: team-feature
#       coefficients on all 15 DEV seasons (within-season z-scores), per view.
#       QB model coefficients come from DEV QB-seasons inside 18_qb_model.R.
#   H_SPLIT=VAL RUN_VAL=1 Rscript R/19_val_check.R val
#       VAL 2016-2020. Build features, apply frozen coefficients, score.
#
# Candidates: V0 plain, V1 nfelo, V2 V0+sched, V3 V1+sched,
#             V4 V0+QB model+QB change+sched, V5 V1+QB model+QB change+sched;
#             DVOA week-13 benchmark (2017-2018).
# Outputs: data/processed/val_frozen.rds (freeze), data/processed/val_results.rds (val)
# =============================================================================

MODE <- commandArgs(TRUE)[1]
stopifnot(MODE %in% c("freeze", "val"))
options(hyp_team_lib = TRUE, hyp_qb_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "18_qb_model.R"))
stopifnot((MODE == "freeze" && H_SPLIT == "DEV") || (MODE == "val" && H_SPLIT == "VAL"))

K_FROZEN <- 1600
SPECS <- list(V2 = list(base = "plain", cols = "opp_target"),
              V3 = list(base = "nfelo", cols = "opp_target"),
              V4 = list(base = "plain", cols = c("qb_delta_m", "qb_change", "opp_target")),
              V5 = list(base = "nfelo", cols = c("qb_delta_m", "qb_change", "opp_target")))
FROZEN_FILE <- file.path(PROJ_ROOT, "data", "processed", "val_frozen.rds")

rb_all <- map(BASES, \(b) list(A = ratings_named(rate(H, b, "A")), B = ratings_named(rate(H, b, "B"))))
feats <- map(names(BASES), function(bn) map(c(A = "A", B = "B"), function(v)
  team_features(v, rb_all[[bn]][[v]]) |> select(season, team, qb_change, opp_target) |>
    left_join(qb_features_model(v, K_FROZEN), by = c("season", "team")))) |> set_names(names(BASES))

zpred <- function(base_ratings, f, cols, cf, view) {
  d <- imap_dfr(base_ratings, \(r, s) tibble(season = as.integer(s), team = names(r), R = r)) |>
    left_join(f, by = c("season", "team")) |>
    group_by(season) |> mutate(across(c(R, all_of(cols)), \(x) coalesce(zs(x), 0))) |> ungroup()
  map(names(base_ratings), function(s) {
    te <- d |> filter(season == as.integer(s))
    setNames(as.vector(as.matrix(te[, c("R", cols)]) %*% cf), te$team)[H[[view]][[s]]$teams]
  }) |> set_names(names(base_ratings))
}

if (MODE == "freeze") {
  frozen <- imap(SPECS, function(sp, id) map(c(A = "A", B = "B"), \(v)
    coef_full(rb_all[[sp$base]][[v]], feats[[sp$base]][[v]], sp$cols, v)))
  saveRDS(list(coefs = frozen, k = K_FROZEN, qb_coefs = coefs_all, specs = SPECS,
               created = Sys.time(), declared_in = "0ad5715"), FROZEN_FILE)
  cli::cli_alert_success("Frozen coefficients:")
  walk2(frozen, names(frozen), \(cf, id) cat(id, ": A", paste(names(cf$A), cf$A, sep = "=", collapse = " "), "\n"))
  quit(save = "no")
}

# --- VAL --------------------------------------------------------------------------------------
fz <- readRDS(FROZEN_FILE)
cand <- list(V0 = map(rb_all$plain, \(x) map(x, unname)), V1 = map(rb_all$nfelo, \(x) map(x, unname)))
for (id in names(SPECS)) {
  sp <- SPECS[[id]]
  cand[[id]] <- map(c(A = "A", B = "B"), \(v) zpred(rb_all[[sp$base]][[v]], feats[[sp$base]][[v]], sp$cols, fz$coefs[[id]][[v]], v))
}
abs_r <- imap_dfr(cand, \(cv, id) tibble(id = id, rA = mean(score(H, cv$A, "A")$r), rB = mean(score(H, cv$B, "B")$r),
                                         rA_by_season = paste(round(score(H, cv$A, "A")$r, 3), collapse = " ")))
pairs <- list(c("V5", "V1"), c("V5", "V0"), c("V2", "V0"), c("V4", "V2"), c("V1", "V0"), c("V3", "V1"), c("V5", "V3"))
cmp <- map_dfr(pairs, \(p) compare(H, cand[[p[1]]]$A, cand[[p[1]]]$B, cand[[p[2]]]$A, cand[[p[2]]]$B) |>
                 mutate(comparison = paste(p, collapse = " vs "), .before = 1))

cli::cli_h1("VAL 2016-2020 (single pre-declared look)")
print(abs_r |> mutate(across(where(is.double), \(x) round(x, 3))), width = 200)
print(cmp |> select(comparison, dA, dA_lo, dA_hi, pA, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 3))), width = 200)

# DVOA week-13 benchmark, 2017-2018 (VAL seasons with a snapshot)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_wk13.csv"), show_col_types = FALSE) |>
  filter(season %in% c(2017, 2018), through_week == 13)
ss <- as.character(sort(unique(dv$season)))
dvr <- map(ss, \(s) { d <- dv |> filter(season == as.integer(s)); d$total_dvoa[match(H$A[[s]]$teams, d$team)] }) |> set_names(ss)
stopifnot(!anyNA(unlist(dvr)))
dv_cmp <- map_dfr(c("V0", "V1", "V5"), \(id) compare(H, cand[[id]]$A[ss], cand[[id]]$A[ss] |> map(\(x) x * 0 + rnorm(length(x))), dvr, dvr |> map(\(x) x * 0 + rnorm(length(x)))) |>
                    transmute(comparison = paste(id, "vs DVOA wk13"), n_seasons, r_cand = rA, d = dA, d_lo = dA_lo, d_hi = dA_hi, p = pA))
cli::cli_h2("Week-13 DVOA benchmark, 2017-2018 (view A only)")
cat("DVOA wk13 r =", round(mean(score(H, dvr, "A")$r), 3), "\n")
print(dv_cmp |> mutate(across(where(is.double), \(x) round(x, 3))), width = 200)

saveRDS(list(abs = abs_r, cmp = cmp, dvoa = dv_cmp, frozen = fz), file.path(PROJ_ROOT, "data", "processed", "val_results.rds"))
cli::cli_alert_success("Wrote val_results.rds")
