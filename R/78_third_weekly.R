# =============================================================================
# 78_third_weekly.R
# The three R/77 candidates for the offense third-down piece, through the
# weekly harness and the adopted blend (user, 2026-12-11). Test only.
#   _t3both05  target both (team early downs + QB prior), pull m 0.5
#   _t3qb1     target the QB's projected level, pull m 1 (estimated)
#   _t3team05  target the team's early downs (as adopted), pull m 0.5
# Each candidate (hook: R/_third_variant.R) changes xEPA everywhere: the LOSO
# weights, the weekly ratings (R/36), last season's ratings (R/37, R/46).
# Then the adopted blend (stage A p_xepa + p2_tot + qbp, smooth fade, rest
# filter, R/74 QB terms) is refit LOSO. Scored on DEV 2003–15 by week bucket,
# paired vs the adopted xEPA; also the in-season xEPA term alone (weeks 2+).
# Baseline ('adopted', tag "") was R/33's piece when run (2026-12-11); the team
# target at pull 0.5 is now the default, so reproduce with options(xepa_third_off = "r33").
# Run:  Rscript R/78_third_weekly.R run [TAGS]   (steps per tag, then compare)
#       Rscript R/78_third_weekly.R compare
# Outputs: weekly_qb_dev{TAG}, weekly_prior_dev{TAG}, third_weekly_preds{TAG},
#          third_weekly_dev.parquet
# =============================================================================

ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
args <- commandArgs(trailingOnly = TRUE)
CAND <- list(`_t3both05` = list(target = "both", m = 0.5), `_t3qb1` = list(target = "qb", m = 1), `_t3team05` = list(target = "team", m = 0.5))
OPT <- function(tag) if (nzchar(tag)) sprintf('options(xepa_third_off = list(target = "%s", m = %s), qb_prior_tag = "%s")', CAND[[tag]]$target, CAND[[tag]]$m, tag) else "invisible(0)"
LOGS <- file.path(ROOT, "data", "processed", "logs"); PROC <- file.path(ROOT, "data", "processed")

if (length(args) && args[1] == "preds") {
  tag <- if (length(args) > 1) args[2] else ""
  if (nzchar(tag)) options(xepa_third_off = CAND[[tag]], qb_prior_tag = tag)
  options(preseason_lib = TRUE)
  source(file.path(ROOT, "R", "46_preseason_last.R"))
  A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A$pred; G$blend <- stageB_smooth(A$pred)
  cat("Stage A:", paste(names(A$coef), A$coef, collapse = " "), "\n")
  arrow::write_parquet(G |> dplyr::select(game_id, season, week, margin, n, pre, blend, xepa, p_xepa, qbv, qbp, spread_line, nfelo_live),
                       file.path(PROC, paste0("third_weekly_preds", tag, ".parquet")))
  quit(save = "no")
}
run <- function(expr, log) {
  st <- system2("Rscript", c("-e", shQuote(expr)), stdout = file.path(LOGS, log), stderr = file.path(LOGS, log))
  if (st != 0) stop("step failed, see ", log)
  cli::cli_alert_success("{log}")
}
src <- function(f) sprintf('source("%s")', file.path(ROOT, "R", f))
preds <- function(tag) run(sprintf('commandArgs <- function(...) c("preds", "%s"); %s', tag, src("78_third_weekly.R")), paste0("78c_preds", tag, ".log"))
if (!length(args)) args <- c("run", names(CAND))
if (args[1] == "run") {
  if (!file.exists(file.path(PROC, "third_weekly_preds.parquet"))) preds("")
  for (tag in args[-1]) {
    run(paste(OPT(tag), src("36_weekly_qb.R"), sep = "; "), paste0("78a_weekly_qb", tag, ".log"))
    run(paste(OPT(tag), src("37_weekly_prior.R"), sep = "; "), paste0("78b_weekly_prior", tag, ".log"))
    preds(tag)
  }
}

options(weekly_lib = TRUE)
source(file.path(ROOT, "R", "35_weekly_harness.R"))
TAGS <- c(adopted = "", setNames(names(CAND), sub("^_t3", "", names(CAND))))
TAGS <- TAGS[file.exists(file.path(PROC, paste0("third_weekly_preds", TAGS, ".parquet")))]
G <- NULL
for (nm in names(TAGS)) {
  x <- read_parquet(file.path(PROC, paste0("third_weekly_preds", TAGS[[nm]], ".parquet")))
  keep <- c("pre", "blend", "xepa", "p_xepa")
  if (is.null(G)) G <- x |> rename_with(\(v) paste0(v, "_", nm), all_of(keep)) else {
    stopifnot(identical(G$game_id, x$game_id)); G <- G |> bind_cols(x |> select(all_of(keep)) |> rename_with(\(v) paste0(v, "_", nm))) }
}
G <- G |> mutate(bucket = factor(cut(week, c(0, 1, 4, 8, 12, 17), labels = c("1", "2-4", "5-8", "9-12", "13-17"))))
cat(sprintf("Games %d; variants: %s\n", nrow(G), paste(names(TAGS), collapse = ", ")))
sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(map_dfr(names(TAGS), \(nm) sc$summ(paste0("blend_", nm))), map_dfr(names(TAGS), \(nm) sc$summ(paste0("pre_", nm))),
                 map_dfr(names(TAGS), \(nm) sc$summ(paste0("xepa_", nm))), sc$summ("spread_line"))
cli::cli_h2("DEV 2003–15, rest games out: r by week bucket (xepa_ = in-season xEPA term alone, weeks 2+)")
print(sc$wide(tab), width = 200)
cli::cli_h2("Paired differences vs adopted xEPA")
others <- setdiff(names(TAGS), "adopted")
print(bind_rows(map(others, \(nm) sc$pair(paste0("blend_", nm), "blend_adopted")), map(others, \(nm) sc$pair(paste0("pre_", nm), "pre_adopted")),
                map(others, \(nm) sc$pair(paste0("xepa_", nm), "xepa_adopted"))) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(G, file.path(PROC, "third_weekly_dev.parquet"))
