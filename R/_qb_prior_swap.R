# =============================================================================
# _qb_prior_swap.R
# Test hook for the QB year-over-year prior (R/69). With
#   options(qb_prior_file = "qb_prior_v3_all_dev.parquet", qb_prior_tag = "_v3")
# set before sourcing, replaces the R/18 `priors` table (QBs missing from the
# file keep their R/18 prior) and gives a suffix for output files, so the
# adopted files are never overwritten. With no option set it changes nothing
# and QB_TAG is "".
# =============================================================================
QB_TAG <- getOption("qb_prior_tag", "")
if (!is.null(getOption("qb_prior_file"))) {
  .np <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "processed", getOption("qb_prior_file")))
  .k <- paste(priors$qb, priors$season); .m <- match(.k, paste(.np$qb, .np$season))
  cli::cli_alert_warning("QB prior swapped from {getOption('qb_prior_file')}: {sum(!is.na(.m))} of {nrow(priors)} QB-seasons replaced; output tag '{QB_TAG}'")
  priors$prior <- ifelse(is.na(.m), priors$prior, .np$prior[.m])
  stopifnot(nzchar(QB_TAG))
  rm(.np, .k, .m)
}
