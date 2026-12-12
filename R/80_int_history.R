# =============================================================================
# 80_int_history.R
# The INT model without QB career history (user, 2026-12-11; follows the
# xEPA definition: this season's plays read with league-wide rules, no team-
# or player-specific information from before the season). Test only.
#
# int_model_vd (R/32) estimates a QB's INT tendency as
#   (INTs this sample + INTs in all earlier seasons + k_q·league) /
#   (attempts this sample + attempts in all earlier seasons + k_q)
# options(xepa_int_history = FALSE) drops the earlier seasons: the tendency
# is this sample's rate shrunk to the league with k_q (≈ 1,126 attempts, a
# league-wide constant from the other seasons). Defense tendency unchanged.
# Variants:
#   adopted   career history in xEPA and in the QB model's play values
#   _inth0x   no history in xEPA; QB model (R/74) as adopted
#   _inth0    no history in xEPA and in the QB model's play values (R/74
#             rebuilt: prior, K, qbv, qbp)
# Tests:
#   team   xEPA game-level test, views A/B, DEV 2001–15, nested LOSO weights
# Adopted 2026-12-12 (user): no history in xEPA (R/32 default), history kept in the
# QB model (qb_int_history, default TRUE). Runs below were made before the
# adoption; to rerun, the baseline needs options(xepa_int_history = TRUE).
#   run    weekly harness + adopted blend (R/36, R/37, R/46 stage A + smooth
#          fade, rest filter), DEV 2003–15
# Run:  Rscript R/80_int_history.R team
#       Rscript R/80_int_history.R run      (steps, then compare)
#       Rscript R/80_int_history.R compare
# Outputs: int_history_team_dev.parquet, int_history_preds{TAG}.parquet,
#          int_history_dev.parquet
# =============================================================================

ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
args <- commandArgs(trailingOnly = TRUE); MODE <- if (length(args)) args[1] else "run"
LOGS <- file.path(ROOT, "data", "processed", "logs"); PROC <- file.path(ROOT, "data", "processed")

if (MODE == "team") {
  source(file.path(ROOT, "R", "xepa.R"))
  build <- function() { T <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) xepa_cols(S, s, raw = TRUE)))); as_AB(nested(list(x = T), \(v) XCOLS), list(x = T)) }
  options(xepa_int_history = TRUE); R1 <- build(); options(xepa_int_history = FALSE); R0 <- build()
  res <- compare(H, R0$A, R0$B, R1$A, R1$B) |> mutate(variant = "INT tendency: this season only", .before = 1)
  cli::cli_h1("xEPA without QB career INT history vs adopted, DEV 2001–15, game-level future margin")
  print(res |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
  write_parquet(res, file.path(PROC, "int_history_team_dev.parquet"))
  quit(save = "no")
}
VAR <- list(`_inth0x` = c(qbx = ""), `_inth0` = c(qbx = "_inth0"))
OPT <- function(tag) sprintf('options(xepa_int_history = FALSE, qb_prior_tag = "%s", qb_model_x_tag = "%s")', tag, VAR[[tag]][["qbx"]])
if (MODE == "preds") {
  tag <- if (length(args) > 1) args[2] else ""
  if (nzchar(tag)) options(xepa_int_history = FALSE, qb_prior_tag = tag, qb_model_x_tag = VAR[[tag]][["qbx"]])
  options(preseason_lib = TRUE)
  source(file.path(ROOT, "R", "46_preseason_last.R"))
  A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A$pred; G$blend <- stageB_smooth(A$pred)
  cat("Stage A:", paste(names(A$coef), A$coef, collapse = " "), "\n")
  h <- 16 / (16 + G$n); X <- cbind(pre = A$pred, pre_h = A$pred * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home)
  cat("Fade at K 16:", paste(colnames(X), round(lm.fit(X, G$margin)$coefficients, 3), collapse = " "), "\n")
  arrow::write_parquet(G |> dplyr::select(game_id, season, week, margin, n, pre, blend, xepa, qbv, qbp, spread_line, nfelo_live),
                       file.path(PROC, paste0("int_history_preds", tag, ".parquet")))
  quit(save = "no")
}
run <- function(expr, log) {
  st <- system2("Rscript", c("-e", shQuote(expr)), stdout = file.path(LOGS, log), stderr = file.path(LOGS, log))
  if (st != 0) stop("step failed, see ", log)
  cli::cli_alert_success("{log}")
}
src <- function(f) sprintf('source("%s")', file.path(ROOT, "R", f))
preds <- function(tag) run(sprintf('commandArgs <- function(...) c("preds", "%s"); %s', tag, src("80_int_history.R")), paste0("80c_preds", tag, ".log"))
if (MODE == "run") {
  if (!file.exists(file.path(PROC, "int_history_preds.parquet"))) preds("")
  run(sprintf('options(xepa_int_history = FALSE, qb_int_history = FALSE, qb_model_x_tag = "_inth0"); commandArgs <- function(...) "build"; %s', src("74_qb_model_x.R")), "80q_qb_model_x_inth0.log")
  for (tag in names(VAR)) {
    run(paste(OPT(tag), src("36_weekly_qb.R"), sep = "; "), paste0("80a_weekly_qb", tag, ".log"))
    run(paste(OPT(tag), src("37_weekly_prior.R"), sep = "; "), paste0("80b_weekly_prior", tag, ".log"))
    preds(tag)
  }
}

options(weekly_lib = TRUE)
source(file.path(ROOT, "R", "35_weekly_harness.R"))
TAGS <- c(adopted = "", no_hist_xepa = "_inth0x", no_hist_both = "_inth0")
TAGS <- TAGS[file.exists(file.path(PROC, paste0("int_history_preds", TAGS, ".parquet")))]
G <- NULL
for (nm in names(TAGS)) {
  x <- read_parquet(file.path(PROC, paste0("int_history_preds", TAGS[[nm]], ".parquet")))
  keep <- c("pre", "blend", "xepa", "qbv", "qbp")
  if (is.null(G)) G <- x |> rename_with(\(v) paste0(v, "_", nm), all_of(keep)) else {
    stopifnot(identical(G$game_id, x$game_id)); G <- G |> bind_cols(x |> select(all_of(keep)) |> rename_with(\(v) paste0(v, "_", nm))) }
}
G <- G |> mutate(bucket = factor(cut(week, c(0, 1, 4, 8, 12, 17), labels = c("1", "2-4", "5-8", "9-12", "13-17"))))
sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(map_dfr(names(TAGS), \(nm) sc$summ(paste0("blend_", nm))), map_dfr(names(TAGS), \(nm) sc$summ(paste0("pre_", nm))),
                 map_dfr(names(TAGS), \(nm) sc$summ(paste0("xepa_", nm))), sc$summ("spread_line"))
cli::cli_h2("DEV 2003–15, rest games out (xepa_ = in-season xEPA term alone, weeks 2+)")
print(sc$wide(tab), width = 200)
others <- setdiff(names(TAGS), "adopted")
cli::cli_h2("Paired differences vs adopted")
print(bind_rows(map(others, \(nm) sc$pair(paste0("blend_", nm), "blend_adopted")), map(others, \(nm) sc$pair(paste0("pre_", nm), "pre_adopted")),
                map(others, \(nm) sc$pair(paste0("xepa_", nm), "xepa_adopted"))) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
d <- G |> group_by(season, bucket) |> summarise(across(starts_with("blend_"), \(x) cor(x, margin)), .groups = "drop") |> group_by(season) |>
  summarise(across(all_of(paste0("blend_", others)), \(x) mean(x - blend_adopted)))
for (nm in others) { v <- d[[paste0("blend_", nm)]]
  cat(sprintf("%s: seasons > 0 %d of %d; 2003–08 %+.4f, 2009–15 %+.4f\n", nm, sum(v > 0), length(v), mean(v[d$season <= 2008]), mean(v[d$season > 2008]))) }
write_parquet(G, file.path(PROC, "int_history_dev.parquet"))
