# =============================================================================
# 69_qb_prior_game.R
# QB model, step 3 (user, 2026-12-11): does the revised QB year-over-year
# prior (R/67 V3: history against each past season's own league mean,
# opponent-adjusted, decay/reliability tuned by inner LOSO) improve game
# margin? Test only; nothing adopted.
#
# The prior enters three places, all rebuilt with the new prior:
#   qbv/qbc  in-season starter vs team baseline (R/36; values shrink to the prior)
#   qbp      preseason starter prior vs the team's s−1 QB baseline (R/37)
#   QB split R/66's QB term (starter value) and the QB part removed from xEPA
# The model is the adopted one: stage A (p_xepa, p2_tot, qbp) + smooth fade,
# rest filter on, DEV 2003–15. Each variant refits everything LOSO.
#
# Priors (tag → file): _v3 R/67 V3; _lh500, _lh1500 R/70 (low-history QBs
# below L career dropbacks get their own prior, V3 for the rest).
# Run:  Rscript R/69_qb_prior_game.R run _lh500 _lh1500  (steps for these priors, then compare)
#       Rscript R/69_qb_prior_game.R compare            (comparison only, every prior with outputs)
#       Rscript R/69_qb_prior_game.R preds TAG          (one blend run; internal)
# Outputs: weekly_qb_dev{TAG}, weekly_prior_dev{TAG}, qb_split_dev{TAG}, qb_prior_game_preds{TAG},
#          qb_prior_game_dev.parquet (per-game predictions, both priors)
# =============================================================================

ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
args <- commandArgs(trailingOnly = TRUE)
PRIORS <- c(`_v3` = "qb_prior_v3_all_dev.parquet", `_lh500` = "qb_prior_lh500_all_dev.parquet", `_lh1500` = "qb_prior_lh1500_all_dev.parquet")
OPT <- function(tag) sprintf('options(qb_prior_file = "%s", qb_prior_tag = "%s")', PRIORS[[tag]], tag)
LOGS <- file.path(ROOT, "data", "processed", "logs")
PROC <- file.path(ROOT, "data", "processed")

if (length(args) && args[1] == "preds") {             # one run of the adopted blend, priors per tag ("" = R/18)
  tag <- if (length(args) > 1) args[2] else ""
  if (nzchar(tag)) options(qb_prior_file = PRIORS[[tag]], qb_prior_tag = tag)
  options(preseason_lib = TRUE)
  source(file.path(ROOT, "R", "46_preseason_last.R"))
  A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A$pred; G$blend <- stageB_smooth(A$pred)
  cat("Stage A:", paste(names(A$coef), A$coef, collapse = " "), "\n")
  cat(sprintf("sd qbp %.3f, sd qbv %.3f, qbc nonzero %.3f\n", sd(G$qbp), sd(G$qbv), mean(G$qbc != 0)))
  X <- { h <- 16 / (16 + G$n); cbind(pre = G$pre, pre_h = G$pre * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
  cat("Fade fit at K 16:", paste(colnames(X), round(lm.fit(X, G$margin)$coefficients, 3), collapse = " "), "\n")
  arrow::write_parquet(G |> dplyr::select(game_id, season, week, margin, n, pre, blend, qbp, qbv, qbc, spread_line, nfelo_live),
                       file.path(PROC, paste0("qb_prior_game_preds", tag, ".parquet")))
  quit(save = "no")
}

run <- function(expr, log) {                           # one step in a fresh R process (memory: one pipeline at a time)
  st <- system2("Rscript", c("-e", shQuote(expr)), stdout = file.path(LOGS, log), stderr = file.path(LOGS, log))
  if (st != 0) stop("step failed, see ", log)
  cli::cli_alert_success("{log}")
}
src <- function(f) sprintf('source("%s")', file.path(ROOT, "R", f))
preds <- function(tag) run(sprintf('commandArgs <- function(...) c("preds", "%s"); %s', tag, src("69_qb_prior_game.R")), paste0("69c_preds", tag, ".log"))
steps <- function(tag) {
  run(paste(OPT(tag), src("36_weekly_qb.R"), sep = "; "), paste0("69a_weekly_qb", tag, ".log"))
  run(paste(OPT(tag), src("37_weekly_prior.R"), sep = "; "), paste0("69b_weekly_prior", tag, ".log"))
  preds(tag)
  run(paste(OPT(tag), src("66_qb_split.R"), sep = "; "), paste0("69d_qb_split", tag, ".log"))
}
if (!length(args)) args <- c("run", "_v3")
if (args[1] == "run") {
  if (!file.exists(file.path(PROC, "qb_prior_game_preds.parquet"))) preds("")
  for (tag in args[-1]) steps(tag)
}

# --- compare: every prior with outputs, against R/18 ---------------------------------------------------------------------
options(weekly_lib = TRUE)
source(file.path(ROOT, "R", "35_weekly_harness.R"))
TAGS <- c(old = "", names(PRIORS)[file.exists(file.path(PROC, paste0("qb_prior_game_preds", names(PRIORS), ".parquet")))])
names(TAGS)[-1] <- sub("^_", "", TAGS[-1])
G <- NULL
for (nm in names(TAGS)) {
  x <- read_parquet(file.path(PROC, paste0("qb_prior_game_preds", TAGS[[nm]], ".parquet")))
  sp <- read_parquet(file.path(PROC, paste0("qb_split_dev", TAGS[[nm]], ".parquet"))) |> select(game_id, split, pre_split)
  x <- x |> left_join(sp, by = "game_id")
  keep <- c("pre", "blend", "qbp", "qbv", "split", "pre_split")
  if (is.null(G)) { G <- x |> rename_with(\(v) paste0(v, "_", nm), all_of(keep)) } else {
    stopifnot(identical(G$game_id, x$game_id)); G <- G |> bind_cols(x |> select(all_of(keep)) |> rename_with(\(v) paste0(v, "_", nm))) }
}
G <- G |> mutate(bucket = factor(cut(week, c(0, 1, 4, 8, 12, 17), labels = c("1", "2-4", "5-8", "9-12", "13-17"))))
cat(sprintf("Games %d; priors: %s\n", nrow(G), paste(names(TAGS), collapse = ", ")))
sc <- make_scorer(G, all_label = "1-17")
lab <- c(old = "R/18 prior (adopted)", v3 = "V3 prior", lh500 = "low-history prior, L 500", lh1500 = "low-history prior, L 1500")
tab <- bind_rows(map_dfr(names(TAGS), \(nm) sc$summ(paste0("blend_", nm), label = paste("blend,", lab[[nm]]))),
                 map_dfr(names(TAGS), \(nm) sc$summ(paste0("pre_", nm), label = paste("preseason,", lab[[nm]]))),
                 map_dfr(names(TAGS), \(nm) sc$summ(paste0("split_", nm), label = paste("QB split,", lab[[nm]]))),
                 sc$summ("spread_line", label = "spread"), sc$summ("nfelo_live", nf_seasons, "nfelo (2009-15)"))
cli::cli_h2("DEV 2003–15, rest games out: r by week bucket")
print(sc$wide(tab), width = 200)
cli::cli_h2("Paired differences vs the R/18 prior")
others <- setdiff(names(TAGS), "old")
print(bind_rows(map(others, \(nm) sc$pair(paste0("blend_", nm), "blend_old")), map(others, \(nm) sc$pair(paste0("split_", nm), "split_old")),
                map(setdiff(others, "v3"), \(nm) sc$pair(paste0("blend_", nm), "blend_v3"))) |>
        filter(bucket %in% c("1", "2-4", "5-8", "9-12", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("Blend Δr vs R/18 by starter change (season-mean r), weeks 2+")
print(map_dfr(others, \(nm) G |> filter(week >= 2) |> mutate(chg = if_else(qbc != 0, "change", "same")) |> group_by(bucket, chg, season) |>
  summarise(d = cor(.data[[paste0("blend_", nm)]], margin) - cor(blend_old, margin), n = n(), .groups = "drop") |>
  group_by(bucket, chg) |> summarise(games = sum(n), d = round(mean(d), 4), .groups = "drop") |> mutate(prior = nm)) |>
  pivot_wider(names_from = prior, values_from = d), n = Inf)
write_parquet(G, file.path(PROC, "qb_prior_game_dev.parquet"))
