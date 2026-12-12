# =============================================================================
# 90_big_play_shape.R
# Diminishing value of long gains (user, 2026-12-12: the step from 40 to 50
# yards should count for less than the step from 30 to 40; earlier caps
# gained little, so look at the shape in more depth).
# Football logic: yards past the first wave of defenders depend more on one
# missed tackle or a bad angle by one safety than on the offense's design or
# the defense's scheme, so they say less about next week. EPA counts every
# yard at full value (through field position); DVOA's success points grow
# with yardage but stop at 40 yards (+5).
# Shape: a run or completion of g yards past a knee k counts as
#   lin_k_c   k + c·(g − k) yards  (c 0 = a cap at k; R/32 capped at 20/30 on
#             the full season; R/86 cap20 / cap40 weekly)
#   log_k     k + k·ln(1 + (g − k)/k) (slope 1 at k, ½ at 2k, ⅓ at 3k)
# valued as 1st & 10 at the shortened spot (EP model of R/32, as the caps);
# a long TD becomes the EP of that spot. Fumbles and INTs untouched.
# Side / type variants of one shape: offense only (defenses keep full
# value), defense only, runs only, passes only.
# Weights refit (nested LOSO); weekly ratings with those weights.
# e_*: the shape in weeks 2–8 of the weekly ratings only (base weights).
# DEV only; no VAL/TEST.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
DIR <- file.path(PROJ_ROOT, "data", "processed", paste0("big_play", if (is.null(TYPES_BASE)) "" else paste0("_", TYPES_BASE_NAME)))
TYPES_OVERRIDE <- TYPES_BASE

i_run <- pt == "run" & !f_fum
i_pas <- pt == "pass" & f_comp & !f_fum & !f_int
big_delta <- function(k, c = NA, shape = "lin", which = c("run", "pass")) {
  i <- which((("run" %in% which & i_run) | ("pass" %in% which & i_pas)) & yg > k & !is.na(P$ep))
  g <- yg[i]; ge <- if (shape == "lin") k + c * (g - k) else k + k * log1p((g - k) / k)
  d <- numeric(nrow(P)); d[i] <- ep_at(P$yardline_100[i] - ge) - P$ep[i] - P$epa[i]; d
}
shape_mod <- function(d, off = TRUE, def = TRUE) \(x, r, s, wk) { if (off) x$vo <- x$vo + d; if (def) x$vd <- x$vd + d; x }
mk <- function(d, ...) list(mod = shape_mod(d, ...), types = TYPES_OVERRIDE)

SH <- list(lin_10_25 = c(10, .25), lin_10_50 = c(10, .5), lin_20_0 = c(20, 0), lin_20_25 = c(20, .25), lin_20_50 = c(20, .5),
           lin_30_25 = c(30, .25), lin_30_50 = c(30, .5), lin_40_0 = c(40, 0), lin_40_50 = c(40, .5))
D <- c(map(SH, \(p) big_delta(p[1], p[2])), list(log_10 = big_delta(10, shape = "log"), log_20 = big_delta(20, shape = "log"), log_30 = big_delta(30, shape = "log")))
cli::cli_h2("Plays changed and mean value change (offense side, EPA per changed play)")
print(imap_dfr(D, \(d, nm) tibble(shape = nm, plays = sum(d != 0), per_season = round(sum(d != 0) / 15), mean_change = round(mean(d[d != 0]), 2))), n = Inf)

PK <- getOption("big_play_side_shape", list(k = 20, c = NA, shape = "log"))   # shape for the side / type variants
dp <- \(which = c("run", "pass")) big_delta(PK$k, PK$c, PK$shape, which)
V <- c(list(base = list(types = TYPES_OVERRIDE)), map(D, mk),
       list(off_only = mk(dp(), def = FALSE), def_only = mk(dp(), off = FALSE), run_only = mk(dp("run")), pass_only = mk(dp("pass"))))
# early only: the shape in weekly ratings for weeks 2–8 (small samples), full value from week 9; weights as base
early_shape <- \(d) list(refit = FALSE, types = TYPES_OVERRIDE, mod = \(x, r, s, wk) { if (!is.na(wk) && wk <= 8) { x$vo <- x$vo + d; x$vd <- x$vd + d }; x })
V <- c(V, list(e_lin_40_0 = early_shape(D$lin_40_0), e_lin_30_50 = early_shape(D$lin_30_50), e_log_30 = early_shape(D$log_30), e_lin_20_50 = early_shape(D$lin_20_50)))
RES <- run_all(V, DIR, force = commandArgs(TRUE))
if (is.null(TYPES_OVERRIDE)) stopifnot(max(abs(unlist(RES$base$R$A) - unlist(XEPA_R$A))) < 1e-10)

S1 <- score_variants(RES)
cli::cli_h1("Big-play shape: Δr vs base xEPA")
print(S1$SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
cli::cli_h2("r levels (DVOA games 2009–15; all games 2003–15), with DVOA and wEPA")
print_levels(S1$LEV)
cli::cli_h2("Weights per variant (median over folds) and λ")
print(weights_tab(RES), n = Inf, width = 250)
write_parquet(S1$SUM, file.path(PROJ_ROOT, "data", "processed", paste0("big_play_summary_dev", if (is.null(TYPES_BASE)) "" else paste0("_", TYPES_BASE_NAME), ".parquet")))
write_parquet(S1$DET, file.path(PROJ_ROOT, "data", "processed", paste0("big_play_detail_dev", if (is.null(TYPES_BASE)) "" else paste0("_", TYPES_BASE_NAME), ".parquet")))
cli::cli_alert_success("Wrote big_play_summary_dev.parquet, big_play_detail_dev.parquet")
