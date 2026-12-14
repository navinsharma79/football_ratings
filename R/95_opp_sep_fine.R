# =============================================================================
# 95_opp_sep_fine.R
# Fully separate opponent adjustment for each fine play type (user, 2026-12-13:
# "like how we do opponent adjustments on run / pass").
#
# R/89 adjusted fine types hierarchically: a coarse (pass/run/other) solve,
# then each fine type's offense and defense effects shrunk toward it (lam_f
# 30–300 plays). Here each fine type is its own two-way solve, exactly as t3
# does for pass and run: a team's deep-pass offense is rated only against the
# deep-pass defenses it faced, with nothing pulled toward its overall pass
# rating. Team column = Σ own share of type t × (league level_t + effect_t).
#   sep_depth   short / deep / no-depth passes; inside / outside runs; other
#   sep_user    deep / short middle / short sideline / no-depth; inside / outside
#   sep_full    6 pass cells + no-depth; middle + 6 run gaps; other
#   *_nolev     same solves, every type's level set to its pass/run/other mean:
#               no credit for the mix within pass or run, so only the
#               opponent adjustment differs from t3
# Unknown-gap runs (about 5 per team-season) are folded into inside runs: too
# few to solve on their own. sep_full: a 1-play ridge in the full-season solve (a team can have no plays in
# a run-gap cell in half a season; weekly solves already use the 60-play ridge). Weights refit (nested LOSO), scored as R/89 against
# t3 (adopted): weekly-DVOA games, xEPA alone by bucket, blend, full season.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
stopifnot(identical(TYPES_BASE_NAME, "t3"))
DIR89 <- file.path(PROJ_ROOT, "data", "processed", "opp_type"); DIR <- file.path(PROJ_ROOT, "data", "processed", "opp_sep")

sep <- function(fine, into) { f <- fine; f[f == "r_x"] <- into; list(coarse = f, fine = f) }
SEP <- list(depth = sep(TY$depth$fine, "r_inside"), user = sep(TY$user$fine, "r_inside"), full = sep(TY$full$fine, "r_mid"))
cli::cli_h2("Types per scheme (plays per team-season, smallest)")
for (nm in names(SEP)) { tb <- table(SEP[[nm]]$fine); n <- sort(tb / (15 * 32))
  cli::cli_alert_info("{nm}: {length(tb)} types; smallest {paste(names(n)[1:3], round(n[1:3]), collapse = ', ')}") }

V <- list(sep_depth = list(types = SEP$depth), sep_user = list(types = SEP$user), sep_full = list(types = SEP$full, ridge0 = 1),
          sep_depth_nolev = list(types = SEP$depth, lev = TY$t3$coarse), sep_user_nolev = list(types = SEP$user, lev = TY$t3$coarse),
          sep_full_nolev = list(types = SEP$full, lev = TY$t3$coarse, ridge0 = 1))
RES <- c(list(t3 = readRDS(file.path(DIR89, "t3.rds"))), run_all(V, DIR, force = commandArgs(TRUE)))
S1 <- score_variants(RES, base = "t3")
cli::cli_h1("Fully separate fine-type opponent adjustment: Δr vs t3 (adopted), all DEV seasons")
print(S1$SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
S6 <- score_variants(RES, base = "t3", from = 2006)
cli::cli_h2("2006–15 only (pass depth/location recorded)")
print(S6$SUM |> select(variant, full_dA, full_dB, dvoa_0915_5.8_d, x_all_2.4_d, x_all_5.8_d, x_all_9.12_d, x_all_13.17_d, x_all_1.17_d,
                       x_all_1.17_lo, x_all_1.17_hi, blend_1.17_d) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
print_levels(S1$LEV |> filter(set == "all_games"))
print(weights_tab(RES), width = 200)
write_parquet(bind_rows(S1$SUM |> mutate(from = 2001), S6$SUM |> mutate(from = 2006)), file.path(PROJ_ROOT, "data", "processed", "opp_sep_summary_dev.parquet"))
cli::cli_alert_success("Wrote opp_sep_summary_dev.parquet")
