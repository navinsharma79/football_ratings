# =============================================================================
# 89_opp_type.R
# Opponent adjustment by play type (user, 2026-12-12: "a no brainer, we should
# do this"; go further with finer types, e.g. inside / outside runs, short
# sideline / middle / deep passes, accepting that the samples get small).
# Football logic: a defense can be strong against the run and weak against
# the pass (or against deep passes and not short ones); a play should be
# adjusted for the opponent's strength against that kind of play, and a team
# that leans on what its opponents defend badly should not get that credit.
# Variants (machinery in R/_variant_lib.R; weights refit, nested LOSO):
#   t3        pass / run / other (play_type; R/86 opp_type, must reproduce)
#   t3d       pass = every QB dropback (scrambles with passes), run, other
#   depth_L   pass short / deep, run inside (middle, guard) / outside
#             (tackle, end), fine deviations ridge L plays
#   user_L    pass short sideline / short middle / deep, runs as depth_L
#   full_L    pass short|deep × left|middle|right, runs by gap and side (7)
#   Unknown direction (sacks, scrambles, no location) is its own fine type.
# nflfastR has no pass length or location before 2006: in 2001–05 passes stay
# one type, so the pass splits are also scored on 2006–15 only.
# DEV only; no VAL/TEST.
# =============================================================================

options(xepa_opp_type = FALSE)                       # compares against xEPA before play-type adjustment (adopted after this test)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
DIR <- file.path(PROJ_ROOT, "data", "processed", "opp_type")

V <- list(
  base = list(),
  t3 = list(types = TY$t3),
  t3d = list(types = TY$t3d),
  depth_100 = list(types = TY$depth, lam_f = 100),
  user_30 = list(types = TY$user, lam_f = 30),
  user_100 = list(types = TY$user, lam_f = 100),
  user_300 = list(types = TY$user, lam_f = 300),
  full_100 = list(types = TY$full, lam_f = 100),
  full_300 = list(types = TY$full, lam_f = 300)
)
cli::cli_h2("Play counts by fine type (DEV, 2006–15)")
k06 <- seas >= 2006
print(map_dfr(c("user", "full"), \(t) tibble(scheme = t, fine = TY[[t]]$fine[k06]) |> count(scheme, fine) |> mutate(per_team_season = round(n / (32 * 10)))), n = Inf)

RES <- run_all(V, DIR, force = commandArgs(TRUE))
o86 <- file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp", "opp_type.rds")
if (file.exists(o86)) { r86 <- readRDS(o86)
  chk <- c(full = max(abs(unlist(RES$t3$R$A) - unlist(r86$R$A))), weekly = max(abs(RES$t3$TW$x - r86$TW$x)))
  cat(sprintf("t3 reproduces R/86 opp_type: full %.1e, weekly %.1e\n", chk["full"], chk["weekly"])); stopifnot(all(chk < 1e-8)) }
stopifnot(max(abs(unlist(RES$base$R$A) - unlist(XEPA_R$A))) < 1e-10)

S1 <- score_variants(RES)
S6 <- score_variants(RES, from = 2006)
cli::cli_h1("Opponent adjustment by play type: Δr vs adopted xEPA, all DEV seasons")
print(S1$SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
cli::cli_h1("Same, 2006–15 only (pass direction known)")
print(S6$SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
cli::cli_h2("r levels (DVOA games 2009–15; all games 2003–15), with DVOA and wEPA")
print_levels(S1$LEV)
cli::cli_h2("r levels, 2006–15")
print_levels(S6$LEV)
cli::cli_h2("Weights per variant (median over folds) and λ")
print(weights_tab(RES), n = Inf, width = 250)
cli::cli_h2("Seasons won, xEPA alone 1–17 and full season A (vs base)")
print(map_dfr(setdiff(names(V), "base"), \(nm) {
  per <- S1$G |> filter(week >= 2) |> group_by(season) |> summarise(d = cor(.data[[paste0("x_", nm)]], margin) - cor(x_base, margin))
  a <- score(H, RES[[nm]]$R$A, "A")$r - score(H, RES$base$R$A, "A")$r
  tibble(variant = nm, weekly_won = sum(per$d > 0), weekly_n = nrow(per), fullA_won = sum(a > 0), fullA_n = length(a)) }))
write_parquet(bind_rows(S1$SUM |> mutate(from = 2001), S6$SUM |> mutate(from = 2006)), file.path(PROJ_ROOT, "data", "processed", "opp_type_summary_dev.parquet"))
write_parquet(bind_rows(S1$DET |> mutate(from = 2001), S6$DET |> mutate(from = 2006)), file.path(PROJ_ROOT, "data", "processed", "opp_type_detail_dev.parquet"))
cli::cli_alert_success("Wrote opp_type_summary_dev.parquet, opp_type_detail_dev.parquet")
