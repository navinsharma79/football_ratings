# =============================================================================
# 91_third_by_week.R
# Third-down piece by week of the season (user, 2026-12-12: third downs are
# noisy and high leverage, so pull them harder toward the team's overall rate
# early and less later).
# What the piece does now: a team's third-down conversion over expected is
# pulled toward its early-down success, θ̂ = target + B·(r − target), with
#   offense  B = σu² / (σu² + m·p̄(1 − p̄)/n), m 0.5 (adopted 2026-12-11)
#   defense  the same with m 1 (R/33)
# n = the team's third downs so far, so B already grows through the season:
# at m 0.5, B ≈ 0.17 after 4 games and ≈ 0.5 at a full season. R/86 found
# the piece costs weekly xEPA in weeks 5–8 and helps later, so the question is
# which way the early pull should move.
# Variants change the weekly ratings only (adopted weights; full-season
# ratings unchanged):
#   off_m{M}   offense pull m at every week (0 = no pull: own record; Inf =
#              the full pull to the target); off_none: no offense piece
#   def_m{M}   same for the defense (adopted m 1); def_none
#   both_none  no third-down piece at all, weekly (R/86 no_third, weekly only)
#   off_tn     offense, m 0.5, B also counting the noise in the target
#              (early-down success from few plays):
#              B = (σu² + c²·p_e(1 − p_e)/n_e) / (σu² + c²·p_e(1 − p_e)/n_e + m·p̄(1 − p̄)/n)
#   *_early    a variant in weeks 2–8 only, the adopted piece from week 9
# DEV 2003–15 weekly; no VAL/TEST.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
DIR <- file.path(PROJ_ROOT, "data", "processed", paste0("third_week", if (is.null(TYPES_BASE)) "" else paste0("_", TYPES_BASE_NAME)))
TYPES_OVERRIDE <- TYPES_BASE

TE <- environment(THIRD_OFF)
third_off_m <- function(rows, s, m, tn = FALSE) {
  s <- as.character(s); C <- TE$CONST[[s]]
  t3 <- TE$team_feats(rows, rep(NA_real_, nrow(P)))
  c1 <- unname(C$b["sre"]); tgt <- c1 * t3$sre; ex <- 0
  if (tn) { re <- rows[early[rows]]; pe <- mean(succ[re], na.rm = TRUE); ne <- table(P$posteam[re])
    ex <- c1^2 * pe * (1 - pe) / as.vector(ne[t3$tm]) }
  B <- if (is.infinite(m)) 0 else (C$s2u + ex) / (C$s2u + ex + m * C$pv / t3$n)
  th <- tgt + B * (t3$r - tgt)
  r3 <- rows[td3[rows] & !is.na(p_lg[rows])]
  a <- numeric(nrow(P)); a[r3] <- -(conv[r3] - (p_lg[r3] + th[match(P$posteam[r3], t3$tm)])) * delta[r3]; a
}
third_def_m <- function(rows, s, m) {
  C <- TDC[[as.character(s)]]$def; r3 <- rows[td3[rows]]; re <- rows[early[rows]]
  sre <- tibble(tm = P$defteam[re], sc = succ[re]) |> mutate(sc = sc - mean(sc)) |> group_by(tm) |> summarise(sre = mean(sc))
  t3 <- tibble(tm = P$defteam[r3], x = conv[r3] - p_lg[r3]) |> group_by(tm) |> summarise(n = n(), r = mean(x)) |>
    left_join(sre, by = "tm") |> mutate(sre = coalesce(sre, 0), B = if (is.infinite(m)) 0 else C$s2u / (C$s2u + m * C$pv / n),
                                        th = C$c * sre + B * (r - C$c * sre))
  a <- numeric(nrow(P)); a[r3] <- -(conv[r3] - (p_lg[r3] + t3$th[match(P$defteam[r3], t3$tm)])) * delta[r3]; a
}
local({                                                    # the rewritten pieces reproduce the adopted ones
  r <- week_S(2010, 7)$rows
  stopifnot(max(abs(third_off_m(r, "2010", 0.5) - THIRD_OFF(r, "2010"))) < 1e-12,
            max(abs(third_def_m(r, "2010", 1) - third_adj(r, "2010")$def)) < 1e-12)
})

# swap the offense and/or defense piece; early = weeks 2–8 only
sw <- function(off = NULL, def = NULL, early_only = FALSE) list(refit = FALSE, types = TYPES_OVERRIDE, mod = function(x, r, s, wk) {
  if (is.na(wk) || (early_only && wk > 8)) return(x)
  if (!is.null(off)) x$vo <- x$vo - THIRD_OFF(r, s) + (if (identical(off, "none")) 0 else off(r, s))
  if (!is.null(def)) x$vd <- x$vd - third_adj(r, s)$def + (if (identical(def, "none")) 0 else def(r, s))
  x })
om <- \(m, tn = FALSE) \(r, s) third_off_m(r, s, m, tn)
dm <- \(m) \(r, s) third_def_m(r, s, m)
V <- list(
  base = list(refit = FALSE, types = TYPES_OVERRIDE),
  off_m0 = sw(om(0)), off_m0.1 = sw(om(0.1)), off_m0.15 = sw(om(0.15)), off_m0.2 = sw(om(0.2)), off_m0.25 = sw(om(0.25)),
  off_m0.3 = sw(om(0.3)), off_m0.35 = sw(om(0.35)), off_m0.4 = sw(om(0.4)), off_m1 = sw(om(1)), off_m2 = sw(om(2)), off_mInf = sw(om(Inf)), off_none = sw("none"),
  def_m0 = sw(def = dm(0)), def_m0.5 = sw(def = dm(0.5)), def_m2 = sw(def = dm(2)), def_mInf = sw(def = dm(Inf)), def_none = sw(def = "none"),
  both_none = sw("none", "none"), off_tn = sw(om(0.5, TRUE)),
  off_m2_early = sw(om(2), early_only = TRUE), off_m0_early = sw(om(0), early_only = TRUE),
  off_none_early = sw("none", early_only = TRUE), both_none_early = sw("none", "none", early_only = TRUE)
)
RES <- run_all(V, DIR, force = commandArgs(TRUE))

S1 <- score_variants(RES)
cli::cli_h1("Third-down piece by week: Δr vs adopted (weekly ratings only)")
print(S1$SUM |> select(-starts_with("full_")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
cli::cli_h2("Δ xEPA alone by bucket, with 95% interval")
print(S1$DET |> filter(what == "x_all") |> mutate(across(where(is.double), \(x) round(x, 4))) |>
        transmute(variant, bucket, d = sprintf("%+.4f [%+.4f, %+.4f]", d, lo, hi)) |> pivot_wider(names_from = bucket, values_from = d), n = Inf, width = 250)
cli::cli_h2("Offense B by games played (m 0.5 adopted; median over teams, 2010)")
print(map_dfr(c(3, 5, 9, 13, 18), \(w) { r <- week_S(2010, w)$rows; C <- TE$CONST[["2010"]]; t3 <- TE$team_feats(r, rep(NA_real_, nrow(P)))
  tibble(games = w - 1, third_downs = median(t3$n), B_m0.5 = median(C$s2u / (C$s2u + 0.5 * C$pv / t3$n)), B_m1 = median(C$s2u / (C$s2u + C$pv / t3$n))) }) |>
  mutate(across(where(is.double), \(x) round(x, 3))))
cli::cli_h2("r levels")
print_levels(S1$LEV)
# grid between 0 and 0.5 (user, 2026-12-15) and the same choice made honestly: m picked on the other seasons, scored on s
cli::cli_h1("Offense pull m: grid, and m picked leave-one-season-out")
MG <- c(off_m0 = 0, off_m0.1 = 0.1, off_m0.15 = 0.15, off_m0.2 = 0.2, off_m0.25 = 0.25, off_m0.3 = 0.3, off_m0.35 = 0.35, off_m0.4 = 0.4, base = 0.5, off_m1 = 1)
GX <- S1$G
for (pf in c("x_", "b_")) {
  rs <- sapply(names(MG), \(nm) map_dbl(SEAS, \(s) { i <- GX$season == s; cor(GX[[paste0(pf, nm)]][i], GX$margin[i]) }))   # season x m
  pk <- map_int(seq_along(SEAS), \(k) which.max(colMeans(rs[-k, , drop = FALSE])))
  nest <- rs[cbind(seq_along(SEAS), pk)] - rs[, "base"]; se <- sd(nest) / sqrt(length(nest))
  cat(if (pf == "x_") "\nxEPA alone" else "\nBlend", "(r by season, weeks 1-17, averaged)\n")
  print(tibble(m = MG, r = round(colMeans(rs), 4), d_vs_0.5 = round(colMeans(rs - rs[, "base"]), 4), seasons_better = colSums(rs > rs[, "base"])))
  cat("picked m by held-out season:", MG[pk], "\n"); cat(sprintf("nested pick vs m 0.5: %+.4f (se %.4f)\n", mean(nest), se))
}
write_parquet(S1$SUM, file.path(PROJ_ROOT, "data", "processed", paste0("third_week_summary_dev", if (is.null(TYPES_BASE)) "" else paste0("_", TYPES_BASE_NAME), ".parquet")))
write_parquet(S1$DET, file.path(PROJ_ROOT, "data", "processed", paste0("third_week_detail_dev", if (is.null(TYPES_BASE)) "" else paste0("_", TYPES_BASE_NAME), ".parquet")))
cli::cli_alert_success("Wrote third_week_summary_dev.parquet, third_week_detail_dev.parquet")
