# =============================================================================
# 45_side_shrink.R
# #9 offense vs defense (user, 2026-12-09).
# Part 1, option (b): per-side shrinkage. Each team's offense column is
#   multiplied by n/(n + K_off), its defense columns by n/(n + K_def): n = the
#   team's plays on that side in the sample, K = noise variance per play /
#   true variance between teams, from odd-vs-even repeatability in the other
#   seasons (not fitted to margin). Defense repeats less, so it shrinks more,
#   and both shrink less as the sample grows. Implemented in R/xepa.R as
#   options(xepa_side_shrink = "fit" | "tot"):
#     fit  OFF and DEF weights still fitted on the shrunk columns
#     tot  one shared weight on OFF + DEF: the ratio comes from repeatability
#   The weekly harness (35-37) is the main test; run with the option set.
# Part 2, toward option (c), user's question: do the offense/defense and
#   pass/run weights trend across seasons, or only bounce around (noise)?
#   Each season fitted on its own (odd games predict even and vice versa),
#   bootstrap SEs over games; tests: heterogeneity (season spread vs noise),
#   weighted linear trend + permutation of years, lag-1 autocorrelation.
# Output: data/processed/side_shrink_dev.parquet, weight_trends_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
stopifnot(isFALSE(XEPA_SS))

# --- part 1: full-season views ----------------------------------------------------------------------------
cat("K (plays) by fold: offense", paste(round(range(map_dbl(SIDE_K, "off"))), collapse = "-"), "; defense", paste(round(range(map_dbl(SIDE_K, "def"))), collapse = "-"), "\n")
print(SIDE_REL |> group_by(side) |> summarise(split_half_r = mean(tau2 / (sig2 / n_half + tau2)), n_half = round(mean(n_half)),
  K = round(mean(sig2) / mean(tau2))))
rel_at <- \(n, side) n / (n + median(map_dbl(SIDE_K, side)))
cat(sprintf("Implied defense/offense trust: 4 games %.2f, 8 games %.2f, 16 games %.2f (plays/game ~65)\n",
            rel_at(260, "def") / rel_at(260, "off"), rel_at(520, "def") / rel_at(520, "off"), rel_at(1040, "def") / rel_at(1040, "off")))
TS <- map(SS |> set_names(), \(s) map2(XEPA_T[[s]], subsets(s), \(m, S) side_shrink(m, S, s)))
F_fit <- nested(list(x = TS), \(v) XCOLS); F_tot <- nested(list(x = TS), \(v) c("TOT", "sack", "incd"))
R_fit <- as_AB(F_fit, list(x = TS)); R_tot <- as_AB(F_tot, list(x = TS))
med <- \(F) round(map_dbl(names(F[[1]]$b), \(cn) median(map_dbl(F, \(f) f$b[cn]))) |> setNames(names(F[[1]]$b)), 2)
cat("Weights fit:", paste(names(med(F_fit)), med(F_fit), sep = "=", collapse = " "), "| tot:", paste(names(med(F_tot)), med(F_tot), sep = "=", collapse = " "), "\n")
res <- bind_rows(cmp(R_fit, XEPA_R, "shrink, fitted weights", "current"), cmp(R_tot, XEPA_R, "shrink, shared weight", "current"))
cli::cli_h1("Per-side shrinkage, DEV game level, future margin")
print(res |> select(xepa, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "side_shrink_dev.parquet"))

# --- part 2: per-season weights and trends ------------------------------------------------------------------
pass <- is_scrim & pt == "pass"; run <- is_scrim & pt == "run"; oth <- !(pass | run)
cols_pr <- function(S, s) { x <- xepa_values(S$rows, s); Q <- prep_S(S, bv$w); of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(offP = of(x$vo * pass), offRu = of(x$vo * run), offO = of(x$vo * oth), defP = df(x$vd * pass), defRu = df(x$vd * run), defO = df(x$vd * oth),
             sack = df(x$vd * f_sack), incd = df(P$epa * depth * f_inc))
  m <- cbind(m, OFF = m[, "offP"] + m[, "offRu"] + m[, "offO"], DEF = m[, "defP"] + m[, "defRu"] + m[, "defO"]); rownames(m) <- S$teams; m }
TPR <- map(SS |> set_names(), \(s) map(subsets(s)[c("full", "odd", "even")], \(S) cols_pr(S, s)))
MODELS <- list(side = c("OFF", "DEF", "sack", "incd"), passrun = c("offP", "offRu", "offO", "defP", "defRu", "defO", "sack", "incd"))
DERIVED <- list(side = list(def_over_off = \(b) b["DEF"] / b["OFF"]),
                passrun = list(passD_over_passO = \(b) b["defP"] / b["offP"], runD_over_runO = \(b) b["defRu"] / b["offRu"], runD_over_passD = \(b) b["defRu"] / b["defP"]))
set.seed(7)
per_season <- imap_dfr(MODELS, function(cols, mn) map_dfr(SS, function(s) {
  d <- rows_split(TPR, s); X <- d$X[, cols, drop = FALSE]; fitb <- \(i) coef(lm.fit(cbind(X[i, , drop = FALSE], home = d$home[i]), d$y[i]))[cols]
  b <- fitb(seq_along(d$y)); bs <- replicate(300, fitb(sample(length(d$y), replace = TRUE)))
  q <- c(b, map_dbl(DERIVED[[mn]], \(f) f(b))); qb <- rbind(bs, do.call(rbind, map(DERIVED[[mn]], \(f) apply(bs, 2, f))))
  rownames(qb) <- names(q)
  tibble(model = mn, season = as.integer(s), term = names(q), est = q, se = apply(qb, 1, mad)) }))     # bootstrap SE via MAD: ratios of noisy coefficients have heavy tails
trend_test <- function(d) {
  w <- 1 / d$se^2; yr <- d$season - 2008; fitw <- lm(est ~ yr, d, weights = w); slope <- coef(fitw)[2]
  perm <- replicate(2000, coef(lm(est ~ sample(yr), d, weights = w))[2]); m <- weighted.mean(d$est, w)
  Q <- sum(w * (d$est - m)^2)
  tibble(mean = m, slope_per_decade = 10 * slope, p_trend = mean(abs(perm) >= abs(slope)), Q_df = sprintf("%.1f / %d", Q, nrow(d) - 1),
         p_hetero = pchisq(Q, nrow(d) - 1, lower.tail = FALSE), lag1_r = cor(d$est[-1], d$est[-nrow(d)]),
         mean_0108 = weighted.mean(d$est[d$season <= 2008], w[d$season <= 2008]), mean_0915 = weighted.mean(d$est[d$season > 2008], w[d$season > 2008]))
}
trends <- per_season |> group_by(model, term) |> group_modify(\(d, k) trend_test(arrange(d, season))) |> ungroup()
cli::cli_h1("Per-season weights: trend or noise?")
print(trends |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
cat("\nPer-season estimates (ratios):\n")
print(per_season |> filter(term %in% c("def_over_off", "runD_over_runO", "passD_over_passO", "runD_over_passD")) |> select(season, term, est) |>
  pivot_wider(names_from = term, values_from = est) |> mutate(across(-season, \(x) round(x, 2))), n = Inf)
write_parquet(per_season, file.path(PROJ_ROOT, "data", "processed", "weight_trends_dev.parquet"))
cli::cli_alert_success("Wrote side_shrink_dev.parquet, weight_trends_dev.parquet")
