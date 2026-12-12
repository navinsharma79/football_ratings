# =============================================================================
# 72_qb_xepa_reliability.R
# QB-level reliability: raw EPA vs xEPA play values per dropback (user,
# 2026-12-11; groundwork for a QB model whose inputs, and possibly target, are
# xEPA per dropback). Diagnostic only; nothing adopted.
#
# Measures, per QB dropback (QB = passer, or rusher on a scramble/sack row):
#   raw      dropback EPA
#   raw_adj  raw − the opponent's defensive coefficient (two-way FE on plain
#            EPA, all plays; what R/36 uses)
#   ri_adj   raw_adj with only the expected-INT replacement (an actual INT
#            valued at the standard return first, then the same shift as xi_adj)
#   x        xEPA offense play value (R/xepa.R xepa_values: fumble recovery,
#            INT standard return, third-down conversion luck, inside-10 scale,
#            game script, blocked kicks)
#   x_adj    x − the opponent's coefficient from the two-way FE on xEPA
#            defense values
#   xi_adj   x_adj with the expected-INT model applied to the QB (his actual
#            INT outcome replaced by p̂·Δ, p̂ from his and the defense's shrunk
#            INT tendencies; the shift xEPA already applies on defense)
# xEPA values, FE coefficients and INT tendencies for a half are computed on
# that half's plays only (odd vs even weeks, as the xEPA split-half fits), so
# no half sees the other's outcomes. Constants come from the other DEV seasons.
#
# Tests (weighted by dropbacks: harmonic mean of the two n's):
#   1. split-half: r(odd-week mean, even-week mean), QB-seasons with ≥ 75
#      dropbacks in each half; matrix of input (one half) × target (other half)
#   2. year over year: season s (full) → s+1, QBs with ≥ 150 dropbacks in both
# DEV 2001–2015 only.
# Output: data/processed/qb_xepa_reliability_dev.parquet (QB-season-half means)
# =============================================================================

options(weekly_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "35_weekly_harness.R"))
MEAS <- c("raw", "raw_adj", "ri_adj", "x", "x_adj", "xi_adj")
qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)

qb_means <- function(S, s, part) {                    # per-QB mean of each measure over S's dropbacks
  sc <- as.character(s); r <- S$rows
  xv <- xepa_values(r, sc)
  shift <- int_model_vd(bv$vd, bv$vo, r, sc, idelta, history = TRUE) - bv$vd   # expected-INT shift on pass attempts
  defp <- setNames(fe(S, P$epa)$def, S$teams); defx <- setNames(fe(S, xv$vd)$def, S$teams)
  d <- tibble(i = r, qb = qbid[r], dt = P$defteam[r]) |> filter(!is.na(qb), !is.na(P$epa[i])) |>
    mutate(raw = P$epa[i], raw_adj = raw - defp[dt],
           ri_adj = ifelse(f_int[i], raw_adj - P$epa[i] + bv$vd[i], raw_adj) + shift[i],   # raw, INTs only: standard-return INT → expected INT
           x = xv$vo[i], x_adj = x - defx[dt], xi_adj = x_adj + shift[i])
  d |> group_by(qb) |> summarise(n = n(), across(all_of(MEAS), mean), .groups = "drop") |> mutate(season = s, part = part)
}
Q <- map_dfr(SS, function(sc) { s <- as.integer(sc)
  S <- week_S(s, 99); o <- odd[S$rows]
  out <- bind_rows(qb_means(S, s, "full"), qb_means(sub_S(S, o), s, "odd"), qb_means(sub_S(S, !o), s, "even"))
  cli::cli_alert_info("{s}: {sum(out$part == 'full')} QBs"); out
})
stopifnot(max(Q$season) <= 2015)

wcor <- function(a, b, w) cov.wt(cbind(a, b), wt = w, cor = TRUE)$cor[1, 2]
cross <- function(A, B, w) outer(MEAS, MEAS, Vectorize(\(i, j) wcor(A[[i]], B[[j]], w))) |> `dimnames<-`(list(input = MEAS, target = MEAS))

# 1. split-half
H2 <- Q |> filter(part == "odd") |> inner_join(Q |> filter(part == "even"), by = c("qb", "season"), suffix = c("_o", "_e")) |>
  filter(n_o >= 75, n_e >= 75) |> mutate(w = 2 / (1 / n_o + 1 / n_e))
Ao <- H2 |> select(ends_with("_o")) |> rename_with(\(v) sub("_o$", "", v)); Ae <- H2 |> select(ends_with("_e")) |> rename_with(\(v) sub("_e$", "", v))
sh <- (cross(Ao, Ae, H2$w) + t(cross(Ae, Ao, H2$w))) / 2          # both directions, averaged
cli::cli_h2("Split-half (odd vs even weeks): {nrow(H2)} QB-seasons, ≥ 75 dropbacks per half")
cat("Rows: measure in one half (input). Columns: measure in the other half (target). Diagonal = split-half reliability.\n")
print(round(sh, 3))
cat("\nSD of QB-half means (weighted): ", paste(MEAS, round(sapply(MEAS, \(m) sqrt(cov.wt(cbind(Ao[[m]]), wt = H2$w)$cov[1])), 4), collapse = "  "), "\n")

# 2. year over year
Y <- Q |> filter(part == "full") |> inner_join(Q |> filter(part == "full") |> mutate(season = season - 1), by = c("qb", "season"), suffix = c("_a", "_b")) |>
  filter(n_a >= 150, n_b >= 150) |> mutate(w = 2 / (1 / n_a + 1 / n_b))
Ya <- Y |> select(ends_with("_a")) |> rename_with(\(v) sub("_a$", "", v)); Yb <- Y |> select(ends_with("_b")) |> rename_with(\(v) sub("_b$", "", v))
cli::cli_h2("Year over year (season s → s+1): {nrow(Y)} QB pairs, ≥ 150 dropbacks in both")
print(round(cross(Ya, Yb, Y$w), 3))

# bootstrap the key differences (QB-seasons resampled), split-half
set.seed(11)
bd <- replicate(1000, { i <- sample(nrow(H2), replace = TRUE); s <- cross(Ao[i, ], Ae[i, ], H2$w[i])
  c(rel_x_vs_raw = s["x_adj", "x_adj"] - s["raw_adj", "raw_adj"], rel_xi_vs_raw = s["xi_adj", "xi_adj"] - s["raw_adj", "raw_adj"],
    rel_ri_vs_raw = s["ri_adj", "ri_adj"] - s["raw_adj", "raw_adj"], rel_xi_vs_ri = s["xi_adj", "xi_adj"] - s["ri_adj", "ri_adj"],
    pred_raw_by_x = s["x_adj", "raw_adj"] - s["raw_adj", "raw_adj"], pred_raw_by_xi = s["xi_adj", "raw_adj"] - s["raw_adj", "raw_adj"],
    pred_raw_by_ri = s["ri_adj", "raw_adj"] - s["raw_adj", "raw_adj"]) })
by <- replicate(1000, { i <- sample(nrow(Y), replace = TRUE); s <- cross(Ya[i, ], Yb[i, ], Y$w[i])
  c(yoy_rel_xi_vs_raw = s["xi_adj", "xi_adj"] - s["raw_adj", "raw_adj"], yoy_rel_ri_vs_raw = s["ri_adj", "ri_adj"] - s["raw_adj", "raw_adj"],
    yoy_rel_x_vs_raw = s["x_adj", "x_adj"] - s["raw_adj", "raw_adj"], yoy_pred_raw_by_ri = s["ri_adj", "raw_adj"] - s["raw_adj", "raw_adj"],
    yoy_pred_raw_by_xi = s["xi_adj", "raw_adj"] - s["raw_adj", "raw_adj"]) })
bd <- rbind(bd, by)
cli::cli_h2("Bootstrap 95% intervals (split-half, one direction)")
print(round(t(apply(bd, 1, quantile, c(0.025, 0.5, 0.975))), 3))
write_parquet(Q, file.path(PROJ_ROOT, "data", "processed", "qb_xepa_reliability_dev.parquet"))
