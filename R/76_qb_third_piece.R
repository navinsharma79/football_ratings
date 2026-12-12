# =============================================================================
# 76_qb_third_piece.R
# A per-QB third-down skill piece in QB xEPA per dropback (user, 2026-12-11;
# follow-up to R/75, which found third-down conversion over expected on
# dropbacks behaves like a QB stat, with a QB-specific part beyond early-down
# play that follows the QB rather than the team). Test only; nothing adopted.
#
# The R/33 third-down piece, with the QB in place of the team:
#   r_q   = mean(converted − p_lg) over q's 3rd-down dropbacks in the sample
#   SRe_q = q's 1st/2nd-down dropback success rate (EPA > 0), centered
#   θ̂_q  = c·SRe_q + B·(r_q − c·SRe_q),  B = σu² / (σu² + p̄(1 − p̄)/n_q)
#   piece = −(converted − (p_lg + θ̂_q))·Δ(cell)  on q's 3rd-down dropbacks
# c, σu² fit at the QB-season level on the other DEV seasons (QB-seasons with
# ≥ 30 3rd-down dropbacks). Conversion luck is removed, the QB's regressed
# skill is kept. Variants:
#   cur      R/74 measure (EPA, expected INTs, fumble luck, game script,
#            plain-FE opponent)
#   +team3   cur + R/33's team piece (team θ; the R/73 '+third')
#   +qb3     cur + the per-QB piece
#   +qb3_B0  cur + the per-QB piece with B = 0 (θ̂ = c·SRe_q only)
#   +amp1.5, +amp2  the opposite direction: third-down conversion over
#            expected counts λ = 1.5 / 2 times, cur + (λ − 1)·(converted −
#            p_lg)·Δ(cell) on 3rd-down dropbacks (third downs carry more
#            about the QB than other plays?)
# Same halves, filters, weights and statistics as R/72/R/73. DEV 2001–2015.
# Output: data/processed/qb_third_piece_dev.parquet
# =============================================================================

options(weekly_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "35_weekly_harness.R"))
qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)
dbm <- !is.na(qbid) & !is.na(P$epa) & !is.na(P$posteam)

# --- QB-level constants per season (from the other seasons) -------------------------------------------------
q3 <- dbm & td3 & !is.na(p_lg); qe <- dbm & early
QS3 <- tibble(se = seas[q3], q = qbid[q3], x = conv[q3] - p_lg[q3], pv = p_lg[q3] * (1 - p_lg[q3])) |>
  group_by(se, q) |> summarise(n = n(), r = mean(x), pv = mean(pv), .groups = "drop") |>
  inner_join(tibble(se = seas[qe], q = qbid[qe], sc = succ[qe]) |> group_by(se) |> mutate(sc = sc - mean(sc)) |>
               group_by(se, q) |> summarise(sre = mean(sc), .groups = "drop"), by = c("se", "q")) |> filter(n >= 30)
TDQ <- map(SS |> set_names(), function(s) { x <- QS3 |> filter(se != as.integer(s)); f <- lm(r ~ 0 + sre, x, weights = n)
  list(c = unname(coef(f)), s2u = max((sum(x$n * residuals(f)^2) - sum(x$pv)) / sum(x$n), 1e-6), pv = weighted.mean(x$pv, x$n)) })
cat(sprintf("QB-level: c %.3f [%.3f, %.3f]; sd of 3rd-down skill beyond early downs %.3f; B at 100 3rd-down dropbacks %.2f\n",
  median(map_dbl(TDQ, "c")), min(map_dbl(TDQ, "c")), max(map_dbl(TDQ, "c")), median(sqrt(map_dbl(TDQ, "s2u"))),
  median(map_dbl(TDQ, \(C) C$s2u / (C$s2u + C$pv / 100)))))

qb_third <- function(rows, s, B0 = FALSE) {           # per-QB piece on the sample's 3rd-down dropbacks
  C <- TDQ[[as.character(s)]]; r3 <- rows[q3[rows]]; re <- rows[qe[rows]]
  sre <- tibble(q = qbid[re], sc = succ[re]) |> mutate(sc = sc - mean(sc)) |> group_by(q) |> summarise(sre = mean(sc))
  t3 <- tibble(q = qbid[r3], x = conv[r3] - p_lg[r3]) |> group_by(q) |> summarise(n = n(), r = mean(x)) |>
    left_join(sre, by = "q") |> mutate(sre = coalesce(sre, 0), B = if (B0) 0 else C$s2u / (C$s2u + C$pv / n), th = C$c * sre + B * (r - C$c * sre))
  a <- numeric(nrow(P)); a[r3] <- -(conv[r3] - (p_lg[r3] + t3$th[match(qbid[r3], t3$q)])) * delta[r3]; a
}

qb_means <- function(S, s, part) {
  sc <- as.character(s); r <- S$rows
  vdm <- int_model_vd(bv$vd, bv$vo, r, sc, idelta, history = getOption("qb_int_history", TRUE))
  defp <- setNames(fe(S, P$epa)$def, S$teams)
  i <- r[dbm[r]]
  cur <- ifelse(f_int[i], vdm[i], bv$vo[i] + vdm[i] - bv$vd[i]) + GS_SHIFT[[sc]]$vo[i] - defp[P$defteam[i]]
  d <- tibble(qb = qbid[i], cur = unname(cur), `+team3` = cur + third_adj(r, sc)$off[i], `+qb3` = cur + qb_third(r, s)[i],
              `+qb3_B0` = cur + qb_third(r, s, TRUE)[i])
  amp <- ifelse(q3[i], (conv[i] - p_lg[i]) * delta[i], 0)
  d$`+amp1.5` <- d$cur + 0.5 * amp; d$`+amp2` <- d$cur + amp
  d |> group_by(qb) |> summarise(n = n(), across(everything(), mean), .groups = "drop") |> mutate(season = s, part = part)
}
Q <- map_dfr(SS, function(sc) { s <- as.integer(sc); S <- week_S(s, 99); o <- odd[S$rows]
  bind_rows(qb_means(S, s, "full"), qb_means(sub_S(S, o), s, "odd"), qb_means(sub_S(S, !o), s, "even")) })
stopifnot(max(Q$season) <= 2015)
MEAS <- c("cur", "+team3", "+qb3", "+qb3_B0", "+amp1.5", "+amp2")

wcor <- function(a, b, w) cov.wt(cbind(a, b), wt = w, cor = TRUE)$cor[1, 2]
H2 <- Q |> filter(part == "odd") |> inner_join(Q |> filter(part == "even"), by = c("qb", "season"), suffix = c("_o", "_e")) |>
  filter(n_o >= 75, n_e >= 75) |> mutate(w = 2 / (1 / n_o + 1 / n_e))
Y <- Q |> filter(part == "full") |> inner_join(Q |> filter(part == "full") |> mutate(season = season - 1), by = c("qb", "season"), suffix = c("_a", "_b")) |>
  filter(n_a >= 150, n_b >= 150) |> mutate(w = 2 / (1 / n_a + 1 / n_b))
stats <- function(H2, Y) map_dfr(MEAS, \(m) tibble(measure = m, split_half = wcor(H2[[paste0(m, "_o")]], H2[[paste0(m, "_e")]], H2$w),
  yoy = wcor(Y[[paste0(m, "_a")]], Y[[paste0(m, "_b")]], Y$w), yoy_to_cur = wcor(Y[[paste0(m, "_a")]], Y$cur_b, Y$w)))
st <- stats(H2, Y)
set.seed(76)
B <- replicate(1000, { i <- sample(nrow(H2), replace = TRUE); j <- sample(nrow(Y), replace = TRUE); x <- stats(H2[i, ], Y[j, ])
  c(x$split_half - x$split_half[1], x$yoy - x$yoy[1], x$yoy_to_cur - x$yoy_to_cur[1]) })
k <- length(MEAS)
ci <- function(rows) apply(B[rows, , drop = FALSE], 1, \(v) sprintf("%+.3f [%+.3f, %+.3f]", median(v), quantile(v, .025), quantile(v, .975)))
st <- st |> mutate(d_split = ci(1:k), d_yoy = ci(k + 1:k), d_yoy_to_cur = ci(2 * k + 1:k))
cli::cli_h2("QB measures: {nrow(H2)} QB-seasons split-half, {nrow(Y)} year-over-year pairs (Δ vs cur, bootstrap 95%)")
print(st |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 220)
write_parquet(Q, file.path(PROJ_ROOT, "data", "processed", "qb_third_piece_dev.parquet"))
