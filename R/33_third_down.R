# =============================================================================
# 33_third_down.R
# xEPA v3, option (c) for third downs (user, 2026-12-07): regress third-down
# conversion rate toward what early-down success predicts, and turn the change
# in conversion rate into EPA through a lookup table, instead of fitting
# third-down weights.
#
# Per season s, constants from the other DEV seasons:
#   p_lg(play)  league conversion probability: glm(conv ~ ns(log ytg, 3) + zone)
#   Δ(cell)     EPA of converting − EPA of failing, by yards-to-go bucket ×
#               field zone (cells with < 30 conversions or failures fall back
#               to the yards-to-go bucket)
#   c, σu²      team third-down skill θ (conversion rate over expected) vs
#               early-down success rate (SRe, epa > 0 on 1st–2nd down):
#               θ = c·SRe + u; σu² = residual variance − binomial noise
# For the plays being rated (each side separately, offense by posteam,
# defense by defteam):
#   r = mean(conv − p_lg) over the team's 3rd downs (n of them)
#   θ̂ = c·SRe + B·(r − c·SRe),  B = σu² / (σu² + p̄(1 − p̄)/n)
#   v ← v − (conv − (p_lg + θ̂))·Δ(cell)   on every 3rd-down scrimmage play
# so conversion luck is removed and the regressed skill is kept, as with
# fumbles and INTs. The fitted 3rd-down split columns are dropped.
# Compared (INT model, no caps, λ nested): v3 with the split, v3 without it
# (option a), v3 with this adjustment (option c).
# options(third_down_lib = TRUE) before sourcing: constants, third_adj() and
# comparison helpers only (used by R/xepa.R).
# Output: data/processed/third_down_lookup_dev.parquet, third_down_dev.parquet
# =============================================================================

options(qb_game_lib = TRUE, xepa_v3_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "32_xepa_v3.R"))

td3 <- is_scrim & dn == 3 & !is.na(P$ydstogo)
conv <- z(P$first_down) | z(P$touchdown)
ytg <- pmax(P$ydstogo, 1)
early <- is_scrim & dn <= 2
succ <- P$epa > 0
ybin <- cut(ytg, c(0, 1, 2, 3, 6, 10, Inf), labels = c("1", "2", "3", "4-6", "7-10", "11+"))
zone <- cut(P$yardline_100, c(0, 20, 40, 60, 80, 100), labels = c("red zone", "opp 21-40", "midfield", "own 21-40", "own 1-20"))

# --- per-season constants ------------------------------------------------------------------------
p_lg <- rep(NA_real_, nrow(P)); delta <- rep(NA_real_, nrow(P))
TDC <- map(SS |> set_names(), function(s) {
  k <- which(seas != as.integer(s) & td3); i <- which(seas == as.integer(s) & td3)
  d <- tibble(conv = conv[k], ly = log(ytg[k]), zone = zone[k], ybin = ybin[k], e = P$epa[k], se = seas[k],
              o = P$posteam[k], dt = P$defteam[k])
  m <- glm(conv ~ ns(ly, 3) + zone, binomial, d)
  d$p <- fitted(m)
  p_lg[i] <<- predict(m, tibble(ly = log(ytg[i]), zone = zone[i]), type = "response")
  cell <- d |> group_by(ybin, zone) |> summarise(nc = sum(conv), nf = sum(!conv), dl = mean(e[conv]) - mean(e[!conv]), .groups = "drop")
  marg <- d |> group_by(ybin) |> summarise(dm = mean(e[conv]) - mean(e[!conv]))
  cell <- cell |> left_join(marg, by = "ybin") |> mutate(dl = if_else(nc < 30 | nf < 30, dm, dl))
  delta[i] <<- cell$dl[match(paste(ybin[i], zone[i]), paste(cell$ybin, cell$zone))]
  # team skill vs early-down success, per side
  ke <- which(seas != as.integer(s) & early)
  side <- function(team_k, team_e) {
    t3 <- d |> mutate(tm = team_k) |> group_by(se, tm) |> summarise(n = n(), r = mean(conv - p), pv = mean(p * (1 - p)), .groups = "drop")
    te <- tibble(se = seas[ke], tm = team_e, sc = succ[ke]) |> group_by(se) |> mutate(sc = sc - mean(sc)) |>
      group_by(se, tm) |> summarise(sre = mean(sc), .groups = "drop")
    x <- t3 |> inner_join(te, by = c("se", "tm"))
    f <- lm(r ~ 0 + sre, x, weights = n)
    s2u <- max(weighted.mean(residuals(f)^2, x$n) - mean(x$pv / x$n), 1e-6)
    list(c = unname(coef(f)), s2u = s2u, n_med = median(x$n), pv = mean(x$pv))
  }
  list(off = side(d$o, P$posteam[ke]), def = side(d$dt, P$defteam[ke]))
})
stopifnot(!anyNA(delta[td3]), !anyNA(p_lg[td3]))
for (sd_ in c("off", "def")) {
  cc <- map_dbl(TDC, \(x) x[[sd_]]$c); su <- map_dbl(TDC, \(x) sqrt(x[[sd_]]$s2u)); nm <- median(map_dbl(TDC, \(x) x[[sd_]]$n_med))
  B <- median(map_dbl(TDC, \(x) x[[sd_]]$s2u / (x[[sd_]]$s2u + x[[sd_]]$pv / x[[sd_]]$n_med)))
  cat(sprintf("%s: c (3rd-down skill per unit early-down SR) %.2f [%.2f, %.2f]; sd of 3rd-down skill beyond early downs %.3f; weight on own 3rd-down record at a full season (n≈%d): %.2f\n",
              sd_, median(cc), min(cc), max(cc), median(su), round(nm), B))
}

# lookup table for display, all DEV pooled
lk <- tibble(ybin = ybin[td3], zone = zone[td3], conv = conv[td3], e = P$epa[td3]) |> group_by(ybin, zone) |>
  summarise(n = n(), conv_rate = mean(conv), epa_conv = mean(e[conv]), epa_fail = mean(e[!conv]), .groups = "drop") |>
  mutate(delta = epa_conv - epa_fail)
cli::cli_h2("Third-down lookup: EPA of converting vs failing (DEV pooled)")
print(lk |> mutate(across(where(is.double), \(x) round(x, 2))), n = Inf)

# --- adjustment for a subset of plays -----------------------------------------------------------------
third_adj <- function(rows, s) {
  C <- TDC[[s]]; r3 <- rows[td3[rows]]; re <- rows[early[rows]]
  side <- function(tm3, tme, CC) {
    sre <- tibble(tm = tme, sc = succ[re]) |> mutate(sc = sc - mean(sc)) |> group_by(tm) |> summarise(sre = mean(sc))
    t3 <- tibble(tm = tm3, x = conv[r3] - p_lg[r3]) |> group_by(tm) |> summarise(n = n(), r = mean(x)) |>
      left_join(sre, by = "tm") |> mutate(sre = coalesce(sre, 0), B = CC$s2u / (CC$s2u + CC$pv / n),
                                          th = CC$c * sre + B * (r - CC$c * sre))
    th <- t3$th[match(tm3, t3$tm)]
    -(conv[r3] - (p_lg[r3] + th)) * delta[r3]
  }
  ao <- numeric(nrow(P)); ad <- numeric(nrow(P))
  ao[r3] <- side(P$posteam[r3], P$posteam[re], C$off)
  ad[r3] <- side(P$defteam[r3], P$defteam[re], C$def)
  list(off = ao, def = ad)
}
team_cols_td <- function(S, bv, s, idelta, third, keepL) {
  Q <- prep_S(S, bv$w); vo <- bv$vo; vd <- int_model_vd(bv$vd, vo, S$rows, s, idelta)
  if (third) { a <- third_adj(S$rows, s); vo <- vo + a$off; vd <- vd + a$def }
  of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), offR = of(vo * in_R), defR = df(vd * in_R),
             sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc), wp = of(vo * wpb) + df(vd * wpb))
  if (keepL) m <- cbind(m, offL = of(vo * in_L), defL = df(vd * in_L))
  rownames(m) <- S$teams
  m
}
FITCOLS <- c("OFF", "DEF", "offL", "defL", "offR", "defR", "sack", "incd", "wp")
bv <- base_vals(FULLCFG); idelta <- int_delta(bv$vo)
build_td <- function(third, keepL) add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) team_cols_td(S, bv, s, idelta, third, keepL))))
if (!isTRUE(getOption("third_down_lib"))) {
T3 <- list(split = build_td(FALSE, TRUE), nosplit = build_td(FALSE, FALSE), c = build_td(TRUE, FALSE))
COLS <- list(split = FITCOLS, nosplit = setdiff(FITCOLS, c("offL", "defL")), c = setdiff(FITCOLS, c("offL", "defL")))
fitd <- map(names(T3) |> set_names(), \(n) { f <- nested(list(x = T3[[n]]), \(v) COLS[[n]]); list(fits = f, r = as_AB(f, list(x = T3[[n]]))) })
fixed_c <- map(c(A = "A", B = "B"), \(vw) { R <- nested(list(x = T3$c), \(v) "TOT"); as_AB(R, list(x = T3$c))[[vw]] })

}
rb <- map(BASES, \(b) map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, b, v))))
wepa_raw <- function(v) map(H[[v]], \(S) { i <- S$rows
  o <- tapply(BASES$nfelo$v_off[i], factor(P$posteam[i], S$teams), sum); d <- tapply(BASES$nfelo$v_def[i], factor(P$defteam[i], S$teams), sum)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct); setNames(as.vector((o - d) / ng), S$teams) })
cmp <- function(x, ref, a, b) compare(H, x$A, x$B, ref$A, ref$B) |> mutate(xepa = a, vs = b, .before = 1)
qf <- map(c(A = "A", B = "B"), \(v) qb_game_feats2(v, 400, TRUE, TRUE, TRUE))
with_qb <- function(r) map(c(A = "A", B = "B"), \(v) loso_games(game_rows(r[[v]], v, gfeat = qf[[v]], gcols = c("qbv", "qbc")), c("qbv", "qbc")) |> map(game_pred))
if (!isTRUE(getOption("third_down_lib"))) {
res <- bind_rows(
  cmp(fitd$c$r, fitd$split$r, "c: 3rd-down regression", "3rd-down split (v3)"),
  cmp(fitd$c$r, fitd$nosplit$r, "c: 3rd-down regression", "no 3rd-down handling (a)"),
  cmp(fitd$nosplit$r, fitd$split$r, "a: no 3rd-down handling", "3rd-down split (v3)"),
  cmp(fitd$c$r, rb$plain, "c: 3rd-down regression", "plain"),
  cmp(fitd$c$r, list(A = wepa_raw("A"), B = wepa_raw("B")), "c: 3rd-down regression", "wepa_raw"),
  cmp(fitd$c$r, rb$nfelo, "c: 3rd-down regression", "wepa_adj"),
  cmp(fixed_c, rb$plain, "c, fixed pieces only (one scale)", "plain"),
  cmp(with_qb(fitd$c$r), with_qb(rb$nfelo), "c + QB", "wepa_adj + QB"),
  cmp(with_qb(fitd$c$r), with_qb(rb$plain), "c + QB", "plain + QB"))
cli::cli_h1("Third downs, option (c), DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(lk, file.path(PROJ_ROOT, "data", "processed", "third_down_lookup_dev.parquet"))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "third_down_dev.parquet"))
cli::cli_alert_success("Wrote third_down_lookup_dev.parquet, third_down_dev.parquet")
}
