# =============================================================================
# 39_red_zone.R
# Red zone, option (c) style (user #12, 2026-12-07): regress a team's red-zone
# touchdown rate toward what its play outside the red zone predicts, and turn
# the luck into EPA through a lookup, instead of the fitted red-zone columns
# (offR/defR) in xEPA v3. Example from the user: a team scoring TDs on 80%+ of
# trips won't keep that pace, but will likely stay above average.
#
# Unit: a red-zone trip = a drive with a scrimmage snap at the opponent's 20
# or closer; entry = its first such snap (end-of-half drives dropped).
# Per season s, constants from the other DEV seasons:
#   p_lg     P(TD | entry yardline, entry down): glm(td ~ ns(yl, 3) + down)
#   Δ(bkt)   mean trip EPA (entry snap onward) on TD trips − on non-TD trips,
#            by entry yardline bucket (1–5, 6–10, 11–15, 16–20)
#   c, σu²   trip TD rate over expected vs success rate outside the red zone
#            (centered within season), per side; σu² = residual − binomial
# For the plays being rated, per side:
#   θ̂ = c·SRo + B·(r − c·SRo),  B = σu² / (σu² + p̄(1 − p̄)/n)
#   v ← v − (td − (p_lg + θ̂))·Δ   on the entry snap (equivalent to anywhere in
#   the trip: all its plays share offense, defense and home in the FE)
# All variants carry third-down (c). Compared (INT model, no caps, λ nested):
#   rz_fit  current xEPA (fitted offR/defR)       rz_none  no red-zone handling
#   rz_reg  regression, offR/defR dropped         rz_both  regression + offR/defR
# options(rz_lib = TRUE) before sourcing: definitions only (for 40_breakaway.R).
# Output: data/processed/red_zone_lookup_dev.parquet, red_zone_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "33_third_down.R"))

raw <- map_dfr(H_SEASONS, \(s) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)),
                                            col_select = c("game_id", "play_id", "fixed_drive_result")))
dres <- raw$fixed_drive_result[match(paste(P$game_id, P$play_id), paste(raw$game_id, raw$play_id))]
has_pos <- !is.na(P$posteam) & !is.na(P$defteam)
dkey <- paste(P$game_id, P$fixed_drive)
ok_entry <- in_R & has_pos & !is.na(P$fixed_drive) & !is.na(dres) & dres != "End of half"
o <- order(P$game_id, P$play_id); oo <- o[ok_entry[o]]
rz_entry <- logical(nrow(P)); rz_entry[oo[!duplicated(dkey[oo])]] <- TRUE
entry_pid <- setNames(P$play_id[rz_entry], dkey[rz_entry])
after <- !is.na(entry_pid[dkey]) & P$play_id >= entry_pid[dkey]
trip_epa <- tapply(coalesce(P$epa, 0)[after], dkey[after], sum)
tdt <- coalesce(dres == "Touchdown", FALSE)
yl <- P$yardline_100
ybk <- cut(yl, c(0, 5, 10, 15, 20), labels = c("1-5", "6-10", "11-15", "16-20"))
dn3 <- factor(pmin(dn, 3))
non_rz <- is_scrim & !in_R & has_pos
cli::cli_alert_info("Red-zone trips in DEV: {sum(rz_entry)}; TD rate {round(mean(tdt[rz_entry]), 3)}")

# --- per-season constants ------------------------------------------------------------------------
p_rz <- rep(NA_real_, nrow(P)); d_rz <- rep(NA_real_, nrow(P))
RZC <- map(SS |> set_names(), function(s) {
  k <- which(seas != as.integer(s) & rz_entry); i <- which(seas == as.integer(s) & rz_entry)
  d <- tibble(td = tdt[k], yl = yl[k], dn = dn3[k], bk = ybk[k], te = as.vector(trip_epa[dkey[k]]), se = seas[k],
              o = P$posteam[k], dt = P$defteam[k])
  m <- glm(td ~ ns(yl, 3) + dn, binomial, d); d$p <- fitted(m)
  p_rz[i] <<- predict(m, tibble(yl = yl[i], dn = dn3[i]), type = "response")
  lk <- d |> group_by(bk) |> summarise(dl = mean(te[td]) - mean(te[!td]))
  d_rz[i] <<- lk$dl[match(ybk[i], lk$bk)]
  kn <- which(seas != as.integer(s) & non_rz)
  side <- function(team_k, team_n) {
    tr <- d |> mutate(tm = team_k) |> group_by(se, tm) |> summarise(n = n(), r = mean(td - p), pv = mean(p * (1 - p)), .groups = "drop")
    tn <- tibble(se = seas[kn], tm = team_n, sc = succ[kn]) |> group_by(se) |> mutate(sc = sc - mean(sc)) |>
      group_by(se, tm) |> summarise(sro = mean(sc), .groups = "drop")
    x <- tr |> inner_join(tn, by = c("se", "tm")); f <- lm(r ~ 0 + sro, x, weights = n)
    list(c = unname(coef(f)), s2u = max(weighted.mean(residuals(f)^2, x$n) - mean(x$pv / x$n), 1e-6), n_med = median(x$n), pv = mean(x$pv))
  }
  list(off = side(d$o, P$posteam[kn]), def = side(d$dt, P$defteam[kn]))
})
stopifnot(!anyNA(p_rz[rz_entry]), !anyNA(d_rz[rz_entry]))
for (sd_ in c("off", "def")) {
  cc <- map_dbl(RZC, \(x) x[[sd_]]$c); su <- map_dbl(RZC, \(x) sqrt(x[[sd_]]$s2u)); nm <- median(map_dbl(RZC, \(x) x[[sd_]]$n_med))
  B <- median(map_dbl(RZC, \(x) x[[sd_]]$s2u / (x[[sd_]]$s2u + x[[sd_]]$pv / x[[sd_]]$n_med)))
  cat(sprintf("%s: c (TD rate over expected per unit non-RZ success rate) %.2f [%.2f, %.2f]; sd of RZ skill beyond the rest of the field %.3f; weight on own RZ record at a full season (n≈%d trips): %.2f\n",
              sd_, median(cc), min(cc), max(cc), median(su), round(nm), B))
}
rz_lk <- tibble(bk = ybk[rz_entry], td = tdt[rz_entry], te = as.vector(trip_epa[dkey[rz_entry]]), fg = coalesce(dres[rz_entry] == "Field goal", FALSE)) |>
  group_by(bk) |> summarise(trips = n(), td_rate = mean(td), fg_rate = mean(fg), epa_td_trip = mean(te[td]), epa_other_trip = mean(te[!td]), .groups = "drop") |>
  mutate(delta = epa_td_trip - epa_other_trip)
cli::cli_h2("Red-zone lookup: trip EPA (entry snap onward), TD vs not (DEV pooled)")
print(rz_lk |> mutate(across(where(is.double), \(x) round(x, 2))))

rz_adj <- function(rows, s) {
  C <- RZC[[s]]; re <- rows[rz_entry[rows]]; rn <- rows[non_rz[rows]]
  side <- function(tmr, tmn, CC) {
    sro <- tibble(tm = tmn, sc = succ[rn]) |> mutate(sc = sc - mean(sc)) |> group_by(tm) |> summarise(sro = mean(sc))
    t <- tibble(tm = tmr, x = tdt[re] - p_rz[re]) |> group_by(tm) |> summarise(n = n(), r = mean(x)) |>
      left_join(sro, by = "tm") |> mutate(sro = coalesce(sro, 0), B = CC$s2u / (CC$s2u + CC$pv / n), th = CC$c * sro + B * (r - CC$c * sro))
    -(tdt[re] - (p_rz[re] + t$th[match(tmr, t$tm)])) * d_rz[re]
  }
  ao <- numeric(nrow(P)); ad <- numeric(nrow(P))
  ao[re] <- side(P$posteam[re], P$posteam[rn], C$off); ad[re] <- side(P$defteam[re], P$defteam[rn], C$def)
  list(off = ao, def = ad)
}
# team columns with optional red-zone regression and an extra per-season value shift dv(s) (same for vo and vd)
team_cols_x <- function(S, s, rz, keepR, dv = NULL) {
  Q <- prep_S(S, bv$w); vo <- bv$vo; vd <- int_model_vd(bv$vd, vo, S$rows, s, idelta)
  a <- third_adj(S$rows, s); vo <- vo + a$off; vd <- vd + a$def
  if (rz) { a <- rz_adj(S$rows, s); vo <- vo + a$off; vd <- vd + a$def }
  if (!is.null(dv)) { d <- dv(s); vo <- vo + d; vd <- vd + d }
  of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc), wp = of(vo * wpb) + df(vd * wpb))
  if (keepR) m <- cbind(m, offR = of(vo * in_R), defR = df(vd * in_R))
  rownames(m) <- S$teams
  m
}
build_x <- function(rz, keepR, dv = NULL) add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) team_cols_x(S, s, rz, keepR, dv))))
cols_x <- function(keepR) c("OFF", "DEF", "sack", "incd", "wp", if (keepR) c("offR", "defR"))
fit_x <- function(Tx, keepR) { f <- nested(list(x = Tx), \(v) cols_x(keepR)); list(fits = f, r = as_AB(f, list(x = Tx))) }

if (!isTRUE(getOption("rz_lib"))) {
VAR <- list(rz_fit = c(FALSE, TRUE), rz_none = c(FALSE, FALSE), rz_reg = c(TRUE, FALSE), rz_both = c(TRUE, TRUE))
TX <- map(VAR, \(x) build_x(x[1], x[2]))
FX <- imap(VAR, \(x, n) fit_x(TX[[n]], x[2]))
res <- bind_rows(
  cmp(FX$rz_reg$r, FX$rz_fit$r, "rz_reg: regression", "rz_fit: fitted columns (current)"),
  cmp(FX$rz_reg$r, FX$rz_none$r, "rz_reg: regression", "rz_none"),
  cmp(FX$rz_none$r, FX$rz_fit$r, "rz_none", "rz_fit: fitted columns (current)"),
  cmp(FX$rz_both$r, FX$rz_fit$r, "rz_both: regression + fitted", "rz_fit: fitted columns (current)"),
  cmp(FX$rz_reg$r, rb$plain, "rz_reg: regression", "plain"),
  cmp(FX$rz_reg$r, rb$nfelo, "rz_reg: regression", "wepa_adj"),
  cmp(FX$rz_fit$r, rb$nfelo, "rz_fit: fitted columns (current)", "wepa_adj"),
  cmp(with_qb(FX$rz_reg$r), with_qb(FX$rz_fit$r), "rz_reg + QB", "rz_fit + QB"))
cli::cli_h1("Red zone, DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
ps <- \(x) score(H, x, "A")$r
per <- tibble(season = SS, reg_vs_fit = ps(FX$rz_reg$r$A) - ps(FX$rz_fit$r$A), reg_vs_none = ps(FX$rz_reg$r$A) - ps(FX$rz_none$r$A))
cat(sprintf("Seasons where rz_reg beats rz_fit: %d of 15; beats rz_none: %d of 15\n", sum(per$reg_vs_fit > 0), sum(per$reg_vs_none > 0)))
print(per |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
wts <- map_dfr(FX$rz_fit$fits, \(f) as_tibble(as.list(f$b)), .id = "season")
cat("Fitted weights, current xEPA (median over folds):\n"); print(round(map_dbl(wts[-1], median), 2))
write_parquet(rz_lk, file.path(PROJ_ROOT, "data", "processed", "red_zone_lookup_dev.parquet"))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "red_zone_dev.parquet"))
cli::cli_alert_success("Wrote red_zone_lookup_dev.parquet, red_zone_dev.parquet")
}
