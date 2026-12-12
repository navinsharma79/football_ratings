# =============================================================================
# 75_qb_third_red.R
# How much does the QB drive third-down and red-zone conversion? (user,
# 2026-12-11: "third down dropbacks, especially medium and long, and red-zone
# conversion are QB-driven stats"). Diagnostic only; nothing adopted.
#
# Events (DEV 2001–2015), each centered within season and adjusted for the
# defense (its season mean, shrunk with k events):
#   third        3rd-down QB dropback: converted − p_lg (R/33's league
#                probability by distance and field zone), k 150
#   third_short / _med / _long   the same at 1–3 / 4–6 / 7+ yards to go
#   third_resid  third minus c × the QB's early-down dropback success rate
#                (c fit on full QB-seasons): third-down skill beyond what his
#                early-down play already shows
#   rz_td        red-zone trip (R/39: a drive with a snap at the opp. 20 or
#                closer) ending in a TD − p_rz (by entry yardline and down),
#                credited to the drive's QB (most dropbacks), k 40
#   rz_resid     rz_td minus c × the QB's dropback success outside the red zone
#   rz_db_sr     red-zone dropback success rate (EPA > 0), k 150
#   early_sr     1st/2nd-down dropback success rate, k 300 (reference: a stat
#                that is mostly the QB's)
# Who owns it: method-of-moments covariances between pairs (weighted by the
# harmonic mean of the two counts), so binomial noise drops out:
#   A  same QB, same team-season, odd vs even weeks   = QB + team context
#   B  two different QBs, same team-season            = team context
#   C  same QB, same team, season s vs s+1            = persistent QB + team
#   D  same QB, new team, s vs s+1                    = persistent QB only
#   E  same team, new primary QB, s vs s+1            = persistent team only
# QB share within a season = 1 − cov(B)/cov(A); with the QB across seasons =
# cov(D)/cov(C); with the team = cov(E)/cov(C). Bootstrap over pairs.
# Output: data/processed/qb_third_red_dev.parquet
# =============================================================================

options(rz_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "39_red_zone.R"))
stopifnot(max(seas) <= 2015)
qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)
db <- !is.na(qbid) & has_pos & !is.na(P$epa)
mk <- function(i, x, qb, k) tibble(season = seas[i], week = P$week[i], qb = qb, team = P$posteam[i], def = P$defteam[i], x = as.numeric(x), k = k)

ev <- list()
i3 <- which(td3 & db & !is.na(p_lg)); y3 <- ytg[i3]
ev$third <- mk(i3, conv[i3] - p_lg[i3], qbid[i3], 150)
ev$third_short <- mk(i3[y3 <= 3], (conv - p_lg)[i3[y3 <= 3]], qbid[i3[y3 <= 3]], 150)
ev$third_med <- mk(i3[y3 >= 4 & y3 <= 6], (conv - p_lg)[i3[y3 >= 4 & y3 <= 6]], qbid[i3[y3 >= 4 & y3 <= 6]], 150)
ev$third_long <- mk(i3[y3 >= 7], (conv - p_lg)[i3[y3 >= 7]], qbid[i3[y3 >= 7]], 150)
ie <- which(early & db); ev$early_sr <- mk(ie, succ[ie], qbid[ie], 300)
ifd <- which(non_rz & db); ev$field_sr <- mk(ifd, succ[ifd], qbid[ifd], 300)
irz <- which(in_R & db); ev$rz_db_sr <- mk(irz, succ[irz], qbid[irz], 150)
gkey <- paste(P$game_id, P$posteam)
dq <- tibble(d = dkey[db], qb = qbid[db]) |> count(d, qb) |> arrange(d, desc(n)) |> distinct(d, .keep_all = TRUE)
gq <- tibble(g = gkey[db], qb = qbid[db]) |> count(g, qb) |> arrange(g, desc(n)) |> distinct(g, .keep_all = TRUE)
ir <- which(rz_entry)
qr <- coalesce(dq$qb[match(dkey[ir], dq$d)], gq$qb[match(gkey[ir], gq$g)])
ev$rz_td <- mk(ir, tdt[ir] - p_rz[ir], qr, 40) |> filter(!is.na(qb))
cat(sprintf("Events: 3rd-down dropbacks %d (short %d, medium %d, long %d); red-zone trips %d (%.1f%% credited by game QB)\n",
  nrow(ev$third), nrow(ev$third_short), nrow(ev$third_med), nrow(ev$third_long), nrow(ev$rz_td), 100 * mean(is.na(dq$qb[match(dkey[ir], dq$d)]))))

adj <- function(e) e |> group_by(season) |> mutate(x = x - mean(x)) |> group_by(season, def) |>
  mutate(x = x - sum(x) / (n() + k[1])) |> ungroup()
agg <- function(e) { e <- adj(e) |> mutate(half = if_else(week %% 2 == 1, "odd", "even"))
  bind_rows(e |> group_by(season, qb, team) |> summarise(n = n(), v = mean(x), .groups = "drop") |> mutate(part = "full"),
            e |> group_by(season, qb, team, part = half) |> summarise(n = n(), v = mean(x), .groups = "drop")) }
AG <- map(ev, agg)
resid <- function(A, R, nmin, nrmin) {                 # A minus c × R (same QB, team, season, part)
  j <- A |> inner_join(R |> select(season, qb, team, part, n_r = n, v_r = v), by = c("season", "qb", "team", "part"))
  f <- j |> filter(part == "full", n >= nmin, n_r >= nrmin)
  c_ <- unname(coef(lm(v ~ 0 + v_r, f, weights = n)))
  cat(sprintf("  c = %.3f\n", c_))
  j |> mutate(v = v - c_ * v_r) |> select(-n_r, -v_r)
}
cat("third_resid (vs early-down dropback success):"); AG$third_resid <- resid(AG$third, AG$early_sr, 50, 150)
cat("rz_resid (vs dropback success outside the red zone):"); AG$rz_resid <- resid(AG$rz_td, AG$field_sr, 15, 200)
AG$field_sr <- NULL

MINS <- list(third = c(20, 50), third_short = c(8, 20), third_med = c(8, 20), third_long = c(12, 30), third_resid = c(20, 50),
             rz_td = c(6, 15), rz_resid = c(6, 15), rz_db_sr = c(10, 25), early_sr = c(60, 150))
pairs_of <- function(A, m1, m2) {
  F <- A |> filter(part == "full")
  pA <- A |> filter(part == "odd") |> inner_join(A |> filter(part == "even"), by = c("season", "qb", "team"), suffix = c("_a", "_b")) |>
    filter(n_a >= m1, n_b >= m1)
  f1 <- F |> filter(n >= m1)
  pB <- f1 |> inner_join(f1, by = c("season", "team"), suffix = c("_a", "_b"), relationship = "many-to-many") |> filter(qb_a < qb_b)
  f2 <- F |> filter(n >= m2)
  qq <- f2 |> inner_join(f2 |> mutate(season = season - 1), by = c("season", "qb"), suffix = c("_a", "_b"), relationship = "many-to-many")
  prim <- f2 |> group_by(season, team) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup()
  pE <- prim |> inner_join(prim |> mutate(season = season - 1), by = c("season", "team"), suffix = c("_a", "_b")) |> filter(qb_a != qb_b)
  list(A = pA, B = pB, C = qq |> filter(team_a == team_b), D = qq |> filter(team_a != team_b), E = pE) |>
    map(\(d) d |> transmute(a = v_a, b = v_b, w = 2 / (1 / n_a + 1 / n_b)))
}
wc <- function(d) { m <- cov.wt(cbind(d$a, d$b), wt = d$w); c(cov = m$cov[1, 2], r = m$cov[1, 2] / sqrt(m$cov[1, 1] * m$cov[2, 2])) }
summ <- function(P_) { s <- map(P_, wc)
  c(A_r = s$A[["r"]], B_r = s$B[["r"]], C_r = s$C[["r"]], D_r = s$D[["r"]], E_r = s$E[["r"]], true_sd = sqrt(max(s$A[["cov"]], 0)),
    qb_share_in = 1 - s$B[["cov"]] / s$A[["cov"]], with_qb = s$D[["cov"]] / s$C[["cov"]], with_team = s$E[["cov"]] / s$C[["cov"]]) }
set.seed(75)
RES <- imap_dfr(MINS, function(m, nm) {
  P_ <- pairs_of(AG[[nm]], m[1], m[2]); est <- summ(P_)
  B <- replicate(1000, summ(map(P_, \(d) d[sample(nrow(d), replace = TRUE), ])))
  ci <- \(k) sprintf("[%+.2f, %+.2f]", quantile(B[k, ], .025, na.rm = TRUE), quantile(B[k, ], .975, na.rm = TRUE))
  as_tibble(as.list(est)) |> mutate(metric = nm, .before = 1, ci_qb_share_in = ci("qb_share_in"), ci_with_qb = ci("with_qb"), ci_with_team = ci("with_team"),
                                    pairs = paste(map_int(P_, nrow), collapse = "/"))
})
cli::cli_h2("Who owns it (DEV 2001–15). r: A split-half, B other QB same team-season, C same QB+team next season, D same QB new team, E same team new QB")
print(RES |> select(metric, A_r, B_r, C_r, D_r, E_r, true_sd, pairs) |> mutate(across(where(is.double), \(x) round(x, 3))), width = 200)
cli::cli_h2("Shares of the repeatable part (from covariances; bootstrap 95%)")
print(RES |> transmute(metric, qb_share_in = sprintf("%.2f %s", qb_share_in, ci_qb_share_in), with_qb = sprintf("%.2f %s", with_qb, ci_with_qb),
                       with_team = sprintf("%.2f %s", with_team, ci_with_team)), width = 200)
write_parquet(RES, file.path(PROJ_ROOT, "data", "processed", "qb_third_red_dev.parquet"))
