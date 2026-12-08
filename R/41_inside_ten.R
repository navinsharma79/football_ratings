# =============================================================================
# 41_inside_ten.R
# Plays inside the 10s (user, 2026-12-08). The EP curve is linear between the
# 10s and bends inside them (opponent's 10: 0.11–0.17 points per yard vs
# 0.05–0.06 elsewhere), so a play there swings EPA more for the same
# execution. Per play, inside-10 plays carry about as much information about
# a team as other plays (split-half check, 2026-12-08), but ~1.4× the swing.
# Three variants on top of current xEPA (v3 + third-down c; INT model; fitted
# offR/defR), offense and defense treated the same:
#   A  midfield revaluation: a non-turnover scrimmage play inside a 10 gets
#      the EPA it would have had at midfield (nflfastR EP model): same down,
#      distance, yards gained and result.
#        before: down, ydstogo at the 50
#        after:  TD or first down -> 1st & 10 at 50 − yards
#                otherwise, downs 1–3 -> next down, ydstogo − yards, at 50 − yards
#                4th down failed -> opponent 1st & 10 at 50 + yards (negated)
#      Turnovers keep their (luck-adjusted) value. Clock and timeouts as at
#      the snap.  A_opp: opponent's 10 only; A_both: both 10s.
#   A2 (user, 2026-12-08) goal-to-go on the 1st & 10 scale: a goal-to-go play
#      becomes the same down & 10 at the 50, with gains scaled by 10 / yards
#      to go (a 2-yard TD on 1st & goal at the 2 = 10 yards on 1st & 10; losses
#      keep their actual yards). Other inside-10 plays keep down and distance.
#      (A itself maps 1st & goal at 2 to 1st & 2 at the 50, a rare state the EP
#      model overvalues: withdrawn, kept for the record.)
#   D  shrink the swing in place: v ← m + k·(v − m), m = league mean for the
#      play's down × distance × field-position cell, k = sd of EPA between the
#      20s / sd in its zone (capped at 1; so in practice the opponent's 10).
#   B  regress to the average: v ← m + w·(v − m) inside both 10s, m = league
#      mean of that zone (other seasons); w = 0.5 (B_half), 0 (B_full).
#   C  fitted weight (diagnostic): columns for offense / defense plays inside
#      the opponent's 10, fitted like offR/defR; implied multipliers printed.
# Each also without offR/defR where it could replace them.
# Output: data/processed/inside_ten_dev.parquet
# =============================================================================

options(rz_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "39_red_zone.R"))

yl100 <- P$yardline_100
opp10 <- is_scrim & has_pos & coalesce(yl100, 50) <= 10
own10 <- is_scrim & has_pos & coalesce(yl100, 50) >= 90
turn <- f_int | f_lost
tdo <- z(P$touchdown) & !turn
fd <- z(P$first_down) | tdo

# --- A: EPA at midfield -------------------------------------------------------------------------------
idx <- which((opp10 | own10) & !turn & !is.na(P$down) & !is.na(P$ydstogo))
st <- P[idx, c("season", "home_team", "posteam", "roof", "half_seconds_remaining", "posteam_timeouts_remaining", "defteam_timeouts_remaining")]
ep_state <- function(yl, down, ytg, flip = FALSE) {
  d <- st |> mutate(yardline_100 = pmin(pmax(yl, 1), 99), down = down, ydstogo = pmax(pmin(ytg, yardline_100), 1))
  if (flip) d <- d |> mutate(posteam = if_else(posteam == home_team, "__away", home_team),
                             posteam_timeouts_remaining = st$defteam_timeouts_remaining, defteam_timeouts_remaining = st$posteam_timeouts_remaining)
  nflfastR::calculate_expected_points(d)$ep
}
# check the EP model reproduces the stored ep at the actual snap
chk <- ep_state(yl100[idx], P$down[idx], P$ydstogo[idx])
cli::cli_alert_info("EP model check at the actual snap: cor {round(cor(chk, P$ep[idx], use = 'complete'), 4)}, mean |diff| {round(mean(abs(chk - P$ep[idx]), na.rm = TRUE), 3)}, mean diff {round(mean(chk - P$ep[idx], na.rm = TRUE), 3)}, sd of diff {round(sd(chk - P$ep[idx], na.rm = TRUE), 3)}")
# model-vs-stored EPA on the actual play (same model on both states): is the model's EPA the stored EPA?
epa_model_actual <- local({
  a <- case_when(tdo[idx] ~ 7 - 0, fd[idx] ~ ep_state(yl100[idx] - yg[idx], rep(1, length(idx)), rep(10, length(idx))),
                 P$down[idx] < 4 ~ ep_state(yl100[idx] - yg[idx], pmin(P$down[idx] + 1, 4), P$ydstogo[idx] - yg[idx]),
                 TRUE ~ -ep_state(100 - (yl100[idx] - yg[idx]), rep(1, length(idx)), rep(10, length(idx)), flip = TRUE))
  a - chk })
cli::cli_alert_info("Rebuilt EPA at the actual spot vs stored EPA (non-TD, non-turnover, not crossing a goal line): cor {round(cor(epa_model_actual[!tdo[idx] & yl100[idx] - yg[idx] > 0 & yl100[idx] - yg[idx] < 100], P$epa[idx][!tdo[idx] & yl100[idx] - yg[idx] > 0 & yl100[idx] - yg[idx] < 100], use = 'complete'), 3)}")
g <- yg[idx]; dn_i <- P$down[idx]; ytg_i <- P$ydstogo[idx]
before <- ep_state(rep(50, length(idx)), dn_i, ytg_i)
after <- case_when(fd[idx] ~ ep_state(50 - g, rep(1, length(idx)), rep(10, length(idx))),
                   dn_i < 4 ~ ep_state(50 - g, pmin(dn_i + 1, 4), ytg_i - g),
                   TRUE ~ -ep_state(50 + g, rep(1, length(idx)), rep(10, length(idx)), flip = TRUE))
epa_mid <- rep(NA_real_, nrow(P)); epa_mid[idx] <- after - before
# A2: goal-to-go on the 1st & 10 scale
g2g <- ytg_i >= yl100[idx]
yeq <- ifelse(g2g & g > 0, g * 10 / ytg_i, g); ytg_eq <- ifelse(g2g, 10, ytg_i)
before2 <- ep_state(rep(50, length(idx)), dn_i, ytg_eq)
after2 <- case_when(fd[idx] ~ ep_state(50 - yeq, rep(1, length(idx)), rep(10, length(idx))),
                    dn_i < 4 ~ ep_state(50 - yeq, pmin(dn_i + 1, 4), ytg_eq - yeq),
                    TRUE ~ -ep_state(50 + yeq, rep(1, length(idx)), rep(10, length(idx)), flip = TRUE))
epa_mid2 <- rep(NA_real_, nrow(P)); epa_mid2[idx] <- after2 - before2
ok_mid <- !is.na(epa_mid)
cat("\nInside-10 plays revalued at midfield (non-turnover):\n")
print(tibble(zone = if_else(opp10[ok_mid], "opp 1-10", "own 1-10"), epa = P$epa[ok_mid], mid = epa_mid[ok_mid], td = tdo[ok_mid]) |>
        group_by(zone) |> summarise(n = n(), mean_epa = mean(epa), mean_mid = mean(mid), sd_epa = sd(epa), sd_mid = sd(mid),
                                    mean_abs_epa = mean(abs(epa)), mean_abs_mid = mean(abs(mid)), cor = cor(epa, mid)) |>
        mutate(across(where(is.double), \(x) round(x, 3))))
cat("Examples (opponent's 10):\n")
print(tibble(down = P$down, ytg = P$ydstogo, yl = yl100, yards = yg, td = tdo, epa = P$epa, mid = epa_mid)[which(ok_mid & opp10)[c(1, 50, 200, 400, 800, 1600)], ] |>
        mutate(across(c(epa, mid), \(x) round(x, 2))))
dvA <- function(mask, em = epa_mid) { d <- ifelse(mask & ok_mid, em - P$epa, 0); function(s) d }
# centered: keep each zone's average value (other seasons), shrink only the swing
dvAc <- function(mask, epa_mid = get("epa_mid", envir = globalenv())) { cache <- list(); function(s) {
  if (!is.null(cache[[s]])) return(cache[[s]])
  z <- if_else(opp10, "opp", "own"); k <- which(seas != as.integer(s) & mask & ok_mid); i <- which(seas == as.integer(s) & mask & ok_mid)
  sh <- tapply(P$epa[k] - epa_mid[k], z[k], mean)                       # mean(actual) − mean(midfield) per zone
  d <- numeric(nrow(P)); d[i] <- epa_mid[i] + sh[z[i]] - P$epa[i]; cache[[s]] <<- d; d } }

# --- D: shrink the swing around the play's own cell mean ------------------------------------------------
ybk_d <- cut(yl100, c(0, 2, 5, 10, 20, 89, 94, 100), labels = c("o1-2", "o3-5", "o6-10", "o11-20", "mid", "w90-94", "w95-99"))
tbk_d <- cut(pmax(coalesce(P$ydstogo, 10), 1), c(0, 2, 5, 10, Inf), labels = c("1-2", "3-5", "6-10", "11+"))
cell_d <- paste(dn, tbk_d, ybk_d)
dvD <- function() { cache <- list(); function(s) {
  if (!is.null(cache[[s]])) return(cache[[s]])
  ko <- seas != as.integer(s) & is_scrim & has_pos & !turn
  k_mid <- sd(bv$vo[ko & ybk_d %in% c("o11-20", "mid") & yl100 > 20])
  kz <- c(opp = min(1, k_mid / sd(bv$vo[ko & opp10])), own = min(1, k_mid / sd(bv$vo[ko & own10])))
  m <- tapply(bv$vo[ko & (opp10 | own10)], cell_d[ko & (opp10 | own10)], mean)
  i <- which(seas == as.integer(s) & (opp10 | own10) & !turn)
  d <- numeric(nrow(P)); zz <- if_else(opp10[i], "opp", "own"); mc <- coalesce(m[cell_d[i]], 0)
  d[i] <- (kz[zz] - 1) * (bv$vo[i] - mc); cache[[s]] <<- d; d } }
ex_rows <- which(opp10 & !turn & P$down == 1 & P$ydstogo == 2 & yl100 == 2)
dD <- dvD()("2005")
cat("\n1st & goal at the 2 (all DEV plays of that kind), mean value by result:\n")
print(tibble(res = case_when(tdo[ex_rows] ~ "TD (2 yds)", yg[ex_rows] == 1 ~ "1-yard gain", yg[ex_rows] == 0 ~ "no gain", yg[ex_rows] < 0 ~ "loss", TRUE ~ "other"),
             actual = P$epa[ex_rows], A_rare_state = epa_mid[ex_rows], A2_1st_and_10 = epa_mid2[ex_rows]) |>
        group_by(res) |> summarise(n = n(), across(c(actual, A_rare_state, A2_1st_and_10), \(x) round(mean(x, na.rm = TRUE), 2))))
cat(sprintf("D: shrink factor inside opp 10 = %.2f (own 10 = %.2f, capped at 1); 1st & goal at 2 cell mean %.2f -> TD %.2f, stuff %.2f\n",
            min(1, sd(bv$vo[is_scrim & has_pos & !turn & yl100 > 20 & yl100 < 90]) / sd(bv$vo[opp10 & !turn])),
            min(1, sd(bv$vo[is_scrim & has_pos & !turn & yl100 > 20 & yl100 < 90]) / sd(bv$vo[own10 & !turn])),
            mean(bv$vo[ex_rows]), mean((bv$vo + dD)[ex_rows][tdo[ex_rows] & seas[ex_rows] == 2005]), mean((bv$vo + dD)[ex_rows][yg[ex_rows] == 0 & seas[ex_rows] == 2005])))

# --- B: regress to the zone average ----------------------------------------------------------------------
zone_of <- if_else(opp10, "opp", if_else(own10, "own", NA_character_))
dvB <- function(w) { cache <- list(); function(s) {
  if (!is.null(cache[[s]])) return(cache[[s]])
  k <- which(seas != as.integer(s) & !is.na(zone_of)); i <- which(seas == as.integer(s) & !is.na(zone_of))
  m <- tapply(bv$vo[k], zone_of[k], mean); d <- numeric(nrow(P)); d[i] <- (w - 1) * (bv$vo[i] - m[zone_of[i]])
  cache[[s]] <<- d; d } }

# --- C: fitted inside-10 columns -------------------------------------------------------------------------
team_cols_y <- function(S, s, keepR, dv = NULL, ten = FALSE) {
  m <- team_cols_x(S, s, FALSE, keepR, dv)
  if (ten) {
    Q <- prep_S(S, bv$w); vo <- bv$vo; vd <- int_model_vd(bv$vd, vo, S$rows, s, idelta)
    a <- third_adj(S$rows, s); vo <- vo + a$off; vd <- vd + a$def
    m <- cbind(m, offT = fe2(Q, vo * opp10)$off, defT = -fe2(Q, vd * opp10)$def)
  }
  m
}
build_y <- function(keepR, dv = NULL, ten = FALSE) add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) team_cols_y(S, s, keepR, dv, ten))))
fit_y <- function(Tx, keepR, ten = FALSE) { cols <- c(cols_x(keepR), if (ten) c("offT", "defT"))
  f <- nested(list(x = Tx), \(v) cols); list(fits = f, r = as_AB(f, list(x = Tx))) }

VAR <- list(current = list(TRUE, NULL, FALSE), noR = list(FALSE, NULL, FALSE),
            A_opp = list(TRUE, dvA(opp10), FALSE), Ac_opp = list(TRUE, dvAc(opp10), FALSE), Ac_opp_noR = list(FALSE, dvAc(opp10), FALSE),
            Ac_both = list(TRUE, dvAc(opp10 | own10), FALSE), Ac_both_noR = list(FALSE, dvAc(opp10 | own10), FALSE), A_both = list(TRUE, dvA(opp10 | own10), FALSE), A_both_noR = list(FALSE, dvA(opp10 | own10), FALSE),
            A2c_both = list(TRUE, dvAc(opp10 | own10, epa_mid2), FALSE), A2c_both_noR = list(FALSE, dvAc(opp10 | own10, epa_mid2), FALSE),
            A2_both = list(TRUE, dvA(opp10 | own10, epa_mid2), FALSE),
            D = list(TRUE, dvD(), FALSE), D_noR = list(FALSE, dvD(), FALSE),
            B_half = list(TRUE, dvB(0.5), FALSE), B_full = list(TRUE, dvB(0), FALSE), B_half_noR = list(FALSE, dvB(0.5), FALSE),
            C_ten = list(TRUE, NULL, TRUE), C_ten_noR = list(FALSE, NULL, TRUE))
FY <- imap(VAR, function(x, n) { cli::cli_alert_info("building {n}"); fit_y(build_y(x[[1]], x[[2]], x[[3]]), x[[1]], x[[3]]) })
res <- bind_rows(imap_dfr(FY[-1], \(f, n) cmp(f$r, FY$current$r, n, "current xEPA")),
                 cmp(FY$A_both$r, rb$nfelo, "A_both", "wepa_adj"), cmp(FY$current$r, rb$nfelo, "current", "wepa_adj"),
                 cmp(FY$Ac_opp_noR$r, FY$noR$r, "Ac_opp_noR", "noR (no red-zone weights)"),
                 cmp(FY$A2c_both_noR$r, FY$noR$r, "A2c_both_noR", "noR (no red-zone weights)"), cmp(FY$D_noR$r, FY$noR$r, "D_noR", "noR (no red-zone weights)"),
                 cmp(FY$A2c_both$r, rb$nfelo, "A2c_both", "wepa_adj"), cmp(with_qb(FY$A2c_both$r), with_qb(FY$current$r), "A2c_both + QB", "current + QB"),
                 cmp(FY$Ac_opp_noR$r, rb$nfelo, "Ac_opp_noR", "wepa_adj"), cmp(FY$Ac_opp_noR$r, rb$plain, "Ac_opp_noR", "plain"),
                 cmp(with_qb(FY$A_both$r), with_qb(FY$current$r), "A_both + QB", "current + QB"),
                 cmp(with_qb(FY$Ac_opp_noR$r), with_qb(FY$current$r), "Ac_opp_noR + QB", "current + QB"))
cli::cli_h1("Inside the 10s, DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
ps <- \(x) score(H, x, "A")$r
cat("Seasons beating current xEPA:", paste(names(FY)[-1], map_int(FY[-1], \(f) sum(ps(f$r$A) > ps(FY$current$r$A))), collapse = "; "), "(of 15)\n")
cat("\nC: implied weight on a play vs a play outside the red zone (median [min, max] over folds)\n")
q <- \(x) sprintf("%.2f [%.2f, %.2f]", median(x), min(x), max(x))
for (n in c("C_ten", "C_ten_noR")) { w <- map_dfr(FY[[n]]$fits, \(x) as_tibble(as.list(x$b)))
  oR <- if ("offR" %in% names(w)) w$offR else 0; dR <- if ("defR" %in% names(w)) w$defR else 0
  cat(sprintf("  %-10s offense: opp 11-20 %s, opp 1-10 %s | defense: opp 11-20 %s, opp 1-10 %s\n", n,
              q((w$OFF + oR) / w$OFF), q((w$OFF + oR + w$offT) / w$OFF), q((w$DEF + dR) / w$DEF), q((w$DEF + dR + w$defT) / w$DEF))) }
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "inside_ten_dev.parquet"))
cli::cli_alert_success("Wrote inside_ten_dev.parquet")
