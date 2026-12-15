# =============================================================================
# 86_dvoa_hypotheses.R
# Hypotheses for the gap between weekly xEPA and weekly DVOA (user,
# 2026-12-12). After R/83–85, DVOA leads xEPA alone by ~0.03 in weeks 5–8
# (2009–15); opponent-adjustment phase-in, ST weight and ridge size don't
# explain it. Each hypothesis below is a documented DVOA feature (FO "Methods
# to our Madness" 2008/2013/2016; Schatz, "Introducing DVOA v6.0" 2009, "v7.0"
# 2012, "DVOA Re-introduced and Refined" 2004, "DVOA Gets Another Upgrade"
# 2004; archived copies in data/external/dvoa/methods/) that xEPA handles
# differently, turned into a change to xEPA's play values or columns.
#
#   sv_add       DVOA scores plays in "success points" (45/60/100% of yards to
#                go; fractional below; big plays up to 5 at 40+ yards; −1 for a
#                loss of 3+; TD +1.5; INT −6, 4th-down INT −2, none in the
#                last 2 min; fumble −1.7…−4.0 by how often that kind is lost,
#                recovered or not; turnover within 20 of a goal line −1),
#                each play against the average for its down × distance ×
#                field zone; red zone ×1.20 offense, ×1.05 defense.
#                Added as two fitted columns (offense, defense).
#   sv_replace   OFF/DEF on success points instead of EPA (scrimmage plays);
#                non-scrimmage plays (ST, penalties) as their own columns.
#   cap40        DVOA's big-play credit stops growing at 40 yards: runs and
#                completions past 40 valued as stopped at 40 (EP recomputed).
#   cap20        same at 20 (sensitivity; R/32 tested 20/30 full-season).
#   int_actual   DVOA credits defenses with actual INTs; xEPA's defense gets
#                the expected-INT model. Defense: actual INT (standard return).
#   sack_actual  DVOA counts sacks at their yardage; xEPA's defense gets the
#                mean sack value. Defense: actual sack EPA.
#   rz_bonus     red zone plays ×1.20 offense, ×1.05 defense (DVOA v7.0).
#   zone_v4      red zone ×1.20 both sides, back zone (own 20–39) ×1.10
#                (DVOA v4.0).
#   pen_dvoa     DVOA counts only four penalties: DPI and intentional
#                grounding (both sides), false start and delay of game
#                (offense only). xEPA counts every accepted penalty
#                (34,938 no-play rows). Other no-play rows weight 0; FS/DOG
#                give the defense no credit.
#   aborted_off  aborted snaps / unforced fumbles count against the offense
#                only (v6.0); the defense gets the average play instead.
#   st_hidden    "hidden" special teams: returners are not judged on the kick
#                distance (kickoffs, punts); their value = EPA minus its
#                expectation given kick spot and distance, plus the spot mean.
#   dome         offense penalty / defense bonus indoors (v6.0): dome and
#                closed-roof scrimmage plays shifted by the league indoor −
#                outdoor EPA difference.
#   endhalf      separate baseline for the last 2 min of the first half when
#                the offense is not near FG range (v6.0): those plays shifted
#                to the league scrimmage mean.
#   int4th       4th-down INTs: none in the last 2 min of a game, otherwise
#                half the penalty (offense side; v7.0).
#   drop_2pt_onside  two-point tries and onside kicks out (not in DVOA).
#   no_third     DVOA takes third downs as they happened: xEPA's third-down
#                regression removed.
#   no_ten       DVOA has no goal-to-go rescaling (it uses a TD bonus):
#                xEPA's inside-10 piece removed.
#   no_gs        xEPA's game-script shift removed (DVOA has its own
#                4th-quarter baselines; tests whether ours over-corrects).
#   core_only    DVOA has no sack/incompletion-depth terms: OFF + DEF only.
#   opp_type     DVOA adjusts passes for the opponent's pass defense and runs
#                for its run defense: opponent adjustment solved by play type
#                (pass / run / other), team value = its own mix.
# Each variant: play values → team columns → weights refit by nested LOSO
# (as the adopted xEPA) → full-season views A/B and weekly ratings (weeks
# 2–17, ridge 60) with those weights. "base" must reproduce adopted xEPA.
# Score (user, 2026-12-12: gap + guardrails):
#   primary   Δr of weekly xEPA alone vs adopted on the weekly-DVOA games,
#             weeks 5–8 and 2–17, 2009–15 and 2003–15 (gap to DVOA)
#   guardrails weekly xEPA alone on all games; adopted blend refit; full-season
#             views A/B; wEPA shown as reference.
# DEV 2003–15 (weekly), DEV 2001–15 (full season); rest games out. No VAL/TEST.
# Args: variant names to (re)compute; none → all missing. Cache per variant:
#   data/processed/dvoa_hyp/<name>.rds; summary dvoa_hyp_summary_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(xepa_opp_type = FALSE)                       # compares against xEPA before play-type adjustment (adopted after this test)
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
HYP <- file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp"); dir.create(HYP, showWarnings = FALSE)
E <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp_extra_dev.parquet"))
stopifnot(identical(E$game_id, P$game_id), identical(E$play_id, P$play_id))
tick <- function(..., .envir = parent.frame()) cli::cli_alert_info(paste(format(Sys.time(), "%H:%M:%S"), ...), .envir = .envir)

# --- per-play pieces; rows of season s use constants from the other seasons ---------------------------------
fold_vec <- function(f) { out <- numeric(nrow(P)); for (s in SS) { i <- which(seas == as.integer(s)); out[i] <- f(s, i, seas != as.integer(s)) }; out }
yl <- coalesce(P$yardline_100, 50)
m_sc <- is_scrim & !coalesce(P$is_two_pt, FALSE)                    # scrimmage plays DVOA scores
in_rz <- m_sc & yl <= 20
turnover <- f_int | f_lost

# success points (DVOA), deviation from the down × distance × zone average
SV <- local({
  need <- pmax(coalesce(P$ydstogo, 10), 1); d <- pmin(dn, 4); g <- yg
  thr <- c(.45, .6, 1, 1)[d] * need
  conv <- (z(P$first_down) | z(P$touchdown)) & !turnover
  succ <- if_else(d >= 3, conv, g >= thr)
  big <- approx(c(-999, 0, 10, 20, 40, 999), c(0, 0, 3, 4, 5, 5), g)$y
  val <- case_when(succ & conv ~ pmax(1, big), succ ~ pmin(pmax(1, big), 1.5),
                   g > 0 ~ pmin(g / thr, 1)^2.75, g <= -3 ~ -1, TRUE ~ g / 3)
  val <- val + 1.5 * (z(P$touchdown) & !turnover)
  ispot <- yl - coalesce(P$air_yards, 8)
  int_v <- case_when(d == 4 & coalesce(P$game_seconds_remaining, 999) <= 120 ~ 0, d == 4 ~ -2, TRUE ~ -6) - ((ispot <= 20 | ispot >= 80) & d < 4)
  val <- ifelse(f_int, int_v, val)
  fum_pen <- fold_vec(function(s, i, k) {
    p <- tapply(f_lost[k & f_fum & m_sc], fum_type[k & f_fum & m_sc], mean)
    -(1.7 + 2.3 * coalesce(p[fum_type[i]], mean(p))) - (f_lost[i] & (yl[i] <= 20 | yl[i] >= 80)) })
  val <- ifelse(f_fum & m_sc, val + fum_pen, val)
  cell <- interaction(pmin(d, 3), cut(need, c(0, 1, 2, 4, 7, 10, 15, 999)), cut(yl, c(-1, 10, 20, 40, 60, 80, 100)), drop = TRUE)
  dev <- fold_vec(function(s, i, k) { b <- tapply(val[k & m_sc], cell[k & m_sc], mean); val[i] - coalesce(as.vector(b[cell[i]]), mean(val[k & m_sc])) })
  dev[!m_sc] <- 0
  list(o = dev * ifelse(in_rz, 1.20, 1), d = dev * ifelse(in_rz, 1.05, 1))
})
CAP <- map(c(c40 = 40, c20 = 20), \(cp) adj_cap(adj_cap(P$epa, cp, "run"), cp, "pass") - P$epa)
pen <- E$penalty_type
nop <- pt == "no_play"
PEN_BOTH <- nop & coalesce(pen %in% c("Defensive Pass Interference", "Intentional Grounding"), FALSE)
PEN_OFF <- nop & coalesce(pen %in% c("False Start", "Delay of Game"), FALSE)
PEN_DROP <- nop & !PEN_BOTH & !PEN_OFF
AB <- f_fum & (z(E$fumble_not_forced) | z(E$aborted_play))
AB_VAL <- fold_vec(function(s, i, k) { mu <- tapply(P$epa[k & is_scrim & !f_fum], pt[k & is_scrim & !f_fum], mean); coalesce(as.vector(mu[pt[i]]), 0) })
ST_RET <- local({                                                        # returner-side value without kick distance
  ko <- pt == "kickoff" & !E$onside & !is.na(P$kick_distance); pu <- pt == "punt" & !z(P$punt_blocked) & !is.na(P$kick_distance)
  sp <- cut(yl, seq(-1, 100, 10)); kd <- cut(P$kick_distance, seq(-10, 100, 5)); ty <- if_else(ko, "ko", "pu")
  dlt <- fold_vec(function(s, i, k) {
    kk <- k & (ko | pu)
    m1 <- tapply(P$epa[kk], interaction(ty[kk], sp[kk], kd[kk], drop = TRUE), mean)
    m0 <- tapply(P$epa[kk], interaction(ty[kk], sp[kk], drop = TRUE), mean)
    j <- (ko | pu)[i]; out <- numeric(length(i))
    e1 <- as.vector(m1[as.character(interaction(ty[i], sp[i], kd[i]))]); e0 <- as.vector(m0[as.character(interaction(ty[i], sp[i]))])
    out[j] <- coalesce(-e1[j] + e0[j], 0); out })
  list(ko = ifelse(ko, dlt, 0), pu = ifelse(pu, dlt, 0))
})
indoor <- coalesce(P$roof, "") %in% c("dome", "closed")
DOME <- fold_vec(function(s, i, k) { dl <- mean(P$epa[k & is_scrim & indoor]) - mean(P$epa[k & is_scrim & !indoor]); -dl * (is_scrim & indoor)[i] })
endh <- is_scrim & coalesce(P$qtr, 0) == 2 & coalesce(P$half_seconds_remaining, 999) <= 120 & yl > 45
ENDH <- fold_vec(function(s, i, k) { (mean(bv$vo[k & is_scrim]) - mean(bv$vo[k & endh])) * endh[i] })
INT4 <- fold_vec(function(s, i, k) { cf4 <- idelta[[s]]$cf[4]; j <- (f_int & dn == 4)[i]; v <- bv$vo[i]
  tgt <- ifelse(coalesce(P$game_seconds_remaining[i], 999) <= 120, cf4, (v + cf4) / 2); ifelse(j, tgt - v, 0) })
TYPES <- case_when(pt == "pass" ~ 1L, pt == "run" ~ 2L, TRUE ~ 3L)
tick("per-play pieces built")

# --- variants -------------------------------------------------------------------------------------------------
third_parts <- function(rows, s) { a <- third_adj(rows, s); list(off = if (is.null(THIRD_OFF)) a$off else THIRD_OFF(rows, s), def = a$def) }
V <- list(
  base = list(),
  sv_add = list(extra = \(x, of, df) cbind(SVo = of(SV$o), SVd = df(SV$d)), cols = c(XCOLS, "SVo", "SVd")),
  sv_replace = list(core = \(x, of, df) cbind(OFF = of(SV$o), DEF = df(SV$d), OTHo = of(x$vo * !m_sc), OTHd = df(x$vd * !m_sc)),
                    cols = c("OFF", "DEF", "OTHo", "OTHd", "sack", "incd")),
  cap40 = list(mod = \(x, r, s) { x$vo <- x$vo + CAP$c40; x$vd <- x$vd + CAP$c40; x }),
  cap20 = list(mod = \(x, r, s) { x$vo <- x$vo + CAP$c20; x$vd <- x$vd + CAP$c20; x }),
  int_actual = list(mod = \(x, r, s) { x$vd <- x$vd - (int_model_vd(bv$vd, bv$vo, r, s, idelta) - bv$vd); x }),
  sack_actual = list(mod = \(x, r, s) { sk <- f_sack & !f_fum; x$vd[sk] <- x$vd[sk] - bv$vd[sk] + bv$vo[sk]; x }),
  rz_bonus = list(mod = \(x, r, s) { x$vo <- x$vo * ifelse(in_rz, 1.20, 1); x$vd <- x$vd * ifelse(in_rz, 1.05, 1); x }),
  zone_v4 = list(mod = \(x, r, s) { f <- ifelse(in_rz, 1.2, ifelse(m_sc & yl > 60 & yl <= 80, 1.1, 1)); x$vo <- x$vo * f; x$vd <- x$vd * f; x }),
  pen_dvoa = list(mod = \(x, r, s) { x$w <- x$w * !PEN_DROP; x$vd <- ifelse(PEN_OFF, 0, x$vd); x }),
  aborted_off = list(mod = \(x, r, s) { x$vd <- ifelse(AB, AB_VAL, x$vd); x }),
  st_hidden = list(mod = \(x, r, s) { x$vo <- x$vo + ST_RET$ko; x$vd <- x$vd + ST_RET$pu; x }),
  dome = list(mod = \(x, r, s) { x$vo <- x$vo + DOME; x$vd <- x$vd + DOME; x }),
  endhalf = list(mod = \(x, r, s) { x$vo <- x$vo + ENDH; x$vd <- x$vd + ENDH; x }),
  int4th = list(mod = \(x, r, s) { x$vo <- x$vo + INT4; x }),
  drop_2pt_onside = list(mod = \(x, r, s) { x$w <- x$w * !(coalesce(P$is_two_pt, FALSE) | E$onside); x }),
  no_third = list(mod = \(x, r, s) { a <- third_parts(r, s); x$vo <- x$vo - a$off; x$vd <- x$vd - a$def; x }),
  no_ten = list(mod = \(x, r, s) { d <- TEN_SHIFT[[s]]; x$vo <- x$vo - d; x$vd <- x$vd - d; x }),
  no_gs = list(mod = \(x, r, s) { g <- GS_SHIFT[[s]]; x$vo <- x$vo - g$vo; x$vd <- x$vd - g$vd; x }),
  core_only = list(cols = c("OFF", "DEF")),
  opp_type = list(fe = "type")
)
# stage 2 (after the single-hypothesis results): combinations, and success points alone (for the blend term)
chain <- function(...) { fs <- map(list(...), \(n) V[[n]]$mod); \(x, r, s) { for (f in fs) x <- f(x, r, s); x } }
V <- c(V, list(
  combo_a = list(mod = chain("cap40", "aborted_off"), fe = "type"),
  combo_b = list(mod = chain("cap40", "aborted_off", "pen_dvoa", "int_actual"), fe = "type"),
  combo_c = list(mod = chain("cap40", "aborted_off", "no_third"), fe = "type"),
  combo_sv = list(mod = chain("cap40", "aborted_off"), fe = "type", extra = V$sv_add$extra, cols = V$sv_add$cols),
  sv_only = list(extra = V$sv_add$extra, cols = c("SVo", "SVd")),
  sv_only_type = list(extra = V$sv_add$extra, cols = c("SVo", "SVd"), fe = "type")
))

fe_by_type <- function(S, fe_sub) {
  ty <- TYPES[S$rows]; subs <- map(1:3, \(t) sub_S(S, ty == t))
  po <- factor(P$posteam[S$rows], S$teams); de <- factor(P$defteam[S$rows], S$teams)
  function(v, w) {
    ww <- w[S$rows]; vv <- v[S$rows]; off <- 0; def <- 0
    for (t in 1:3) { k <- ty == t; f <- fe_sub(subs[[t]], v, w); mu <- sum(ww[k] * vv[k]) / sum(ww[k])
      off <- off + as.vector(tapply(ww * k, po, sum, default = 0)) * (mu + f$off)
      def <- def + as.vector(tapply(ww * k, de, sum, default = 0)) * (mu + f$def) }
    off <- off / as.vector(tapply(ww, po, sum, default = 0)); def <- def / as.vector(tapply(ww, de, sum, default = 0))
    list(off = off - mean(off), def = def - mean(def))
  }
}
xepa_cols_v <- function(S, s, v, fe_sub) {
  x <- xepa_values(S$rows, s); x$w <- bv$w
  if (!is.null(v$mod)) x <- v$mod(x, S$rows, s)
  fe_fun <- if (identical(v$fe, "type")) fe_by_type(S, fe_sub) else \(vv, w) fe_sub(S, vv, w)
  of <- \(vv) fe_fun(vv, x$w)$off; df <- \(vv) -fe_fun(vv, x$w)$def
  m <- if (!is.null(v$core)) v$core(x, of, df) else cbind(OFF = of(x$vo), DEF = df(x$vd))
  m <- cbind(m, sack = df(x$vd * f_sack), incd = df(P$epa * depth * f_inc))
  if (!is.null(v$extra)) m <- cbind(m, v$extra(x, of, df))
  rownames(m) <- S$teams; m
}
FE_FULL <- \(S, v, w) fe2(prep_S(S, w), v)
FE_WEEK <- \(S, v, w) fe_season(S, v, w, ridge = RIDGE)

run_variant <- function(nm) {
  v <- V[[nm]]; cols <- v$cols %||% XCOLS
  T <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) xepa_cols_v(S, s, v, FE_FULL))))
  fits <- nested(list(x = T), \(.) cols); R <- as_AB(fits, list(x = T))
  tick("{nm}: full season fit (view A r {round(mean(score(H, R$A, 'A')$r), 4)})")
  TW <- map_dfr(SEAS, function(s) { sc <- as.character(s); b <- fits[[sc]]$b
    wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
    map_dfr(wks, \(w) { S <- week_S(s, w); M <- xepa_cols_v(S, sc, v, FE_WEEK)
      tibble(season = s, week = w, team = S$teams, x = as.vector(M[, names(b), drop = FALSE] %*% b)) }) })
  out <- list(R = R, b = map(fits, "b"), lam = map_dbl(fits, "lam"), TW = TW)
  saveRDS(out, file.path(HYP, paste0(nm, ".rds"))); tick("{nm}: weekly done"); out
}

todo <- commandArgs(TRUE); if (!length(todo)) todo <- names(V)
for (nm in todo) if (!file.exists(file.path(HYP, paste0(nm, ".rds"))) || nm %in% commandArgs(TRUE)) run_variant(nm)
if (Sys.getenv("DVOA_HYP_COMPUTE_ONLY") == "1") quit(save = "no")

# --- score ---------------------------------------------------------------------------------------------------
RES <- map(names(V) |> set_names(), \(nm) readRDS(file.path(HYP, paste0(nm, ".rds"))))
b_chk <- max(map_dbl(SS, \(s) max(abs(RES$base$b[[s]] - XEPA_FITS[[s]]$b[names(RES$base$b[[s]])]))))
k <- \(s, w, t) paste(s, w, t)
Gw <- G$week >= 2
for (nm in names(V)) { d <- RES[[nm]]$TW; vv <- setNames(d$x, k(d$season, d$week, d$team))
  G[[paste0("x_", nm)]] <- ifelse(Gw, vv[k(G$season, G$week, G$home_team)] - vv[k(G$season, G$week, G$away_team)], 0) }
w_chk <- max(abs((G$x_base - G$xepa)[Gw]))
cat(sprintf("base reproduces adopted xEPA: weights %.1e, weekly %.1e\n", b_chk, w_chk)); stopifnot(b_chk < 1e-8, w_chk < 1e-8)

A <- stageA(c("p_xepa", "p2_tot", "qbp")); pre <- A$pred
blend_with <- function(xcol) {
  X_of <- function(K) { h <- K / (K + G$n); cbind(pre = pre, pre_h = pre * h, xepa = G[[xcol]], xepa_h = G[[xcol]] * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
  pred <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & G$season != i; b <- G$season == i; cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) })
    X <- X_of(FADE_KS[which.max(inner)]); cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; kk <- colnames(X) != "home"
    pred[!tr] <- X[!tr, kk] %*% cf[kk] }
  pred }
for (nm in names(V)) G[[paste0("b_", nm)]] <- blend_with(paste0("x_", nm))
blend_with2 <- function(xcol, ecol) {                     # blend + a second in-season term with its own fade
  X_of <- function(K) { h <- K / (K + G$n); cbind(pre = pre, pre_h = pre * h, xepa = G[[xcol]], xepa_h = G[[xcol]] * h, e = G[[ecol]], e_h = G[[ecol]] * h,
                                                  qbv = G$qbv, qbc = G$qbc, home = G$home) }
  pred <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & G$season != i; b <- G$season == i; cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) })
    X <- X_of(FADE_KS[which.max(inner)]); cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; kk <- colnames(X) != "home"
    pred[!tr] <- X[!tr, kk] %*% cf[kk] }
  pred }
EXTRA_B <- list(sv2 = c("x_base", "x_sv_only"), sv2_type = c("x_opp_type", "x_sv_only_type"), sv2_combo = c("x_combo_a", "x_sv_only_type"))
for (nm in names(EXTRA_B)) G[[paste0("b_", nm)]] <- blend_with2(EXTRA_B[[nm]][1], EXTRA_B[[nm]][2])
stopifnot(max(abs(G$b_base - stageB_smooth(pre))) < 1e-9)
tick("blends refit")

FULL <- map_dfr(names(V)[-1], \(nm) compare(H, RES[[nm]]$R$A, RES[[nm]]$R$B, RES$base$R$A, RES$base$R$B) |> mutate(variant = nm, .before = 1))
sc <- make_scorer(G, all_label = "1-17")
pr <- \(scr, a, b, keep = \(d) TRUE) scr$pair(a, b, keep) |> select(bucket, d, lo, hi)
WK <- map_dfr(names(V)[-1], \(nm) bind_rows(pr(sc, paste0("x_", nm), "x_base") |> mutate(what = "x_all"),
                                            pr(sc, paste0("b_", nm), "b_base") |> mutate(what = "blend")) |> mutate(variant = nm)) |>
  bind_rows(map_dfr(names(EXTRA_B), \(nm) pr(sc, paste0("b_", nm), "b_base") |> mutate(what = "blend", variant = nm)))
cli::cli_h2("Blend with a separate fading success-point term (Δr vs adopted blend, by bucket)")
print(WK |> filter(variant %in% names(EXTRA_B)) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
dvk <- setNames(dv$total_dvoa, k(dv$season, dv$through_week, dv$team))
D <- G |> mutate(dvoa = dvk[k(season, week - 1, home_team)] - dvk[k(season, week - 1, away_team)], wepa = wepa_adj) |> filter(!is.na(dvoa))
sd2 <- make_scorer(D, all_label = "2-17")
DG <- map_dfr(names(V)[-1], \(nm) bind_rows(pr(sd2, paste0("x_", nm), "x_base") |> mutate(what = "dvoa_0315"),
                                            pr(sd2, paste0("x_", nm), "x_base", nf_seasons) |> mutate(what = "dvoa_0915")) |> mutate(variant = nm))
REF <- bind_rows(map_dfr(c("dvoa", "wepa", "x_base"), \(m) sd2$summ(m, nf_seasons, m) |> mutate(set = "dvoa_0915")),
                 map_dfr(c("dvoa", "wepa", "x_base"), \(m) sd2$summ(m, \(d) TRUE, m) |> mutate(set = "dvoa_0315")))
cli::cli_h2("Reference r on the weekly-DVOA games")
print(REF |> select(set, method, bucket, r) |> mutate(r = round(r, 3)) |> pivot_wider(names_from = bucket, values_from = r), width = 200)

g <- \(t, wh, bk, col = "d") { nm <- gsub("-", ".", paste(wh, bk, col, sep = "_")); t |> filter(what == wh, bucket == bk) |> transmute(variant, !!nm := .data[[col]]) }
SUM <- reduce(list(FULL |> transmute(variant, full_dA = dA, full_dA_lo = dA_lo, full_dA_hi = dA_hi, full_dB = dB),
                   g(DG, "dvoa_0915", "5-8"), g(DG, "dvoa_0915", "5-8", "lo"), g(DG, "dvoa_0915", "5-8", "hi"), g(DG, "dvoa_0915", "2-17"),
                   g(DG, "dvoa_0315", "5-8"), g(DG, "dvoa_0315", "2-17"),
                   g(WK, "x_all", "2-4"), g(WK, "x_all", "5-8"), g(WK, "x_all", "9-12"), g(WK, "x_all", "13-17"), g(WK, "x_all", "1-17"),
                   g(WK, "x_all", "1-17", "lo"), g(WK, "x_all", "1-17", "hi"), g(WK, "blend", "1-17"), g(WK, "blend", "1-17", "lo"), g(WK, "blend", "1-17", "hi")),
              left_join, by = "variant") |>
  mutate(guard_flag = (full_dA < -0.003) | (x_all_1.17_d < -0.003) | (blend_1.17_d < -0.002)) |>
  arrange(desc(dvoa_0915_5.8_d))
cli::cli_h1("DVOA-gap hypotheses: Δr vs adopted xEPA (positive = closer to / past DVOA)")
print(SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
cli::cli_h2("Weights per variant (median over folds) and λ")
print(map_dfr(names(V), \(nm) { b <- RES[[nm]]$b; cn <- names(b[[1]])
  tibble(variant = nm, weights = paste(cn, round(map_dbl(cn, \(c) median(map_dbl(b, c))), 2), sep = "=", collapse = " "), lam = median(RES[[nm]]$lam)) }), n = Inf, width = 250)
write_parquet(SUM, file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp_summary_dev.parquet"))
write_parquet(bind_rows(FULL |> mutate(what = "full"), WK, DG), file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp_detail_dev.parquet"))
write_parquet(G |> select(game_id, season, week, bucket, margin, starts_with("x_"), starts_with("b_")), file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp_preds_dev.parquet"))
cli::cli_alert_success("Wrote dvoa_hyp_summary_dev.parquet, dvoa_hyp_detail_dev.parquet, dvoa_hyp_preds_dev.parquet")
