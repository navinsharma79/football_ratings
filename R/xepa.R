# =============================================================================
# xepa.R
# Canonical xEPA: the current definition (user decisions through 2026-12-08),
# in one place, for full seasons or any subset of plays (weekly harness, live).
#
# Play values (offense vo, defense vd; EPA units):
#   1. plain EPA with the luck adjustments of xEPA v3 (32_xepa_v3.R): fumble
#      recovery, INT returns at the league mean, sack depth, FG make
#      probability; INT model on defense (QB-based expected INT rate)
#   2. third downs, option (c) (33_third_down.R): conversion over expected
#      regressed toward early-down success, the luck priced by the
#      convert-vs-fail lookup
#   3. inside both 10s, goal-to-go on the 1st & 10 scale (41_inside_ten.R,
#      A2 centered): a goal-to-go play is valued as the same down & 10 at the
#      50, gains scaled by 10 / yards to go (losses unscaled); other inside-10
#      plays keep down and distance at the 50; each zone keeps its league
#      mean (other seasons). Turnovers unchanged.
#   4. game script (43_game_script.R, user decision 2026-12-09): each
#      scrimmage play gets its game state's within-team effect added back,
#      per side (offense win probability at the snap: < 10, 10–25, 25–75,
#      75–90, > 90%); e.g. the leader's offense in a blowout +0.068/play.
#      Replaces the fitted win-probability column.
#      options(xepa_game_script = FALSE) before sourcing gives the
#      2026-12-08 version (with the wp column) for reproducing 42/43.
#   5. blocked kicks (44_special_teams.R, user decision 2026-12-09): a
#      blocked punt / FG / XP is valued as the league-average result of that
#      kick unblocked (punts by 10-yard field-position bucket, FGs by distance
#      bin, XPs overall). Defense side of blocked FGs stays with the FG
#      expected-make shift. options(xepa_blocks = FALSE) turns it off
#      (42, 43, 44 do, to reproduce their recorded results).
#   Side shrinkage (45_side_shrink.R, under test): options(xepa_side_shrink =
#      "fit" | "tot") multiplies each team's offense column by n/(n + K_off)
#      and its defense columns by n/(n + K_def), n = the team's plays on that
#      side in the sample, K = noise/signal from odd-vs-even repeatability in
#      the other seasons. "fit": OFF and DEF weights still fitted; "tot": one
#      shared weight on OFF + DEF, so their ratio comes from repeatability.
# Team columns (two-way FE opponent adjustment): OFF, DEF, sack (defense on
# sacks), incd (incompletion depth).
# Opponent adjustment by play type (R/89, user decision 2026-12-12): the FE
#   is solved separately for passes, runs and other plays (play_type), so a
#   pass is adjusted for the opponent's pass defense and a run for its run
#   defense; a team's column = Σ its own share of each type × (type mean +
#   its effect on that type). options(xepa_opp_type = FALSE) before sourcing
#   gives the earlier single solve (reproduces R/89 and earlier results).
#   Callers pass the per-subset solver: xepa_cols(S, s, solver = fe); a bare
#   fe_fun only works with the option off.
# xEPA = Σ βj·column; β by ridge, nested LOSO over DEV seasons (32_xepa_v3.R).
# Constants for season s always come from the other DEV seasons.
#
# Use:   source("R/xepa.R")          (DEV only)
#   xepa_cols(S, s, solver = fe)  team columns for play subset S of season s;
#                             solver(S, v, w) -> list(off, def) (default fe2,
#                             no ridge; weekly: fe = ridge 60)
#   XEPA_FITS[[s]]$b          weights for season s (fit without s)
#   XEPA_R$A / XEPA_R$B       harness ratings (views A and B)
#   xepa_rating(M, s)         Σ β·column for a column matrix
# Before TEST: rebuild the third-down lookup and the inside-10 means from
# recent seasons (4th-down era).
# =============================================================================

options(qb_game_lib = TRUE, xepa_v3_lib = TRUE, third_down_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "33_third_down.R"))
stopifnot(H_SPLIT == "DEV")

# --- inside the 10s: goal-to-go on the 1st & 10 scale ----------------------------------------------------
has_pos <- !is.na(P$posteam) & !is.na(P$defteam)
yl100 <- P$yardline_100
opp10 <- is_scrim & has_pos & coalesce(yl100, 50) <= 10
own10 <- is_scrim & has_pos & coalesce(yl100, 50) >= 90
turn <- f_int | f_lost
fd <- z(P$first_down) | (z(P$touchdown) & !turn)
local({
  idx <- which((opp10 | own10) & !turn & !is.na(P$down) & !is.na(P$ydstogo))
  st <- P[idx, c("season", "home_team", "posteam", "roof", "half_seconds_remaining", "posteam_timeouts_remaining", "defteam_timeouts_remaining")]
  ep_state <- function(yl, down, ytg, flip = FALSE) {
    d <- st |> mutate(yardline_100 = pmin(pmax(yl, 1), 99), down = down, ydstogo = pmax(pmin(ytg, yardline_100), 1))
    if (flip) d <- d |> mutate(posteam = if_else(posteam == home_team, "__away", home_team),
                               posteam_timeouts_remaining = st$defteam_timeouts_remaining, defteam_timeouts_remaining = st$posteam_timeouts_remaining)
    nflfastR::calculate_expected_points(d)$ep
  }
  g <- yg[idx]; dn_i <- P$down[idx]; ytg_i <- P$ydstogo[idx]; n <- length(idx)
  g2g <- ytg_i >= yl100[idx]
  yeq <- ifelse(g2g & g > 0, g * 10 / ytg_i, g); ytg_eq <- ifelse(g2g, 10, ytg_i)
  before <- ep_state(rep(50, n), dn_i, ytg_eq)
  after <- case_when(fd[idx] ~ ep_state(50 - yeq, rep(1, n), rep(10, n)),
                     dn_i < 4 ~ ep_state(50 - yeq, pmin(dn_i + 1, 4), ytg_eq - yeq),
                     TRUE ~ -ep_state(50 + yeq, rep(1, n), rep(10, n), flip = TRUE))
  e <- rep(NA_real_, nrow(P)); e[idx] <- after - before
  epa_ten <<- e
})
ten_zone <- if_else(opp10, "opp", "own")
ten_ok <- (opp10 | own10) & !is.na(epa_ten)
TEN_SHIFT <- map(SS |> set_names(), function(s) {            # value shift on the rows of season s (constants from the others)
  k <- which(seas != as.integer(s) & ten_ok); i <- which(seas == as.integer(s) & ten_ok)
  sh <- tapply(P$epa[k] - epa_ten[k], ten_zone[k], mean)
  d <- numeric(nrow(P)); d[i] <- epa_ten[i] + sh[ten_zone[i]] - P$epa[i]; d
})

# --- game script: within-team effect of game state, per side ------------------------------------------------
XEPA_GS <- isTRUE(getOption("xepa_game_script", TRUE))
GS_STATES <- c("trail_big", "trail", "close", "lead", "lead_big")
gs_state <- as.character(cut(coalesce(P$wp, 0.5), c(0, .10, .25, .75, .90, 1), include.lowest = TRUE, labels = GS_STATES))
gs_ok <- is_scrim & has_pos & !is.na(P$epa)
GS_EFF_SEASON <- map_dfr(SS, function(s) {
  S <- H$A[[s]]; f <- fe2(prep_S(S, rep(1, nrow(P))), P$epa)
  off <- setNames(f$off, S$teams); def <- setNames(f$def, S$teams); i <- S$rows[gs_ok[S$rows]]
  x <- tibble(st = gs_state[i], eo = P$epa[i] - def[P$defteam[i]], ed = P$epa[i] - off[P$posteam[i]])
  one <- function(tm, e, side) tibble(st = x$st, tm = tm, e = e) |> group_by(tm, st) |> summarise(n = n(), e = mean(e), .groups = "drop") |>
    group_by(tm) |> mutate(d = e - e[st == "close"]) |> ungroup() |> filter(st != "close") |>
    group_by(st) |> summarise(d = weighted.mean(d, n), n = sum(n), .groups = "drop") |> mutate(side = side)
  bind_rows(one(P$posteam[i], x$eo, "off"), one(P$defteam[i], x$ed, "def")) |> mutate(season = s)
})
GS_SHIFT <- map(SS |> set_names(), function(s) {               # per-play value shifts for season s (constants from the others)
  e <- GS_EFF_SEASON |> filter(season != s) |> group_by(side, st) |> summarise(d = weighted.mean(d, n), .groups = "drop")
  eo <- c(close = 0, setNames(e$d[e$side == "off"], e$st[e$side == "off"])); ed <- c(close = 0, setNames(e$d[e$side == "def"], e$st[e$side == "def"]))
  list(vo = ifelse(gs_ok, -coalesce(eo[gs_state], 0), 0), vd = ifelse(gs_ok, -coalesce(ed[gs_state], 0), 0))
})

# --- blocked kicks: value as the unblocked average of that kick ------------------------------------------
XEPA_BLK <- isTRUE(getOption("xepa_blocks", TRUE))
BLK_SHIFT <- local({
  e <- coalesce(P$epa, 0); pu <- pt == "punt"; xp <- pt == "extra_point" & !is.na(P$extra_point_result)
  b_fg <- fg & P$field_goal_result == "blocked"; b_pu <- pu & z(P$punt_blocked); b_xp <- xp & P$extra_point_result == "blocked"
  pr_td <- pu & z(P$touchdown) & e < -3 & !b_pu
  pbk <- cut(coalesce(P$yardline_100, 60), seq(0, 100, 10))
  map(SS |> set_names(), function(s) {
    other <- seas != as.integer(s); this <- seas == as.integer(s); vo <- numeric(nrow(P))
    k <- other & pu & !b_pu & !pr_td; m_pu <- tapply(e[k], pbk[k], mean)
    k <- other & fg & !b_fg; m_fg <- tapply(e[k], fg_bin[k], mean)
    m_xp <- mean(e[other & xp & !b_xp])
    i <- which(this & b_pu); vo[i] <- coalesce(m_pu[as.character(pbk[i])], mean(m_pu, na.rm = TRUE)) - e[i]
    i <- which(this & b_fg); vo[i] <- coalesce(m_fg[as.character(fg_bin[i])], mean(m_fg, na.rm = TRUE)) - e[i]
    i <- which(this & b_xp); vo[i] <- m_xp - e[i]
    list(vo = vo, vd = ifelse(b_fg, 0, vo))
  })
})

# --- play values and team columns ------------------------------------------------------------------------
bv <- base_vals(FULLCFG); idelta <- int_delta(bv$vo)
source(file.path(PROJ_ROOT, "R", "_third_variant.R"))      # test hook: options(xepa_third_off = list(target, m)); none set → adopted
XEPA_SS <- getOption("xepa_side_shrink", FALSE)
side_n <- function(S) { i <- S$rows; w <- bv$w[i]
  list(o = coalesce(as.vector(tapply(w, factor(P$posteam[i], S$teams), sum)), 0), d = coalesce(as.vector(tapply(w, factor(P$defteam[i], S$teams), sum)), 0)) }
side_shrink <- function(m, S, s) { n <- side_n(S); k <- SIDE_K[[s]]
  m[, "OFF"] <- m[, "OFF"] * n$o / (n$o + k["off"])
  dc <- intersect(c("DEF", "sack", "incd"), colnames(m)); m[, dc] <- m[, dc] * (n$d / (n$d + k["def"]))
  cbind(m[, setdiff(colnames(m), "TOT"), drop = FALSE], TOT = m[, "OFF"] + m[, "DEF"]) }
XCOLS <- if (XEPA_GS) c("OFF", "DEF", "sack", "incd") else c("OFF", "DEF", "sack", "incd", "wp")
xepa_values <- function(rows, s) {
  s <- as.character(s)
  vo <- bv$vo; vd <- int_model_vd(bv$vd, vo, rows, s, idelta)
  a <- third_adj(rows, s); vo <- vo + (if (is.null(THIRD_OFF)) a$off else THIRD_OFF(rows, s)); vd <- vd + a$def
  d <- TEN_SHIFT[[s]]; vo <- vo + d; vd <- vd + d
  if (XEPA_GS) { g <- GS_SHIFT[[s]]; vo <- vo + g$vo; vd <- vd + g$vd }
  if (XEPA_BLK) { b <- BLK_SHIFT[[s]]; vo <- vo + b$vo; vd <- vd + b$vd }
  list(vo = vo, vd = vd)
}
XEPA_OPP_TYPE <- isTRUE(getOption("xepa_opp_type", TRUE))
OPP_TYPE <- case_when(pt == "pass" ~ 1L, pt == "run" ~ 2L, TRUE ~ 3L)
fe_by_type <- function(S, solver) {
  ty <- OPP_TYPE[S$rows]; subs <- map(1:3, \(t) sub_S(S, ty == t))
  po <- factor(P$posteam[S$rows], S$teams); de <- factor(P$defteam[S$rows], S$teams)
  function(v, w) {
    ww <- w[S$rows]; vv <- v[S$rows]; off <- 0; def <- 0
    for (t in 1:3) { k <- ty == t; f <- solver(subs[[t]], v, w); mu <- sum(ww[k] * vv[k]) / sum(ww[k])
      off <- off + as.vector(tapply(ww * k, po, sum, default = 0)) * (mu + f$off)
      def <- def + as.vector(tapply(ww * k, de, sum, default = 0)) * (mu + f$def) }
    off <- off / as.vector(tapply(ww, po, sum, default = 0)); def <- def / as.vector(tapply(ww, de, sum, default = 0))
    lg <- sum(ww * vv) / sum(ww); off[!is.finite(off)] <- lg; def[!is.finite(def)] <- lg   # no plays yet (e.g. 2001 week-1 bye): league average
    list(off = off - mean(off), def = def - mean(def))
  }
}
xepa_cols <- function(S, s, fe_fun = NULL, raw = FALSE, solver = NULL) {
  if (XEPA_OPP_TYPE) {
    if (is.null(solver)) {
      if (!is.null(fe_fun)) stop("xepa_cols: with opponent adjustment by play type, pass solver = function(S, v, w), not fe_fun")
      solver <- \(S, v, w) fe2(prep_S(S, w), v)
    }
    fe_fun <- fe_by_type(S, solver)
  } else if (is.null(fe_fun)) {
    fe_fun <- if (is.null(solver)) { Q <- prep_S(S, bv$w); function(v, w) fe2(Q, v) } else \(v, w) solver(S, v, w)
  }
  x <- xepa_values(S$rows, s); vo <- x$vo; vd <- x$vd
  of <- \(v) fe_fun(v, bv$w)$off; df <- \(v) -fe_fun(v, bv$w)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc))
  if (!XEPA_GS) m <- cbind(m, wp = of(vo * wpb) + df(vd * wpb))
  rownames(m) <- S$teams
  if (!raw && !isFALSE(XEPA_SS)) m <- side_shrink(m, S, s)
  m
}
xepa_rating <- function(M, s) { b <- XEPA_FITS[[as.character(s)]]$b; setNames(as.vector(M[, names(b), drop = FALSE] %*% b), rownames(M)) }

# --- fit (nested LOSO over DEV seasons) ---------------------------------------------------------------------
XEPA_T <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) xepa_cols(S, s, raw = TRUE))))
SIDE_REL <- map_dfr(SS, \(t) { T <- XEPA_T[[t]]; no <- side_n(subsets(t)$odd); ne <- side_n(subsets(t)$even)
  map_dfr(c(off = "OFF", def = "DEF"), \(cn) { tau2 <- cov(T$odd[, cn], T$even[, cn]); nh <- mean(c(no[[substr(cn, 1, 1) |> tolower()]], ne[[substr(cn, 1, 1) |> tolower()]]))
    tibble(season = t, side = tolower(substr(cn, 1, 3)), tau2 = tau2, sig2 = ((var(T$odd[, cn]) + var(T$even[, cn])) / 2 - tau2) * nh, n_half = nh) }) })
SIDE_K <- map(SS |> set_names(), \(s) { x <- SIDE_REL |> filter(season != s) |> group_by(side) |> summarise(K = mean(sig2) / mean(tau2))
  setNames(x$K, x$side) })
if (!isFALSE(XEPA_SS)) {
  XEPA_T <- map(SS |> set_names(), \(s) map2(XEPA_T[[s]], subsets(s), \(m, S) side_shrink(m, S, s)))
  XCOLS <- if (XEPA_SS == "tot") c("TOT", "sack", "incd") else XCOLS
  cli::cli_alert_info("Side shrinkage K (plays, median over folds): offense {round(median(map_dbl(SIDE_K, 'off')))}, defense {round(median(map_dbl(SIDE_K, 'def')))}")
}
XEPA_FITS <- nested(list(x = XEPA_T), \(v) XCOLS)
XEPA_R <- as_AB(XEPA_FITS, list(x = XEPA_T))
if (!XEPA_OPP_TYPE) cli::cli_alert_warning("xEPA: opponent adjustment by play type OFF (pre-2026-12-12 version)")
cli::cli_alert_info("xEPA (canonical) DEV r, view A: {round(mean(score(H, XEPA_R$A, 'A')$r), 4)}; view B: {round(mean(score(H, XEPA_R$B, 'B')$r), 4)}")
cli::cli_alert_info("Weights (median over folds): {paste(XCOLS, round(map_dbl(XCOLS, \\(cn) median(map_dbl(XEPA_FITS, \\(f) f$b[cn]))), 2), sep = '=', collapse = ' ')}")
