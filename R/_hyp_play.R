# =============================================================================
# _hyp_play.R
# Play-level hypothesis registry for the harness (R/_harness.R).
#
# Each entry: id, family, source, desc, seasons, fn(X, base) → h
#   X    = hyp_features(P): named list of per-play vectors
#   base = list(v_off, v_def): per-play values of the base rating
#          (plain EPA, or nfelo-weighted EPA)
#   h    = list(v_off, v_def, w_off, w_def, ridge, noadj)  (see harness)
#          or list(custom = function(H, view, seasons) → named list of ratings)
#
# Kinds of modification:
#   value scale  — multiply a play's value by k (nfelo style; k = 0 removes its value
#                  but keeps the play in the average)
#   reg. weight  — weight in the opponent-adjusted mean (k = 0 removes the play)
#
# Sources are concept-level attributions to public work, "own" = ours.
# =============================================================================

hyp_features <- function(P) {
  n0 <- function(x) coalesce(as.numeric(x), 0)
  ph <- P$phase
  wk_max <- tapply(P$week[P$inA], P$season[P$inA], max)
  list(
    epa = P$epa, season = P$season, week = P$week,
    wk_from_end = pmax(as.vector(wk_max[as.character(P$season)]) - P$week, 0),
    pass = ph == "pass", rush = ph == "rush", st = ph == "special_teams", other = ph == "other",
    scrim = ph %in% c("pass", "rush"),
    down = n0(P$down), ytg = n0(P$ydstogo), yl = coalesce(P$yardline_100, 50),
    wp = coalesce(P$wp, .5), vwp = coalesce(P$vegas_wp, P$wp, .5),
    sd = n0(P$score_differential), qtr = n0(P$qtr), hsr = coalesce(P$half_seconds_remaining, 900),
    sack = n0(P$sack) == 1, int = n0(P$interception) == 1, flost = n0(P$fumble_lost) == 1,
    fum = n0(P$fumble) == 1, inc = n0(P$incomplete_pass) == 1, comp = n0(P$complete_pass) == 1,
    scramble = n0(P$qb_scramble) == 1, kneel = n0(P$qb_kneel) == 1 | n0(P$is_kneel) == 1,
    spike = n0(P$qb_spike) == 1, shotgun = n0(P$shotgun) == 1, nohuddle = n0(P$no_huddle) == 1,
    air = P$air_yards, air_epa = P$air_epa, yac_epa = P$yac_epa, xyac_epa = P$xyac_epa,
    cpoe = P$cpoe, success = n0(P$success), wpa = n0(P$wpa), firstd = n0(P$first_down),
    yards = n0(P$yards_gained), td = n0(P$touchdown) == 1, qb_hit = n0(P$qb_hit) == 1,
    tfl = n0(P$tackled_for_loss) == 1, gtg = n0(P$goal_to_go) == 1,
    fg = P$play_type == "field_goal", punt = P$play_type == "punt",
    ko = P$play_type == "kickoff", xp = P$play_type == "extra_point",
    xpass = P$xpass, ep = n0(P$ep),
    game_id = P$game_id, drive = P$fixed_drive, drive_res = P$fixed_drive_result,
    posteam = P$posteam, defteam = P$defteam, play_id = P$play_id
  )
}

HYP <- list()
reg <- function(id, family, source, desc, fn, seasons = DEV_SEASONS) {
  stopifnot(!id %in% names(HYP))
  HYP[[id]] <<- list(id = id, family = family, source = source, desc = desc, fn = fn, seasons = seasons)
}
S06 <- 2006:2015        # air yards / CPOE / xYAC available

vscale <- function(base, m_off, k_off, m_def = m_off, k_def = k_off) {
  list(v_off = base$v_off * ifelse(m_off, k_off, 1), v_def = base$v_def * ifelse(m_def, k_def, 1))
}
wonly <- function(base, w_off, w_def = w_off) list(v_off = base$v_off, v_def = base$v_def, w_off = w_off, w_def = w_def)

# --- 1. Situational masks × multipliers -----------------------------------------
MASKS <- list(
  late_down   = list(\(X) X$down >= 3,                      "3rd/4th down", "FO, Baldwin; own component test"),
  third_down  = list(\(X) X$down == 3,                      "3rd down", "FO; nfelo"),
  fourth_down = list(\(X) X$down == 4 & X$scrim,            "4th-down scrimmage plays", "own (aggressiveness)"),
  first_down  = list(\(X) X$down == 1,                      "1st down", "Baldwin (early downs)"),
  second_down = list(\(X) X$down == 2,                      "2nd down", "nfelo (n2d)"),
  third_long  = list(\(X) X$down == 3 & X$ytg >= 7,         "3rd and 7+", "FO (passing downs)"),
  third_short = list(\(X) X$down == 3 & X$ytg <= 2,         "3rd and ≤2", "own"),
  pass_down   = list(\(X) (X$down == 2 & X$ytg >= 8) | (X$down >= 3 & X$ytg >= 5), "passing downs (SP+ def.)", "Connelly (SP+ standard/passing downs)"),
  red_zone    = list(\(X) X$yl <= 20,                       "red zone", "FO; Connelly (finishing drives)"),
  inside10    = list(\(X) X$yl <= 10,                       "inside the 10", "own"),
  goal_to_go  = list(\(X) X$gtg,                            "goal-to-go", "nfelo (goal line)"),
  own_deep    = list(\(X) X$yl >= 80,                       "own 20 and back", "own"),
  midfield    = list(\(X) X$yl > 20 & X$yl < 80,            "between the 20s", "own"),
  q4          = list(\(X) X$qtr >= 4,                       "4th quarter + OT", "Burke (game state)"),
  q1          = list(\(X) X$qtr == 1,                       "1st quarter (scripted)", "own (opening scripts)"),
  two_minute  = list(\(X) X$hsr <= 120,                     "last 2 min of half", "FO; Burke"),
  leading     = list(\(X) X$sd > 0,                         "offense leading", "Burke (protecting leads)"),
  trailing    = list(\(X) X$sd < 0,                         "offense trailing", "Burke"),
  lead_big    = list(\(X) X$sd >= 14,                       "offense leading by 14+", "Baldwin; FO"),
  trail_big   = list(\(X) X$sd <= -14,                      "offense trailing by 14+", "Baldwin; FO"),
  close_game  = list(\(X) abs(X$sd) <= 8,                   "one-score game", "own"),
  pass_play   = list(\(X) X$pass,                           "dropbacks", "Burke; Baldwin (passing more predictive)"),
  rush_play   = list(\(X) X$rush,                           "designed runs", "Burke; Eager (rushing unstable)"),
  st_play     = list(\(X) X$st,                             "special teams plays", "FO (ST in DVOA)"),
  penalty     = list(\(X) X$other,                          "no-play penalties", "FO (penalties in DVOA); Burke"),
  sacks       = list(\(X) X$sack,                           "sacks", "Burke (sacks QB-driven); Cole"),
  ints        = list(\(X) X$int,                            "interceptions", "Burke; FO (INT regression)"),
  fum_lost    = list(\(X) X$flost,                          "lost fumbles", "Burke; FO (fumble luck)"),
  any_fumble  = list(\(X) X$fum,                            "all fumbles", "FO (fumbles, not recoveries)"),
  scrambles   = list(\(X) X$scramble,                       "QB scrambles", "nfelo (qb rush)"),
  explosive   = list(\(X) X$epa > 2 & X$scrim,              "explosive (EPA>2) scrimmage", "Hermsmeyer (explosives random)"),
  big_neg     = list(\(X) X$epa < -2 & X$scrim,             "disaster (EPA<−2) scrimmage", "own"),
  incomplete  = list(\(X) X$inc,                            "incompletions", "nfelo (inc depth)"),
  completions = list(\(X) X$comp,                           "completions", "own"),
  shotgun     = list(\(X) X$shotgun & X$scrim,              "shotgun snaps", "Syed (formation)"),
  under_ctr   = list(\(X) !X$shotgun & X$scrim,             "under-center snaps", "Syed (formation)"),
  no_huddle   = list(\(X) X$nohuddle & X$scrim,             "no-huddle", "Syed; own"),
  qb_hits     = list(\(X) X$qb_hit,                         "QB hit plays", "Riske/PFF (pressure)"),
  tfl         = list(\(X) X$tfl,                            "tackles for loss", "Connelly (havoc)"),
  havoc       = list(\(X) X$sack | X$int | X$fum | X$tfl,   "havoc plays", "Connelly (havoc rate)"),
  short_yd_run= list(\(X) X$rush & X$ytg <= 2,              "short-yardage runs", "own"),
  early_season= list(\(X) X$week <= 4,                      "weeks 1-4", "FO (weighted DVOA)"),
  first_downs = list(\(X) X$firstd == 1 & X$scrim,          "plays gaining a 1st down", "Burke (series success)"),
  touchdowns  = list(\(X) X$td & X$scrim,                   "TD plays", "own"),
  fg_att      = list(\(X) X$fg,                             "field goal attempts", "nfelo (d_fg)")
)
for (mn in names(MASKS)) local({
  mfun <- MASKS[[mn]][[1]]; md <- MASKS[[mn]][[2]]; src <- MASKS[[mn]][[3]]
  for (k in c(0, .5, .75, 1.25, 1.5, 2)) local({ kk <- k
    reg(sprintf("mask_%s_v%s", mn, kk), "situational value scale", src,
        sprintf("%s: value ×%s (off & def)", md, kk), \(X, b) { m <- mfun(X); vscale(b, m, kk) }) })
  for (k in c(.5, 1.5)) local({ kk <- k
    reg(sprintf("mask_%s_off%s", mn, kk), "situational value scale", src,
        sprintf("%s: offense value ×%s", md, kk), \(X, b) { m <- mfun(X); vscale(b, m, kk, m, 1) })
    reg(sprintf("mask_%s_def%s", mn, kk), "situational value scale", src,
        sprintf("%s: defense value ×%s", md, kk), \(X, b) { m <- mfun(X); vscale(b, m, 1, m, kk) }) })
  for (k in c(0, .5, 2)) local({ kk <- k
    reg(sprintf("mask_%s_w%s", mn, kk), "situational regression weight", src,
        sprintf("%s: regression weight %s", md, kk), \(X, b) { m <- mfun(X); wonly(b, ifelse(m, kk, 1)) }) })
})

# --- 2. Game state / garbage time ------------------------------------------------
for (a in c(.02, .05, .10, .15, .20)) local({ aa <- a
  reg(sprintf("wp_filter_%s", aa), "garbage time", "Baldwin/rbsdm (WP 10-90 filter)",
      sprintf("drop plays with wp outside [%s, %s]", aa, 1 - aa), \(X, b) wonly(b, as.numeric(X$wp >= aa & X$wp <= 1 - aa)))
  reg(sprintf("vwp_filter_%s", aa), "garbage time", "Baldwin/rbsdm; nflfastR vegas_wp",
      sprintf("drop plays with vegas_wp outside [%s, %s]", aa, 1 - aa), \(X, b) wonly(b, as.numeric(X$vwp >= aa & X$vwp <= 1 - aa)))
  reg(sprintf("wp_filter_q4_%s", aa), "garbage time", "FO; Baldwin",
      sprintf("drop 4th-quarter plays with wp outside [%s, %s]", aa, 1 - aa),
      \(X, b) wonly(b, as.numeric(X$qtr < 4 | (X$wp >= aa & X$wp <= 1 - aa))))
})
for (k in c(.25, .5, .75, 1)) local({ kk <- k
  reg(sprintf("wp_soft_w%s", kk), "garbage time", "nfelo (wp_scale); own",
      sprintf("regression weight 1 − %s·|2wp−1|", kk), \(X, b) wonly(b, 1 - kk * abs(2 * X$wp - 1)))
  reg(sprintf("wp_soft_v%s", kk), "garbage time", "nfelo (wp_scale)",
      sprintf("value × (1 − %s·|2wp−1|)", kk), \(X, b) { f <- 1 - kk * abs(2 * X$wp - 1); list(v_off = b$v_off * f, v_def = b$v_def * f) })
})
for (s in c(7, 14, 21, 28, 42)) local({ ss <- s
  reg(sprintf("sd_exp_w%s", ss), "garbage time", "own (log: score-diff continuous weighting)",
      sprintf("regression weight exp(−|score diff|/%s)", ss), \(X, b) wonly(b, exp(-abs(X$sd) / ss)))
})
for (t in c(14, 17, 21, 24, 28)) local({ tt <- t
  reg(sprintf("sd_cut_q4_%s", tt), "garbage time", "FO; own (log: garbage time 28)",
      sprintf("drop 4th-quarter plays with |score diff| > %s", tt), \(X, b) wonly(b, as.numeric(X$qtr < 4 | abs(X$sd) <= tt)))
})

# --- 3. Off/def balance and unit weights ----------------------------------------
for (ds in c(.5, .6, .7, .8, .9, 1.1, 1.25)) local({ d <- ds
  reg(sprintf("def_scale_%s", d), "unit balance", "nfelo (d_adj ×0.8); step 3 fit",
      sprintf("rating = off − %s·def", d), \(X, b) c(b, list(def_scale = d)))
})

# --- 4. Value transforms -----------------------------------------------------------
for (c in c(1.5, 2, 3, 4, 6)) local({ cc <- c
  reg(sprintf("cap_%s", cc), "value transform", "own; nfelo (±10 cap)",
      sprintf("winsorize values at ±%s", cc), \(X, b) list(v_off = pmin(pmax(b$v_off, -cc), cc), v_def = pmin(pmax(b$v_def, -cc), cc)))
})
for (lo in c(-2, -3, -4)) for (hi in c(2, 3, 4)) local({ l <- lo; h <- hi
  if (l != -h) reg(sprintf("cap_asym_%s_%s", l, h), "value transform", "own",
      sprintf("clip values to [%s, %s]", l, h), \(X, b) list(v_off = pmin(pmax(b$v_off, l), h), v_def = pmin(pmax(b$v_def, l), h)))
})
for (p in c(.5, .75, 1.25)) local({ pp <- p
  reg(sprintf("power_%s", pp), "value transform", "own (robust estimator)",
      sprintf("sign(v)·|v|^%s", pp), \(X, b) list(v_off = sign(b$v_off) * abs(b$v_off)^pp, v_def = sign(b$v_def) * abs(b$v_def)^pp))
})
reg("rank_epa", "value transform", "own (rank-based)", "within-season rank of play value (scaled)",
    \(X, b) { r <- ave(b$v_off, X$season, FUN = \(x) (rank(x) / length(x)) - .5)
              rd <- ave(b$v_def, X$season, FUN = \(x) (rank(x) / length(x)) - .5); list(v_off = r, v_def = rd) })
for (a in c(0, .25, .5, .75)) local({ aa <- a
  reg(sprintf("success_blend_%s", aa), "efficiency vs explosiveness", "Connelly (success rate); FO",
      sprintf("value = %s·EPA + %s·(success − .45)·2.5", aa, 1 - aa),
      \(X, b) { sr <- (X$success - .45) * 2.5
                list(v_off = aa * b$v_off + (1 - aa) * sr, v_def = aa * b$v_def + (1 - aa) * sr) })
})
reg("isoppp", "efficiency vs explosiveness", "Connelly (IsoPPP)",
    "value = EPA on successful plays only (others 0)", \(X, b) vscale(b, X$success == 0, 0))
for (a in c(.1, .25, .5)) local({ aa <- a
  reg(sprintf("wpa_blend_%s", aa), "alternate value", "Burke (WPA)",
      sprintf("value = EPA + %s·WPA·20", aa), \(X, b) list(v_off = b$v_off + aa * 20 * X$wpa, v_def = b$v_def + aa * 20 * X$wpa))
})
for (a in c(.25, .5, 1)) local({ aa <- a
  reg(sprintf("firstdown_blend_%s", aa), "alternate value", "Burke (series success); FO",
      sprintf("value = EPA + %s·(1st down − .3)", aa),
      \(X, b) { f <- ifelse(X$scrim, X$firstd - .3, 0); list(v_off = b$v_off + aa * f, v_def = b$v_def + aa * f) })
})
reg("anya_yards", "alternate value", "Burke (ANY/A)",
    "value = yards + 20·TD − 45·INT on scrimmage plays (÷10); ST/penalty plays dropped",
    \(X, b) { v <- (X$yards + 20 * X$td - 45 * X$int) / 10; w <- as.numeric(X$scrim); list(v_off = v, v_def = v, w_off = w, w_def = w) })
reg("yards_only", "alternate value", "own (yards per play)", "value = yards gained ÷10, scrimmage only",
    \(X, b) { v <- X$yards / 10; w <- as.numeric(X$scrim); list(v_off = v, v_def = v, w_off = w, w_def = w) })

# --- 5. Turnover handling ------------------------------------------------------------
reg("int_as_incomplete", "turnovers", "Burke; FO (INT luck)",
    "INT value = season mean incompletion value",
    \(X, b) { mi <- ave(ifelse(X$inc, b$v_off, NA), X$season, FUN = \(x) mean(x, na.rm = TRUE))
              list(v_off = ifelse(X$int, mi, b$v_off), v_def = ifelse(X$int, mi, b$v_def)) })
reg("fumble_expected", "turnovers", "FO (fumble recovery luck); own log",
    "all fumbles get half the lost-fumble cost: lost ×.5, recovered += mean lost cost ×.5",
    \(X, b) { cost <- ave(ifelse(X$flost & X$scrim, b$v_off, NA), X$season, FUN = \(x) mean(x, na.rm = TRUE)) -
                      ave(ifelse(X$scrim & !X$fum, b$v_off, NA), X$season, FUN = \(x) mean(x, na.rm = TRUE))
              adj <- ifelse(X$fum & X$scrim, ifelse(X$flost, -.5 * cost, .5 * cost), 0)
              list(v_off = b$v_off + adj, v_def = b$v_def + adj) })

# --- 6. Passing decomposition (2006+) --------------------------------------------------
for (k in c(0, .25, .5, .75)) local({ kk <- k
  reg(sprintf("air_yac_%s", kk), "passing decomposition", "Hermsmeyer (air yards stable, YAC noisy)",
      sprintf("pass value = air_epa + %s·yac_epa", kk),
      \(X, b) { ok <- X$pass & !is.na(X$air_epa) & !X$sack & !X$int
                v <- ifelse(ok, X$air_epa + kk * coalesce(X$yac_epa, 0), X$epa)
                f_off <- b$v_off / ifelse(X$epa == 0, 1, X$epa); f_def <- b$v_def / ifelse(X$epa == 0, 1, X$epa)
                list(v_off = ifelse(ok, v * ifelse(X$epa == 0, 1, f_off), b$v_off),
                     v_def = ifelse(ok, v * ifelse(X$epa == 0, 1, f_def), b$v_def)) }, seasons = S06)
})
reg("xyac_replace", "passing decomposition", "nflfastR xYAC; Baldwin",
    "completions: value = air_epa + xyac_epa (expected YAC)",
    \(X, b) { ok <- X$comp & !is.na(X$xyac_epa) & !is.na(X$air_epa)
              list(v_off = ifelse(ok, X$air_epa + X$xyac_epa, b$v_off), v_def = ifelse(ok, X$air_epa + X$xyac_epa, b$v_def)) },
    seasons = S06)
for (l in c(.5, 1, 2)) local({ ll <- l
  reg(sprintf("cpoe_add_%s", ll), "passing decomposition", "Baldwin (CPOE + EPA composite)",
      sprintf("pass value += %s·CPOE/100", ll),
      \(X, b) { a <- ifelse(X$pass & !is.na(X$cpoe), ll * X$cpoe / 100, 0); list(v_off = b$v_off + a, v_def = b$v_def + a) },
      seasons = S06)
})
for (k in c(.5, 1.5)) local({ kk <- k
  reg(sprintf("deep_pass_v%s", kk), "passing decomposition", "Hermsmeyer; own",
      sprintf("air yards ≥ 20 attempts: value ×%s", kk), \(X, b) vscale(b, X$pass & coalesce(X$air, 0) >= 20, kk), seasons = S06)
  reg(sprintf("behind_los_v%s", kk), "passing decomposition", "own (screens)",
      sprintf("air yards ≤ 0 attempts: value ×%s", kk), \(X, b) vscale(b, X$pass & !is.na(X$air) & X$air <= 0, kk), seasons = S06)
})

# --- 7. Recency and weighting of games ----------------------------------------------------
for (d in c(.99, .98, .97, .95, .93, .9, .85)) local({ dd <- d
  reg(sprintf("recency_%s", dd), "recency", "FO (weighted DVOA); 538/nfelo (Elo updates)",
      sprintf("regression weight %s^(weeks before last train week)", dd), \(X, b) wonly(b, dd^X$wk_from_end))
})
reg("game_equal", "game weighting", "own (each game equal)",
    "regression weight 1 / plays in game (each game counts equally)",
    \(X, b) { n <- ave(X$epa, X$game_id, FUN = length); wonly(b, 1 / n * mean(n)) })

# --- 8. Opponent adjustment structure -------------------------------------------------------
reg("no_opp_adj", "opponent adjustment", "rbsdm (raw EPA/play)", "plain means, no opponent adjustment",
    \(X, b) c(b, list(noadj = TRUE)))
for (l in c(100, 250, 500, 1000, 2000, 4000)) local({ ll <- l
  reg(sprintf("ridge_%s", ll), "opponent adjustment", "own; SP+/FEI-style shrinkage",
      sprintf("ridge on team effects, λ = %s plays", ll), \(X, b) c(b, list(ridge = ll)))
})

# --- 9. Drive-level values -----------------------------------------------------------------------
drive_val <- function(X, kind) {
  key <- paste(X$game_id, X$drive)
  first <- X$scrim & !is.na(X$drive)
  first[first] <- !duplicated(key[first])          # first scrimmage play of each drive
  pts <- c(Touchdown = 7, `Field goal` = 3, Safety = -2, `Opp touchdown` = -7)[X$drive_res]
  pts[is.na(pts)] <- 0
  v <- if (kind == "epa") ave(ifelse(X$scrim, X$epa, 0), key, FUN = sum) else pts - X$ep
  list(v = v, w = as.numeric(first))
}
reg("drive_epa", "drive level", "Fremeau (FEI, drive efficiency)", "one obs per drive: summed scrimmage EPA",
    \(X, b) { d <- drive_val(X, "epa"); list(v_off = d$v, v_def = d$v, w_off = d$w, w_def = d$w) })
reg("drive_pts_over_ep", "drive level", "Fremeau (FEI); Connelly (finishing drives)",
    "one obs per drive: drive points − EP at drive start",
    \(X, b) { d <- drive_val(X, "pts"); list(v_off = d$v, v_def = d$v, w_off = d$w, w_def = d$w) })

# --- 10. Separate pass / rush opponent adjustment ---------------------------------------------
reg("split_pass_rush_adj", "opponent adjustment", "FO (pass/rush DVOA); own",
    "opp-adjust pass and rush plays separately, combine by league play share",
    \(X, b) list(custom = function(H, view, seasons) {
      sh <- mean(X$pass[X$scrim])
      rp <- rate(H, list(v_off = b$v_off, v_def = b$v_def, w_off = as.numeric(X$pass), w_def = as.numeric(X$pass)), view, seasons)
      rr <- rate(H, list(v_off = b$v_off, v_def = b$v_def, w_off = as.numeric(X$rush), w_def = as.numeric(X$rush)), view, seasons)
      ro <- rate(H, list(v_off = b$v_off, v_def = b$v_def, w_off = as.numeric(!X$scrim), w_def = as.numeric(!X$scrim)), view, seasons)
      n_s <- mean(!X$scrim)
      map2(map2(rp, rr, \(p, r) (1 - n_s) * (sh * p$rating + (1 - sh) * r$rating)), ro, \(x, o) x + n_s * o$rating)
    }))
