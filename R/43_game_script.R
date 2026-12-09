# =============================================================================
# 43_game_script.R
# #8, game script (user theory, 2026-12-08): in blowouts play-calling changes.
#   winning big: offense runs to kill clock (lower EPA by choice); defense
#                mixed (easier vs the run, or prevent), roughly cancels
#   losing big:  offense mixed (one-dimensional vs facing prevent); defense
#                faces runs and resting starters, so looks better
# Within team-season (opponent-adjusted, vs the same team's close-game play)
# the data shows exactly that: winning-big offense −0.068 EPA/play, losing-big
# defense −0.062 allowed, the mixed cells ~0. Both shrink the measured gap
# between the teams.
# States by the offense's win probability at the snap: trail_big < 10%,
# trail 10–25%, close 25–75%, lead 75–90%, lead_big > 90%.
#
# Variants (replace the fitted wp column; offense and defense alike; λ nested):
#   equal     no wp column, no correction (reference)
#   fix_all   game-script correction: every play gets its state's within-team
#             effect added back, per side (vo −= off effect, vd −= def effect),
#             constants from the other DEV seasons
#   fix_big   correction on the two theory cells only (winning-big offense,
#             losing-big defense)
#   wt_half   true importance weights: blowout plays (< 10%, > 90%) count 0.5
#             in the average, values unchanged
#   wt_steps  weights 0.5 blowout, 0.75 lopsided
#   fix_wt    fix_all + wt_half
# Output: data/processed/game_script_dev.parquet, game_script_effects_dev.parquet
# =============================================================================

options(xepa_game_script = FALSE, xepa_blocks = FALSE)                     # built on the 2026-12-08 xEPA (before the game-script decision)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
STATES <- c("trail_big", "trail", "close", "lead", "lead_big")
gst <- as.character(cut(coalesce(P$wp, 0.5), c(0, .10, .25, .75, .90, 1), include.lowest = TRUE, labels = STATES))
okg <- is_scrim & has_pos & !is.na(P$epa)

# --- within-team effects per season ----------------------------------------------------------------------
eff_season <- map_dfr(SS, function(s) {
  S <- H$A[[s]]; f <- fe2(prep_S(S, rep(1, nrow(P))), P$epa)
  off <- setNames(f$off, S$teams); def <- setNames(f$def, S$teams); i <- S$rows[okg[S$rows]]
  x <- tibble(st = gst[i], ot = P$posteam[i], dt = P$defteam[i], eo = P$epa[i] - def[P$defteam[i]], ed = P$epa[i] - off[P$posteam[i]])
  one <- function(tm, e, side) tibble(st = x$st, tm = tm, e = e) |> group_by(tm, st) |> summarise(n = n(), e = mean(e), .groups = "drop") |>
    group_by(tm) |> mutate(d = e - e[st == "close"]) |> ungroup() |> filter(st != "close") |>
    group_by(st) |> summarise(d = weighted.mean(d, n), n = sum(n), .groups = "drop") |> mutate(side = side)
  bind_rows(one(x$ot, x$eo, "off"), one(x$dt, x$ed, "def")) |> mutate(season = s)
})
EFF <- map(SS |> set_names(), function(s) {
  e <- eff_season |> filter(season != s) |> group_by(side, st) |> summarise(d = weighted.mean(d, n), .groups = "drop")
  list(off = c(close = 0, setNames(e$d[e$side == "off"], e$st[e$side == "off"])), def = c(close = 0, setNames(e$d[e$side == "def"], e$st[e$side == "def"])))
})
pooled <- eff_season |> group_by(side, st) |> summarise(sd_over_seasons = sd(d), d = weighted.mean(d, n), plays = sum(n), .groups = "drop")
cli::cli_h2("Within-team game-script effects (opp-adjusted EPA/play vs own close-game play), DEV pooled; state = offense's")
print(pooled |> mutate(across(where(is.double), \(x) round(x, 3))))

shift_of <- function(s, cells = NULL) {
  E <- EFF[[s]]; so <- -E$off[gst]; sd_ <- -E$def[gst]
  if (!is.null(cells)) { so[!gst %in% cells$off] <- 0; sd_[!gst %in% cells$def] <- 0 }
  list(vo = ifelse(okg, coalesce(so, 0), 0), vd = ifelse(okg, coalesce(sd_, 0), 0))
}
cols_g <- function(S, s, fix = FALSE, cells = NULL, wt = NULL, wpcol = FALSE) {
  x <- xepa_values(S$rows, s); vo <- x$vo; vd <- x$vd
  if (fix) { sh <- shift_of(s, cells); vo <- vo + sh$vo; vd <- vd + sh$vd }
  w <- bv$w * if (is.null(wt)) 1 else wt
  Q <- prep_S(S, w); of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc))
  if (wpcol) m <- cbind(m, wp = of(vo * wpb) + df(vd * wpb))
  rownames(m) <- S$teams; m
}
w_half <- ifelse(gst %in% c("trail_big", "lead_big"), 0.5, 1)
w_steps <- case_when(gst %in% c("trail_big", "lead_big") ~ 0.5, gst %in% c("trail", "lead") ~ 0.75, TRUE ~ 1)
VAR <- list(current = list(wpcol = TRUE), equal = list(),
            fix_all = list(fix = TRUE), fix_big = list(fix = TRUE, cells = list(off = "lead_big", def = "lead_big")),
            wt_half = list(wt = w_half), wt_steps = list(wt = w_steps), fix_wt = list(fix = TRUE, wt = w_half))
FV <- imap(VAR, function(a, n) {
  cli::cli_alert_info("building {n}")
  Tn <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) do.call(cols_g, c(list(S = S, s = s), a)))))
  f <- nested(list(x = Tn), \(v) setdiff(colnames(Tn[[1]]$full), "TOT")); list(fits = f, r = as_AB(f, list(x = Tn)))
})
stopifnot(abs(mean(score(H, FV$current$r$A, "A")$r) - mean(score(H, XEPA_R$A, "A")$r)) < 1e-6)
res <- bind_rows(imap_dfr(FV[-(1:2)], \(f, n) cmp(f$r, FV$current$r, n, "current xEPA")),
                 imap_dfr(FV[-(1:2)], \(f, n) cmp(f$r, FV$equal$r, n, "equal")),
                 cmp(FV$fix_all$r, rb$nfelo, "fix_all", "wepa_adj"),
                 cmp(with_qb(FV$fix_all$r), with_qb(FV$current$r), "fix_all + QB", "current + QB"))
cli::cli_h1("#8 game script, DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
ps <- \(x) score(H, x, "A")$r
cat("Seasons beating current:", paste(names(FV)[-(1:2)], map_int(FV[-(1:2)], \(f) sum(ps(f$r$A) > ps(FV$current$r$A))), collapse = "; "), "(of 15)\n")
# view B with a paired bootstrap CI (games 1-8 -> 9-12)
cB <- function(a, b) { x <- compare(H, FV[[a]]$r$A, FV[[a]]$r$B, FV[[b]]$r$A, FV[[b]]$r$B); x }
cat("View B columns available:", paste(grep("B", names(res), value = TRUE), collapse = ", "), "\n")
# size of the correction at team level (points per game, net), and its link to team quality
sz <- map_dfr(SS, function(s) { S <- H$A[[s]]; i <- S$rows; sh <- shift_of(s)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct)
  tibble(net = as.vector((tapply(sh$vo[i], factor(P$posteam[i], S$teams), sum) - tapply(sh$vd[i], factor(P$defteam[i], S$teams), sum)) / ng),
         rating = XEPA_R$A[[s]][S$teams]) })
cat(sprintf("Correction per team (net, points per game): sd %.2f, range [%.2f, %.2f]; cor with xEPA rating %.2f\n", sd(sz$net), min(sz$net), max(sz$net), cor(sz$net, sz$rating)))
write_parquet(pooled, file.path(PROJ_ROOT, "data", "processed", "game_script_effects_dev.parquet"))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "game_script_dev.parquet"))
cli::cli_alert_success("Wrote game_script_dev.parquet, game_script_effects_dev.parquet")
