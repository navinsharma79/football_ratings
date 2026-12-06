# =============================================================================
# _harness.R
# Fast scoring harness for rating hypotheses on DEV (2001-2015).
#
# A hypothesis maps the play table to per-play values and regression weights:
#   list(v_off, v_def, w_off, w_def)   (w = NULL → unweighted; w = 0 drops a play)
# Ratings per season = two-way FE opponent adjustment (is_home + posteam +
# defteam), weighted least squares on sparse designs:
#   rating = posteam FE(v_off) − defteam FE(v_def)   (centered)
# This is the 10_wepa_refit.R model; with v = epa and w = NULL it reproduces
# plain_adj (r = 0.4752).
#
# Two views (each its own train plays and target):
#   A  the agreed task: train = all but each team's last 4 games (game-based),
#      target = mean point margin in the last 4 games
#   B  replication: train = games 1-8 for both teams, target = mean margin in
#      games 9-12 (all before A's holdout). Used to check that a gain on A
#      isn't noise; not a separate claim.
#
# Metric (H_METRIC, default "game" since 2026-12-06):
#   game  per target game: r(R_home − R_away, home margin), within season,
#         averaged over seasons. Target games: A = every game outside the train
#         set (a holdout game for either team); B = games 9-12 for both teams.
#         Neutral-site games are oriented home/away as listed (HFA ignored in
#         the scale-free r; the stage-2 calibration fits it).
#   team  (the original metric) r(team rating, mean margin in target games).
# Game-level predictions that are not a team-rating difference (per-game
# features) are passed as vectors aligned with S$g and marked game_pred().
# Comparisons: paired stratified bootstrap (games — or teams under the team
# metric — resampled within season, fixed indices shared by every
# hypothesis), 1000 reps. Game resampling ignores that a team appears in
# several target games, so CIs are somewhat narrow.
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow); library(Matrix); library(cli) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
source(file.path(PROJ_ROOT, "R", "_wepa.R"))

H_N_BOOT <- 1000L

# Split: DEV by default; VAL only with RUN_VAL=1 (one-way door). TEST is never reachable here.
H_SPLIT <- Sys.getenv("H_SPLIT", "DEV")
stopifnot(H_SPLIT %in% c("DEV", "VAL"))
if (H_SPLIT == "VAL" && Sys.getenv("RUN_VAL") != "1") stop("H_SPLIT=VAL requires RUN_VAL=1")
H_SEASONS <- if (H_SPLIT == "VAL") VAL_SEASONS else DEV_SEASONS
H_METRIC  <- Sys.getenv("H_METRIC", "game")
stopifnot(H_METRIC %in% c("game", "team"))
H_CACHE   <- file.path(PROJ_ROOT, "data", "processed", if (H_SPLIT == "VAL") "val_plays.parquet" else "dev_plays.parquet")

harness_load <- function() {
  P <- read_parquet(H_CACHE)
  sched <- read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
    filter(game_type == "REG", season %in% H_SEASONS)
  lab <- label_games(sched, P |> distinct(game_id, game_date))
  TG  <- lab$team_games

  # view B games: game_num ≤ 8 for both teams
  gB <- TG |> group_by(game_id) |> filter(all(game_num <= 8)) |> ungroup() |> distinct(game_id) |> pull()
  yA <- TG |> filter(is_holdout) |> group_by(season, team) |> summarise(y = mean(margin), .groups = "drop")
  yB <- TG |> filter(game_num >= 9, game_num <= 12, !is_holdout) |>
    group_by(season, team) |> summarise(y = mean(margin), .groups = "drop")

  # target games (home perspective)
  gtab <- sched |> filter(!is.na(result)) |>
    transmute(season, game_id, home_team, away_team, margin = result, neutral = location == "Neutral")
  gA <- setdiff(gtab$game_id, lab$train_game_ids)
  gBt <- TG |> group_by(game_id) |> filter(all(game_num >= 9 & game_num <= 12 & !is_holdout)) |> ungroup() |> distinct(game_id) |> pull()

  P <- P |> mutate(is_home = as.integer(posteam == home_team),
                   inA = game_id %in% lab$train_game_ids, inB = game_id %in% gB)

  build_view <- function(flag, ytab, gids) {
    set.seed(42)
    map(H_SEASONS, function(s) {
      rows  <- which(P$season == s & P[[flag]])
      teams <- sort(unique(c(P$posteam[rows], P$defteam[rows])))
      pos <- factor(P$posteam[rows], levels = teams); def <- factor(P$defteam[rows], levels = teams)
      nt <- length(teams); n <- length(rows)
      D <- sparseMatrix(i = c(seq_len(n), seq_len(n), seq_len(n)),
                        j = c(rep(1L, n), 1L + as.integer(pos), 1L + nt + as.integer(def)),
                        x = c(P$is_home[rows], rep(1, 2 * n)), dims = c(n, 1 + 2 * nt))
      D <- D[, -(2 + nt)]                     # drop first def dummy (identification)
      y <- ytab$y[ytab$season == s][match(teams, ytab$team[ytab$season == s])]
      ok <- !is.na(y)
      g <- gtab |> filter(season == s, game_id %in% gids) |> arrange(game_id) |>
        mutate(hi = match(home_team, teams), ai = match(away_team, teams))
      stopifnot(!anyNA(g$hi), !anyNA(g$ai))
      list(season = s, rows = rows, teams = teams, nt = nt, D = D, DtD = crossprod(D),
           y = y, ok = ok,
           boot = matrix(sample(which(ok), H_N_BOOT * sum(ok), replace = TRUE), H_N_BOOT),
           g = g, gboot = matrix(sample(nrow(g), H_N_BOOT * nrow(g), replace = TRUE), H_N_BOOT))
    }) |> set_names(H_SEASONS)
  }
  H <- list(P = P, TG = TG, A = build_view("inA", yA, gA), B = build_view("inB", yB, gBt))
  cli::cli_alert_success("Harness ({H_SPLIT}, metric {H_METRIC}): {nrow(P)} plays, {length(H_SEASONS)} seasons, target games A {sum(map_int(H$A, function(S) nrow(S$g)))} / B {sum(map_int(H$B, function(S) nrow(S$g)))}")
  H
}

# Opp-adjusted FE for one season: returns list(off, def) centered, per team
fe_season <- function(S, v, w, ridge = 0, noadj = FALSE) {
  vv <- v[S$rows]
  nt <- S$nt
  if (noadj) {                     # plain (weighted) means, no opponent adjustment
    ww <- if (is.null(w)) rep(1, length(vv)) else w[S$rows]
    Dp <- S$D[, 2:(nt + 1)]
    Dd <- cbind(1 - rowSums(S$D[, (nt + 2):(2 * nt)]), S$D[, (nt + 2):(2 * nt)])
    off <- as.vector(crossprod(Dp, ww * vv) / crossprod(Dp, ww))
    def <- as.vector(crossprod(Dd, ww * vv) / crossprod(Dd, ww))
    return(list(off = off - mean(off), def = def - mean(def)))
  }
  if (is.null(w)) { A <- S$DtD; b <- crossprod(S$D, vv) }
  else { ww <- w[S$rows]; Dw <- S$D * ww; A <- crossprod(S$D, Dw); b <- crossprod(Dw, vv) }
  if (ridge > 0) {                 # shrink team effects toward the mean (not home, not intercept)
    # pos FE carry the intercept: shrink deviations by adding an unpenalized mean column
    X <- cbind(S$D, 1); A <- crossprod(X, if (is.null(w)) X else X * w[S$rows])
    A <- A + Diagonal(ncol(A), c(0, rep(ridge, nt), rep(ridge, nt - 1), 0))
    b <- crossprod(if (is.null(w)) X else X * w[S$rows], vv)
  }
  co <- as.vector(solve(A, b))
  off <- co[2:(nt + 1)]
  def <- c(0, co[(nt + 2):(2 * nt)])
  list(off = off - mean(off), def = def - mean(def))
}

#' Ratings for every season of a view. h = list(v_off, v_def, w_off, w_def).
#' Returns list per season: off, def, rating (= off − def_scale·def), teams.
rate <- function(H, h, view = "A", seasons = H_SEASONS, def_scale = 1) {
  V <- H[[view]][as.character(seasons)]
  v_def <- h$v_def %||% h$v_off
  w_def <- if ("w_def" %in% names(h)) h$w_def else h$w_off
  rg <- h$ridge %||% 0; na <- h$noadj %||% FALSE
  map(V, function(S) {
    fo <- fe_season(S, h$v_off, h$w_off, rg, na)
    o <- fo$off
    d <- if (identical(v_def, h$v_off) && identical(w_def, h$w_off)) fo$def
         else fe_season(S, v_def, w_def, rg, na)$def
    list(off = o, def = d, rating = o - def_scale * d, teams = S$teams)
  })
}

# Row-wise bootstrap correlations: x, y are full vectors, idx a reps × n index matrix
boot_cor_xy <- function(x, y, idx) {
  X <- matrix(x[idx], nrow(idx)); Y <- matrix(y[idx], nrow(idx))
  X <- X - rowMeans(X); Y <- Y - rowMeans(Y)
  rowSums(X * Y) / sqrt(rowSums(X^2) * rowSums(Y^2))
}
boot_cor <- function(r, S) boot_cor_xy(r, S$y, S$boot)

#' Mark a per-season vector as game-level predictions (aligned with S$g rows)
game_pred <- function(x) structure(x, level = "game")
is_game_pred <- function(x) identical(attr(x, "level"), "game")
#' Game-level prediction from a team rating vector: R_home − R_away
game_diff <- function(r, S) as.vector(r[S$g$hi] - r[S$g$ai])

#' Score a list of per-season vectors (named by season) on a view: team rating
#' vectors (aligned with S$teams) or game_pred() vectors (aligned with S$g).
#' Returns list(r = per-season r, boot = H_N_BOOT × seasons matrix)
score <- function(H, ratings, view = "A", metric = H_METRIC) {
  ss <- names(ratings)
  V  <- H[[view]][ss]
  if (metric == "game" || any(map_lgl(ratings, is_game_pred))) {
    x <- map2(ratings, V, \(x, S) if (is_game_pred(x)) as.vector(x) else game_diff(x, S))
    r <- map2_dbl(x, V, \(x, S) cor(x, S$g$margin))
    b <- map2(x, V, \(x, S) boot_cor_xy(x, S$g$margin, S$gboot)) |> do.call(what = cbind)
  } else {
    r <- map2_dbl(ratings, V, \(x, S) cor(x[S$ok], S$y[S$ok]))
    b <- map2(ratings, V, \(x, S) boot_cor(x, S)) |> do.call(what = cbind)
  }
  list(r = setNames(r, ss), boot = b)
}

#' Stage 2: points. LOSO fit of margin ~ b·x + h·home (not neutral), x = the
#' game prediction; returns per-season RMSE and MAE in points, and the fits.
calibrate <- function(H, ratings, view = "A") {
  ss <- names(ratings)
  d <- imap_dfr(ratings, \(x, s) { S <- H[[view]][[s]]
    tibble(season = s, x = if (is_game_pred(x)) as.vector(x) else game_diff(x, S),
           home = as.numeric(!S$g$neutral), margin = S$g$margin) })
  map_dfr(ss, function(s) {
    tr <- d |> filter(season != s); te <- d |> filter(season == s)
    cf <- lm.fit(cbind(tr$x, tr$home), tr$margin)$coefficients
    e <- te$margin - cbind(te$x, te$home) %*% cf
    tibble(season = s, rmse = sqrt(mean(e^2)), mae = mean(abs(e)), b = cf[1], hfa = cf[2])
  })
}

ratings_of <- function(rl) map(rl, "rating")

#' Compare a hypothesis against a reference on both views.
#' ratingsA/B: per-season rating vectors (named lists); refA/refB likewise.
compare <- function(H, ratingsA, ratingsB, refA, refB) {
  ss <- names(ratingsA)
  a  <- score(H, ratingsA, "A"); a0 <- score(H, refA[ss], "A")
  b  <- score(H, ratingsB, "B"); b0 <- score(H, refB[ss], "B")
  bdA <- rowMeans(a$boot) - rowMeans(a0$boot)
  h1 <- as.integer(ss) <= median(as.integer(ss))   # DEV: 2001-2008 vs 2009-2015
  tibble(
    n_seasons = length(ss),
    rA = mean(a$r), dA = mean(a$r) - mean(a0$r),
    dA_lo = quantile(bdA, .025), dA_hi = quantile(bdA, .975),
    pA = mean(bdA <= 0),
    dA_h1 = mean(a$r[h1]) - mean(a0$r[h1]), dA_h2 = mean(a$r[!h1]) - mean(a0$r[!h1]),
    rB = mean(b$r), dB = mean(b$r) - mean(b0$r),
    pB = mean(rowMeans(b$boot) - rowMeans(b0$boot) <= 0)
  )
}

#' nfelo wEPA per-play values (all-time weights) as an alternative base
nfelo_values <- function(P) {
  f <- add_wepa_factors(P |> select(all_of(WEPA_PBP_COLS)))
  off <- P$epa * Reduce(`*`, f[paste0("f_", WEPA_OFF_FEATURES)])
  def <- P$epa * Reduce(`*`, f[paste0("g_", WEPA_DEF_FEATURES)])
  list(v_off = pmin(pmax(off, -WEPA_CAP), WEPA_CAP), v_def = pmin(pmax(def, -WEPA_CAP), WEPA_CAP))
}
