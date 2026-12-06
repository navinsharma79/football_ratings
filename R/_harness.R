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
# Scores: mean within-season Pearson r over the seasons evaluated.
# Comparisons: paired stratified bootstrap (teams resampled within season,
# fixed resample indices shared by every hypothesis), 1000 reps.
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

  P <- P |> mutate(is_home = as.integer(posteam == home_team),
                   inA = game_id %in% lab$train_game_ids, inB = game_id %in% gB)

  build_view <- function(flag, ytab) {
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
      list(season = s, rows = rows, teams = teams, nt = nt, D = D, DtD = crossprod(D),
           y = y, ok = ok,
           boot = matrix(sample(which(ok), H_N_BOOT * sum(ok), replace = TRUE), H_N_BOOT))
    }) |> set_names(H_SEASONS)
  }
  H <- list(P = P, TG = TG, A = build_view("inA", yA), B = build_view("inB", yB))
  cli::cli_alert_success("Harness ({H_SPLIT}): {nrow(P)} plays, {length(H_SEASONS)} seasons, views A/B")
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

# Row-wise bootstrap correlations for one season
boot_cor <- function(r, S) {
  X <- matrix(r[S$boot], nrow(S$boot)); Y <- matrix(S$y[S$boot], nrow(S$boot))
  X <- X - rowMeans(X); Y <- Y - rowMeans(Y)
  rowSums(X * Y) / sqrt(rowSums(X^2) * rowSums(Y^2))
}

#' Score a list of per-season rating vectors (named by season) on a view.
#' Returns list(r = per-season r, boot = H_N_BOOT × seasons matrix)
score <- function(H, ratings, view = "A") {
  ss <- names(ratings)
  V  <- H[[view]][ss]
  r  <- map2_dbl(ratings, V, \(x, S) cor(x[S$ok], S$y[S$ok]))
  b  <- map2(ratings, V, \(x, S) boot_cor(x, S)) |> do.call(what = cbind)
  list(r = setNames(r, ss), boot = b)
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
