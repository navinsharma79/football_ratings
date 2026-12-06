# =============================================================================
# 21_game_metric.R
# Re-baseline on DEV under the game-level metric (harness H_METRIC = "game"):
# per target game, r(prediction, home margin), within season, averaged.
#
#  1. Ratings alone: plain / nfelo opp-adj EPA, views A and B; team-metric
#     numbers alongside for continuity.
#  2. Market benchmark: closing spread (spread_line, home perspective) for
#     the same games. Not a rating: it knows injuries, weather, and
#     everything up to kickoff. A ceiling-type reference.
#  3. Add-ons fit at the game level (LOSO over seasons: margin ~ terms + home):
#       qb_team: team-level QB model delta + QB change (holdout averages, as
#                in the VAL finalists), differenced home − away
#       qb_game: the same per game (that game's starter), differenced
#       sched:   opp_target (should add ~nothing here: the opponent is
#                already in the game prediction)
#  4. Stage 2: LOSO calibration to points (RMSE, MAE) for each.
#  5. Week-13 DVOA on its 7 DEV seasons, alone and with qb_game.
#
# options(game_metric_lib = TRUE) before sourcing: helpers only.
# Output: data/processed/game_metric_dev.parquet
# =============================================================================

options(hyp_team_lib = TRUE, hyp_qb_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "18_qb_model.R"))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")
K <- 1600

# --- per-game QB features (team perspective) ----------------------------------------------
qb_game_features <- function(v, k) {
  tg <- train_games(v)
  cur <- dbx |> filter(game_id %in% tg) |> group_by(season, qb) |> summarise(cs = sum(epa), cn = n(), .groups = "drop")
  val <- cur |> full_join(priors, by = c("qb", "season")) |>
    mutate(across(c(cs, cn), \(x) coalesce(x, 0)), value = (cs + k * prior) / (cn + k))
  tr <- dbx |> filter(game_id %in% tg) |>
    left_join(val |> select(season, qb, value), by = c("season", "qb")) |>
    group_by(season, team) |>
    summarise(train_val = mean(value, na.rm = TRUE), dbpg = n() / n_distinct(game_id),
              primary = names(which.max(table(qb))), .groups = "drop")
  VIEW[[v]]$tgt |> left_join(starters, by = c("season", "game_id", "team")) |>
    left_join(val |> select(season, qb, value), by = c("season", "qb")) |>
    mutate(value = ifelse(is.na(value), rookie_prior(qb, season), value)) |>
    inner_join(tr, by = c("season", "team")) |>
    transmute(season, game_id, team, qbv = (value - train_val) * dbpg,
              qbc = as.numeric(is.na(qb) | qb != primary))
}

# --- game-level LOSO combination -----------------------------------------------------------
# base: per-season team rating vectors (named); tfeat: (season, team, cols…) team-level;
# gfeat: (season, game_id, team, cols…) per game. Team features are z-scored within season
# (as in the team-metric fits); every term enters as home − away. Returns game_pred list.
game_rows <- function(base, view, tfeat = NULL, tcols = character(0), gfeat = NULL, gcols = character(0)) {
  tz <- if (length(tcols)) tfeat |> group_by(season) |> mutate(across(all_of(tcols), \(x) coalesce(zs(x), 0))) |> ungroup()
  imap_dfr(base, function(r, s) {
    S <- H[[view]][[s]]; g <- S$g
    d <- tibble(season = as.integer(s), game_id = g$game_id, margin = g$margin,
                home = as.numeric(!g$neutral), R = game_diff(r, S))
    side <- function(tm, f, cols, by) {
      x <- tibble(season = as.integer(s), game_id = g$game_id, team = tm) |> left_join(f, by = by)
      as.matrix(x[, cols]) |> (\(m) { m[is.na(m)] <- 0; m })()
    }
    if (length(tcols)) d[tcols] <- side(g$home_team, tz, tcols, c("season", "team")) - side(g$away_team, tz, tcols, c("season", "team"))
    if (length(gcols)) d[gcols] <- side(g$home_team, gfeat, gcols, c("season", "game_id", "team")) -
                                   side(g$away_team, gfeat, gcols, c("season", "game_id", "team"))
    d
  })
}
loso_games <- function(d, cols) {
  X <- c("R", cols)
  ss <- sort(unique(d$season))
  out <- map(ss, function(s) {
    tr <- d |> filter(season != s); te <- d |> filter(season == s)
    cf <- lm.fit(as.matrix(tr[, c(X, "home")]), tr$margin)$coefficients
    game_pred(as.vector(as.matrix(te[, X]) %*% cf[X]))           # home term omitted: constant shift
  }) |> set_names(ss)
  attr(out, "coef") <- round(lm.fit(as.matrix(d[, c(X, "home")]), d$margin)$coefficients, 4)
  out
}

if (!isTRUE(getOption("game_metric_lib"))) {
# --- 1-4: our bases ---------------------------------------------------------------------------
res <- list(); cal <- list()
add <- function(id, base, pA, pB, refA, refB) {
  res[[paste(id, base)]] <<- compare(H, pA, pB, refA, refB) |> mutate(id = id, base = base, .before = 1)
  cal[[paste(id, base)]] <<- calibrate(H, pA, "A") |> mutate(id = id, base = base)
}
rb <- map(BASES, \(b) list(A = ratings_named(rate(H, b, "A")), B = ratings_named(rate(H, b, "B"))))
team_metric <- map_dfr(names(rb), \(bn) tibble(base = bn, rA_team = mean(score(H, rb[[bn]]$A, "A", metric = "team")$r),
                                               rB_team = mean(score(H, rb[[bn]]$B, "B", metric = "team")$r)))
qgf <- map(c(A = "A", B = "B"), \(v) qb_game_features(v, K))
for (bn in names(rb)) {
  refA <- map(rb[[bn]]$A, unname); refB <- map(rb[[bn]]$B, unname)
  add("alone", bn, refA, refB, map(rb$plain$A, unname), map(rb$plain$B, unname))   # vs plain
  f <- map(c(A = "A", B = "B"), \(v) team_features(v, rb[[bn]][[v]]) |> select(season, team, qb_change, opp_target) |>
             left_join(qb_features_model(v, K), by = c("season", "team")))
  specs <- list(
    sched   = list(t = "opp_target", g = character(0)),
    qb_team = list(t = c("qb_delta_m", "qb_change"), g = character(0)),
    qb_game = list(t = character(0), g = c("qbv", "qbc")),
    qb_game_sched = list(t = "opp_target", g = c("qbv", "qbc")))
  for (sn in names(specs)) {
    sp <- specs[[sn]]
    fit <- map(c(A = "A", B = "B"), \(v) loso_games(game_rows(rb[[bn]][[v]], v, f[[v]], sp$t, qgf[[v]], sp$g), c(sp$t, sp$g)))
    add(sn, bn, fit$A, fit$B, refA, refB)                                          # vs same base alone
    res[[paste(sn, bn)]]$coefs <- paste(names(attr(fit$A, "coef")), attr(fit$A, "coef"), sep = "=", collapse = " ")
  }
}

# market: closing spread, same games
spread <- H$P |> distinct(game_id, spread_line)
mkt <- map(c(A = "A", B = "B"), \(v) map(H[[v]], \(S) game_pred(spread$spread_line[match(S$g$game_id, spread$game_id)])))
stopifnot(!anyNA(unlist(mkt)))
add("market_spread", "market", mkt$A, mkt$B, map(rb$nfelo$A, unname), map(rb$nfelo$B, unname))  # vs nfelo alone

res <- bind_rows(res); cal <- bind_rows(cal)
out <- res |> left_join(cal |> group_by(id, base) |> summarise(rmse = mean(rmse), mae = mean(mae), .groups = "drop"), by = c("id", "base"))
cli::cli_h1("DEV, game-level metric (A: {sum(map_int(H$A, \\(S) nrow(S$g)))} target games; B: {sum(map_int(H$B, \\(S) nrow(S$g)))})")
cat("Team-metric r for reference:\n"); print(team_metric |> mutate(across(where(is.double), \(x) round(x, 3))))
cat("Δ: 'alone' vs plain; add-ons vs the same base alone; market vs nfelo alone. rmse/mae: LOSO points, view A.\n")
print(out |> select(id, base, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, rmse, mae) |>
        mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 220)
cat("\nFull-DEV coefficients (view A, points per unit):\n"); walk2(out$id, out$coefs, \(i, c) if (!is.na(c)) cat(" ", i, ":", c, "\n"))

# --- 5: DVOA week-13, 7 seasons -------------------------------------------------------------
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_wk13.csv"), show_col_types = FALSE) |> filter(season %in% DEV_SEASONS)
ss <- as.character(sort(unique(dv$season)))
dvr <- map(ss, \(s) { d <- dv |> filter(season == as.integer(s)); setNames(d$total_dvoa[match(H$A[[s]]$teams, d$team)], H$A[[s]]$teams) }) |> set_names(ss)
stopifnot(!anyNA(unlist(dvr)))
dres <- map_dfr(list(dvoa = dvr, plain = rb$plain$A[ss], nfelo = rb$nfelo$A[ss]) |> imap(\(r, n) list(r = r, n = n)), function(x) {
  qg <- loso_games(game_rows(x$r, "A", gfeat = qgf$A, gcols = c("qbv", "qbc")), c("qbv", "qbc"))
  tibble(rating = x$n, alone = list(score(H, x$r, "A")), qb_game = list(score(H, qg, "A")))
})
dv_tab <- dres |> transmute(rating, r_alone = map_dbl(alone, \(s) mean(s$r)), r_qb_game = map_dbl(qb_game, \(s) mean(s$r)),
  d_alone_vs_dvoa = map_dbl(alone, \(s) mean(rowMeans(s$boot) - rowMeans(dres$alone[[1]]$boot))),
  p_alone_gt = map_dbl(alone, \(s) mean(rowMeans(s$boot) > rowMeans(dres$alone[[1]]$boot))),
  d_qb_vs_dvoa = map_dbl(qb_game, \(s) mean(rowMeans(s$boot) - rowMeans(dres$qb_game[[1]]$boot))),
  p_qb_gt = map_dbl(qb_game, \(s) mean(rowMeans(s$boot) > rowMeans(dres$qb_game[[1]]$boot))))
cli::cli_h2("Week-13 DVOA vs ours, game-level, DEV {paste(ss, collapse = ' ')}")
print(dv_tab |> mutate(across(where(is.double), \(x) round(x, 3))), width = 200)

write_parquet(out, file.path(PROJ_ROOT, "data", "processed", "game_metric_dev.parquet"))
write_parquet(dv_tab, file.path(PROJ_ROOT, "data", "processed", "game_metric_dvoa_dev.parquet"))
cli::cli_alert_success("Wrote game_metric_dev.parquet, game_metric_dvoa_dev.parquet")
}
