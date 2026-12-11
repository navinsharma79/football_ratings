# =============================================================================
# 14_hyp_team.R
# Team-level hypotheses on DEV: base rating + β·feature, β fit leave-one-
# season-out (pooled OLS on within-season z-scores of the other 14 seasons).
# Bases: plain EPA opp-adj and nfelo wEPA opp-adj (harness, views A and B).
#
# Features (per view: A = train games → last 4; B = games 1-8 → games 9-12):
#   QB      qb_delta: expected QB value in target games − dropback-weighted QB
#           value in train games, × dropbacks per game (538/nfelo QB adjustment).
#           Target-game QB = QB on the team's first dropback of the game.
#           QB value = shrunk EPA/dropback: career-to-date (prior seasons, ×d) +
#           this season's train games, shrunk toward (league mean + m0) with k
#           pseudo-dropbacks.
#           qb_change: share of target games started by a QB other than the
#           train-period primary.
#   Market  spread_srs: SRS of closing spreads in train games (market rating)
#   Margin  margin_srs: SRS of point margins in train games (Burke, 538)
#           raw_margin: train point margin per game
#   Luck    to_margin: turnover margin per game; close_wins: wins − Pythag
#   Prior   prior_rating: last season's full-season plain opp-adj EPA (2002+)
#   Pace    pace: own plays per game
#   Sched   opp_target: mean base rating of target-game opponents; home_target:
#           share of target games at home (schedule known in advance)
#   Rest    rest_target: mean rest-day advantage in target games
#
# Output: data/processed/hyp_team_results.parquet
# options(hyp_team_lib = TRUE) before sourcing: load data and helpers only.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_harness.R"))
H <- harness_load()
P <- H$P; TG <- H$TG
sched <- read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% H_SEASONS, !is.na(result)) |>
  left_join(P |> distinct(game_id, spread_line, game_date), by = "game_id")
# rest days before each game per team (first game of season: 7)
rest_tbl <- TG |> mutate(gd = as.Date(game_date)) |> arrange(season, team, gd) |>
  group_by(season, team) |> mutate(rest = coalesce(as.numeric(gd - lag(gd)), 7)) |> ungroup() |>
  select(game_id, team, rest)
sched <- sched |>
  left_join(rest_tbl |> rename(home_team = team, home_rest = rest), by = c("game_id", "home_team")) |>
  left_join(rest_tbl |> rename(away_team = team, away_rest = rest), by = c("game_id", "away_team"))
BASES <- list(plain = list(v_off = P$epa, v_def = P$epa), nfelo = nfelo_values(P))

# --- views: train flag on plays/games, target games per team -------------------------
VIEW <- list(
  A = list(flag = "inA", tgt = TG |> filter(is_holdout) |> select(season, team, game_id)),
  B = list(flag = "inB", tgt = TG |> filter(game_num >= 9, game_num <= 12, !is_holdout) |> select(season, team, game_id))
)
train_games <- function(v) unique(P$game_id[P[[VIEW[[v]]$flag]]])

# --- QB features ------------------------------------------------------------------------
db <- P |> filter(coalesce(qb_dropback, 0) == 1) |>
  mutate(qb = coalesce(passer_player_id, rusher_player_id)) |>
  filter(!is.na(qb)) |> select(season, game_id, week, play_id, team = posteam, qb, epa)
lg_mean <- db |> group_by(season) |> summarise(lg = mean(epa))
career <- db |> group_by(qb, season) |> summarise(s = sum(epa), n = n(), .groups = "drop")
prior_of <- function(d) {                    # prior seasons, discounted by d per year
  career |> inner_join(career |> distinct(qb, season) |> rename(cur = season), by = "qb",
                       relationship = "many-to-many") |>
    filter(season < cur) |>
    group_by(qb, season = cur) |>
    summarise(ps = sum(s * d^(cur - season - 1)), pn = sum(n * d^(cur - season - 1)), .groups = "drop")
}
# starter = QB on the team's first dropback of the game, skipping trick plays by
# non-QBs (R/_starter.R; an in-game injury replacement is not the starter)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_starter.R"))
starters <- db |> pick_starters() |> select(season, game_id, team, qb)

qb_features <- function(v, k = 150, m0 = -0.10, d = 0.5) {
  tg <- train_games(v)
  cur <- db |> filter(game_id %in% tg) |> group_by(season, qb) |> summarise(cs = sum(epa), cn = n(), .groups = "drop")
  val <- full_join(cur, prior_of(d), by = c("qb", "season")) |>
    left_join(lg_mean, by = "season") |>
    mutate(across(c(cs, cn, ps, pn), \(x) coalesce(x, 0)),
           value = (cs + ps + k * (lg + m0)) / (cn + pn + k))
  tr <- db |> filter(game_id %in% tg) |>
    left_join(val |> select(season, qb, value), by = c("season", "qb")) |>
    group_by(season, team) |>
    summarise(train_val = mean(value), dbpg = n() / n_distinct(game_id),
              primary = names(which.max(table(qb))), .groups = "drop")
  repl <- lg_mean |> mutate(repl = lg + m0)
  VIEW[[v]]$tgt |>
    left_join(starters, by = c("season", "game_id", "team")) |>
    left_join(val |> select(season, qb, value), by = c("season", "qb")) |>
    left_join(repl, by = "season") |>
    mutate(value = coalesce(value, repl)) |>            # unseen QB: replacement level
    group_by(season, team) |>
    summarise(tgt_val = mean(value), tgt_qbs = list(qb), .groups = "drop") |>
    inner_join(tr, by = c("season", "team")) |>
    mutate(qb_delta = (tgt_val - train_val) * dbpg,
           qb_change = map2_dbl(tgt_qbs, primary, \(q, p) mean(is.na(q) | q != p))) |>
    select(season, team, qb_delta, qb_change)
}

# --- SRS helpers -------------------------------------------------------------------------
srs <- function(games, col) {
  games |> group_by(season) |> group_modify(function(g, key) {
    teams <- sort(unique(c(g$home_team, g$away_team)))
    X <- matrix(0, nrow(g), length(teams), dimnames = list(NULL, teams))
    X[cbind(seq_len(nrow(g)), match(g$home_team, teams))] <- 1
    X[cbind(seq_len(nrow(g)), match(g$away_team, teams))] <- -1
    X <- cbind(hfa = ifelse(g$location == "Neutral", 0, 1), X[, -1])
    co <- coef(lm.fit(X, g[[col]]))
    r <- c(0, co[-1]); r[is.na(r)] <- 0
    tibble(team = teams, val = r - mean(r))
  }) |> ungroup()
}

team_features <- function(v, base_ratings) {
  tg <- train_games(v)
  gtr <- sched |> filter(game_id %in% tg)
  tgt <- VIEW[[v]]$tgt
  tm  <- TG |> filter(game_id %in% tg)
  plays <- P |> filter(game_id %in% tg)
  to <- plays |>
    mutate(to = coalesce(interception, 0) + coalesce(fumble_lost, 0)) |>
    group_by(season, game_id, posteam, defteam) |> summarise(to = sum(to), .groups = "drop")
  tom <- bind_rows(to |> transmute(season, team = posteam, x = -to), to |> transmute(season, team = defteam, x = to)) |>
    group_by(season, team) |> summarise(to_margin = sum(x), .groups = "drop") |>
    left_join(tm |> count(season, team, name = "g"), by = c("season", "team")) |>
    mutate(to_margin = to_margin / g) |> select(-g)
  pyth <- tm |> group_by(season, team) |>
    summarise(raw_margin = mean(margin), w = mean(margin > 0) + .5 * mean(margin == 0), .groups = "drop") |>
    left_join(gtr |> select(season, game_id, home_team, away_team, home_score, away_score) |>
                pivot_longer(c(home_team, away_team), values_to = "team") |>
                mutate(pf = ifelse(name == "home_team", home_score, away_score),
                       pa = ifelse(name == "home_team", away_score, home_score)) |>
                group_by(season, team) |> summarise(pf = sum(pf), pa = sum(pa), .groups = "drop"),
              by = c("season", "team")) |>
    mutate(close_wins = w - pf^2.37 / (pf^2.37 + pa^2.37)) |> select(season, team, raw_margin, close_wins)
  pace <- plays |> filter(phase %in% c("pass", "rush")) |> count(season, game_id, team = posteam) |>
    group_by(season, team) |> summarise(pace = mean(n), .groups = "drop")
  # schedule of target games
  base_long <- imap_dfr(base_ratings, \(r, s) tibble(season = as.integer(s), team = names(r), R = r))
  tg_sched <- tgt |> left_join(sched |> select(game_id, home_team, away_team, home_rest, away_rest, location), by = "game_id") |>
    mutate(opp = ifelse(team == home_team, away_team, home_team),
           home = as.numeric(team == home_team & location != "Neutral") - as.numeric(team == away_team & location != "Neutral"),
           rest = ifelse(team == home_team, home_rest - away_rest, away_rest - home_rest)) |>
    left_join(base_long |> rename(opp = team, R_opp = R), by = c("season", "opp")) |>
    group_by(season, team) |>
    summarise(opp_target = mean(R_opp), home_target = mean(home), rest_target = mean(rest), .groups = "drop")
  prior <- PRIOR |> mutate(season = season + 1L) |> rename(prior_rating = val)
  base_long |> select(season, team) |>
    left_join(qb_features(v), by = c("season", "team")) |>
    left_join(srs(gtr, "spread_line") |> rename(spread_srs = val), by = c("season", "team")) |>
    left_join(srs(gtr, "result") |> rename(margin_srs = val), by = c("season", "team")) |>
    left_join(tom, by = c("season", "team")) |> left_join(pyth, by = c("season", "team")) |>
    left_join(pace, by = c("season", "team")) |> left_join(tg_sched, by = c("season", "team")) |>
    left_join(prior, by = c("season", "team"))
}

# Prior season: full-season plain opp-adj EPA from all games (computed directly)
PRIOR <- local({
  Hf <- H; Hf$P <- P |> mutate(inF = TRUE)
  map_dfr(H_SEASONS, function(s) {
    rows <- which(P$season == s)
    d <- P[rows, ]
    m <- fixest::feols(epa ~ is_home | posteam + defteam, data = d, warn = FALSE, notes = FALSE)
    fe <- fixest::fixef(m, notes = FALSE)
    tibble(season = s, team = names(fe$posteam), val = (fe$posteam - mean(fe$posteam)) - (fe$defteam[names(fe$posteam)] - mean(fe$defteam)))
  })
})

# --- LOSO combination ------------------------------------------------------------------------
zs <- function(x) { s <- sd(x, na.rm = TRUE); if (!is.finite(s) || s == 0) x * 0 else (x - mean(x, na.rm = TRUE)) / s }
loso_combine <- function(base_ratings, feats, cols, view) {
  ytab <- imap_dfr(H[[view]], \(S, s) tibble(season = as.integer(s), team = S$teams, y = S$y))
  d <- imap_dfr(base_ratings, \(r, s) tibble(season = as.integer(s), team = names(r), R = r)) |>
    left_join(feats |> select(season, team, all_of(cols)), by = c("season", "team")) |>
    left_join(ytab, by = c("season", "team")) |>
    group_by(season) |> mutate(across(c(R, all_of(cols)), \(x) coalesce(zs(x), 0)), yz = zs(y)) |> ungroup()
  out <- map(names(base_ratings), function(s) {
    tr <- d |> filter(season != as.integer(s), !is.na(yz))
    fit <- lm.fit(as.matrix(tr[, c("R", cols)]), tr$yz)
    te <- d |> filter(season == as.integer(s))
    pred <- as.vector(as.matrix(te[, c("R", cols)]) %*% fit$coefficients)
    setNames(pred, te$team)[H[[view]][[s]]$teams]
  })
  names(out) <- names(base_ratings)
  out
}
coef_full <- function(base_ratings, feats, cols, view) {
  ytab <- imap_dfr(H[[view]], \(S, s) tibble(season = as.integer(s), team = S$teams, y = S$y))
  d <- imap_dfr(base_ratings, \(r, s) tibble(season = as.integer(s), team = names(r), R = r)) |>
    left_join(feats, by = c("season", "team")) |> left_join(ytab, by = c("season", "team")) |>
    group_by(season) |> mutate(across(c(R, all_of(cols)), \(x) coalesce(zs(x), 0)), yz = zs(y)) |> ungroup() |> filter(!is.na(yz))
  round(lm.fit(as.matrix(d[, c("R", cols)]), d$yz)$coefficients, 3)
}

if (!isTRUE(getOption("hyp_team_lib"))) {
TESTS <- list(
  qb_delta = "qb_delta", qb_change = "qb_change", spread_srs = "spread_srs", margin_srs = "margin_srs",
  raw_margin = "raw_margin", to_margin = "to_margin", close_wins = "close_wins", pace = "pace",
  prior_rating = "prior_rating", opp_target = "opp_target", home_target = "home_target",
  rest_target = "rest_target", sched_all = c("opp_target", "home_target", "rest_target"),
  qb_sched = c("qb_delta", "opp_target", "home_target"),
  qb_sched_market = c("qb_delta", "opp_target", "home_target", "spread_srs")
)

ratings_named <- function(rl) map(rl, \(x) setNames(x$rating, x$teams))
res <- list(); feat_store <- list()
for (bn in names(BASES)) {
  rb <- list(A = ratings_named(rate(H, BASES[[bn]], "A")), B = ratings_named(rate(H, BASES[[bn]], "B")))
  fe <- list(A = team_features("A", rb$A), B = team_features("B", rb$B))
  feat_store[[bn]] <- fe
  for (tn in names(TESTS)) {
    cols <- TESTS[[tn]]
    ss <- if ("prior_rating" %in% cols) as.character(2002:2015) else as.character(DEV_SEASONS)
    cA <- loso_combine(rb$A[ss], fe$A, cols, "A"); cB <- loso_combine(rb$B[ss], fe$B, cols, "B")
    res[[paste(tn, bn)]] <- compare(H, cA, cB, map(rb$A[ss], unname), map(rb$B[ss], unname)) |>
      mutate(id = tn, base = bn, coefs = paste(names(coef_full(rb$A[ss], fe$A, cols, "A")), coef_full(rb$A[ss], fe$A, cols, "A"), sep = "=", collapse = " "), .before = 1)
  }
}
res <- bind_rows(res)
print(res |> select(id, base, n_seasons, rA, dA, dA_lo, dA_hi, dA_h1, dA_h2, dB, coefs) |>
        mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 250)
cli::cli_alert_info("QB change share (A, plain): {round(mean(feat_store$plain$A$qb_change > 0, na.rm = TRUE), 3)} of team-seasons have a different starter in some holdout game")
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "hyp_team_results.parquet"))
saveRDS(feat_store, file.path(PROJ_ROOT, "data", "processed", "hyp_team_features.rds"))
cli::cli_alert_success("Wrote hyp_team_results.parquet")
}
