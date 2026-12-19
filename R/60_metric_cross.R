# =============================================================================
# 60_metric_cross.R
# How well each team metric predicts itself and the others (user request in
# the model-walkthrough doc, 2026-12-11): past margin, yards per play, DVOA,
# plain EPA, xEPA. Team level, r within season, averaged over seasons.
#
# Metrics for a window of games / plays:
#   margin  mean point margin per game (not opponent-adjusted)
#   ypp     yards per scrimmage play, offense − defense, two-way FE opp-adjusted
#   dvoa    FO total DVOA (external; only some windows exist)
#   epa     plain EPA per play, offense − defense, two-way FE opp-adjusted
#   wepa    nfelo's wEPA (its in-season part: 15 factors + ±10 cap, _wepa.R), offense −
#           defense, same opp adjustment (added 2026-12-12, user: compare xEPA with wEPA too)
#   xepa    canonical xEPA (R/xepa.R), weights fit without the season
#
# Three windows (predictor window → target window):
#   W1 split half   odd weeks ↔ even weeks (both directions averaged), all 15
#                   DEV seasons; no DVOA (no odd/even DVOA exists)
#   W2 late season  view A train games (all but each team's last 4; about
#                   weeks 1–13) → games outside it (about weeks 14–17), the
#                   7 DEV seasons with a week-13 DVOA snapshot. DVOA target =
#                   inferred last-4 DVOA (final and week-13 tables, unweighted
#                   by play counts; dvoa_l4_inferred.csv)
#   W3 next season  full season s → full season s+1, 2001→2002 … 2014→2015;
#                   DVOA = FO final total DVOA (dvoa_final.csv, DEV seasons only)
# Game-by-game versions (user, 2026-12-18): the same predictor windows, but the
#   target is each game in the target window: r between (home rating − away
#   rating) and the home margin, within season, averaged over seasons (W1: both
#   directions, averaged within season first). The opponent is then in the
#   prediction itself, with nothing estimated on the target half. Home field is a
#   constant shift and drops out of r. Reported with all games and with rest games
#   (rest_filter_dev.parquet) left out. Paired difference vs plain EPA: mean over
#   seasons, se = sd of the season differences / sqrt(seasons).
# Diagnostic only; changes nothing in the model.
# Output: data/processed/metric_cross_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
stopifnot(H_SPLIT == "DEV")

stopifnot(all(WEPA_PBP_COLS %in% names(P)))
WV <- local({ f <- add_wepa_factors(P |> select(all_of(WEPA_PBP_COLS)), WEPA_W)
  cl <- function(x) pmin(pmax(x, -WEPA_CAP), WEPA_CAP)
  list(off = cl(P$epa * Reduce(`*`, f[paste0("f_", WEPA_OFF_FEATURES)])), def = cl(P$epa * Reduce(`*`, f[paste0("g_", WEPA_DEF_FEATURES)]))) })
ydg <- if_else(is_scrim, coalesce(P$yards_gained, 0), 0); wsc <- as.numeric(is_scrim)
TGx <- H$TG |> mutate(inA = game_id %in% unique(P$game_id[P$inA]))

rows_S <- function(s, rows) {
  teams <- H$A[[as.character(s)]]$teams; nt <- length(teams); n <- length(rows)
  pos <- factor(P$posteam[rows], teams); def <- factor(P$defteam[rows], teams)
  D <- sparseMatrix(i = rep(seq_len(n), 3), j = c(rep(1L, n), 1L + as.integer(pos), 1L + nt + as.integer(def)),
                    x = c(P$is_home[rows], rep(1, 2 * n)), dims = c(n, 1 + 2 * nt))
  D <- D[, -(2 + nt)]
  list(rows = rows, nt = nt, D = D, DtD = crossprod(D), teams = teams)
}
metrics <- function(s, rows, games) {                 # games: TG rows (season s) in the window
  S <- rows_S(s, rows); sc <- as.character(s)
  ep <- fe_season(S, P$epa, NULL); yp <- fe_season(S, ydg, wsc)
  we <- fe_season(S, WV$off, NULL)$off - fe_season(S, WV$def, NULL)$def
  xe <- xepa_rating(xepa_cols(S, sc), sc)
  mg <- games |> group_by(team) |> summarise(margin = mean(margin))
  tibble(season = s, team = S$teams, margin = mg$margin[match(S$teams, mg$team)],
         ypp = yp$off - yp$def, epa = ep$off - ep$def, wepa = we, xepa = as.vector(xe))
}

M <- c("margin", "ypp", "dvoa", "epa", "wepa", "xepa")
cross <- function(X, Y) {                             # X, Y: tibbles (season, team, metrics); r within season
  d <- inner_join(X, Y, by = c("season", "team"), suffix = c(".x", ".y"))
  m <- intersect(M, intersect(names(X), names(Y)))
  rr <- function(a, b) { xa <- d[[paste0(a, ".x")]]; yb <- d[[paste0(b, ".y")]]
    mean(map_dbl(split(seq_len(nrow(d)), d$season), \(i) cor(xa[i], yb[i], use = "complete"))) }
  g <- expand_grid(pred = m, tgt = m)
  g$r <- map2_dbl(g$pred, g$tgt, rr)
  g$n_seasons <- n_distinct(d$season); g$n_teams <- nrow(d)
  g
}

# --- W1: split half -----------------------------------------------------------------------------------------
odd_w <- P$week %% 2 == 1
W1 <- map(SS, function(s) { si <- as.integer(s); r <- which(P$season == si)
  g <- TGx |> filter(season == si)
  list(odd = metrics(si, r[odd_w[r]], g |> filter(week %% 2 == 1)), even = metrics(si, r[!odd_w[r]], g |> filter(week %% 2 == 0))) })
w1 <- bind_rows(cross(map_dfr(W1, "odd"), map_dfr(W1, "even")) |> mutate(dir = "odd→even"),
                cross(map_dfr(W1, "even"), map_dfr(W1, "odd")) |> mutate(dir = "even→odd")) |>
  group_by(pred, tgt) |> summarise(r = mean(r), n_seasons = first(n_seasons), n_teams = first(n_teams), .groups = "drop") |> mutate(window = "W1 split half")

# --- W2: weeks ~1–13 → ~14–17, DVOA seasons ---------------------------------------------------------------------
dv13 <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_l4_inferred.csv"), show_col_types = FALSE) |>
  filter(season %in% DEV_SEASONS)
s2 <- sort(unique(dv13$season))
W2 <- map(s2, function(si) { r <- which(P$season == si); g <- TGx |> filter(season == si)
  d <- dv13 |> filter(season == si)
  e <- metrics(si, r[P$inA[r]], g |> filter(inA)); l <- metrics(si, r[!P$inA[r]], g |> filter(!inA))
  list(early = e |> mutate(dvoa = d$wk13_total[match(team, d$team)]), late = l |> mutate(dvoa = d$l4_total[match(team, d$team)])) })
w2 <- cross(map_dfr(W2, "early"), map_dfr(W2, "late")) |> mutate(window = "W2 late season")
# same window, all 15 seasons, no DVOA (is the 7-season sample typical?)
W2b <- map(SS, function(s) { si <- as.integer(s); r <- which(P$season == si); g <- TGx |> filter(season == si)
  list(early = metrics(si, r[P$inA[r]], g |> filter(inA)), late = metrics(si, r[!P$inA[r]], g |> filter(!inA))) })
w2b <- cross(map_dfr(W2b, "early"), map_dfr(W2b, "late")) |> mutate(window = "W2 late season, 15 seasons")

# --- W3: next season ------------------------------------------------------------------------------------------------
dvf <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_final.csv"), show_col_types = FALSE) |>
  filter(season %in% DEV_SEASONS) |> select(season, team, dvoa = total_dvoa)
FULL <- map_dfr(SS, function(s) { si <- as.integer(s); metrics(si, which(P$season == si), TGx |> filter(season == si)) }) |>
  left_join(dvf, by = c("season", "team"))
cat(sprintf("DVOA final join: %d of %d team-seasons matched\n", sum(!is.na(FULL$dvoa)), nrow(FULL)))
w3 <- cross(FULL |> filter(season < max(season)), FULL |> mutate(season = season - 1L)) |> mutate(window = "W3 next season")

out <- bind_rows(w1, w2, w2b, w3)
show <- function(w) { cli::cli_h2(w); x <- out |> filter(window == w)
  cat(sprintf("%d seasons, %d team pairs\n", x$n_seasons[1], x$n_teams[1]))
  print(x |> select(pred, tgt, r) |> mutate(r = round(r, 3)) |> pivot_wider(names_from = tgt, values_from = r) |>
          arrange(match(pred, M)) |> select(pred, any_of(M)), width = 120) }
walk(unique(out$window), show)

# contemporaneous agreement (same window), full seasons: how alike are the metrics?
cli::cli_h2("Same full season: r between metrics (15 seasons)")
print(cross(FULL, FULL) |> select(pred, tgt, r) |> mutate(r = round(r, 3)) |> pivot_wider(names_from = tgt, values_from = r) |>
        arrange(match(pred, M)) |> select(pred, any_of(M)), width = 120)
write_parquet(out, file.path(PROJ_ROOT, "data", "processed", "metric_cross_dev.parquet"))

saveRDS(list(W1 = W1, W2 = W2, W2b = W2b, FULL = FULL, SS = SS, A_IDS = unique(P$game_id[P$inA]), windows = unique(out$window)),
        file.path(PROJ_ROOT, "data", "processed", "metric_cross_ratings_dev.rds"))   # the game step can be rerun from this alone
# --- game-by-game versions ------------------------------------------------------------------------------------------
GM <- read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |> as_tibble() |>
  filter(season %in% DEV_SEASONS, game_type == "REG", !is.na(result)) |> transmute(season, game_id, week, home_team, away_team, hm = result)
REST <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "rest_filter_dev.parquet")) |> filter(rest) |> pull(game_id) |> unique()
A_IDS <- unique(P$game_id[P$inA])
glr <- function(R, games) {                           # R: ratings (season, team, metrics); games: GM rows → r per season and metric
  m <- intersect(M, names(R))
  d <- games |> inner_join(R, by = c("season", "home_team" = "team")) |>
    inner_join(R, by = c("season", "away_team" = "team"), suffix = c(".h", ".a"))
  key <- paste(R$season, R$team)                      # a team with no rating that season (HOU 2002 in W3) drops out; nothing else may
  out_g <- !(paste(games$season, games$home_team) %in% key) | !(paste(games$season, games$away_team) %in% key)
  stopifnot(nrow(d) == sum(!out_g))
  if (any(out_g)) cat(sprintf("  games left out, a team has no rating: %d (%s)\n", sum(out_g),
                              paste(unique(paste(games$season, ifelse(paste(games$season, games$home_team) %in% key, games$away_team, games$home_team))[out_g]), collapse = ", ")))
  map_dfr(m, \(k) { x <- d[[paste0(k, ".h")]] - d[[paste0(k, ".a")]]
    map_dfr(split(seq_len(nrow(d)), d$season), \(i) tibble(season = d$season[i[1]], pred = k, r = cor(x[i], d$hm[i], use = "complete"),
                                                            n = sum(!is.na(x[i])))) })
}
game_win <- function(lab, drop_rest) {
  G <- if (drop_rest) GM |> filter(!game_id %in% REST) else GM
  per <- switch(lab,
    "W1 split half" = map_dfr(seq_along(SS), \(j) { si <- as.integer(SS[j]); g <- G |> filter(season == si)
      bind_rows(glr(W1[[j]]$odd, g |> filter(week %% 2 == 0)), glr(W1[[j]]$even, g |> filter(week %% 2 == 1))) |>
        group_by(season, pred) |> summarise(r = mean(r), n = sum(n), .groups = "drop") }),
    "W2 late season" = map_dfr(W2, \(w) glr(w$early, G |> filter(season == w$early$season[1], !game_id %in% A_IDS))),
    "W2 late season, 15 seasons" = map_dfr(W2b, \(w) glr(w$early, G |> filter(season == w$early$season[1], !game_id %in% A_IDS))),
    "W3 next season" = glr(FULL |> filter(season < max(season)) |> mutate(season = season + 1L), G |> filter(season > min(DEV_SEASONS))))
  per |> mutate(window = lab, rest_out = drop_rest)
}
GW <- expand_grid(lab = unique(out$window), drop_rest = c(FALSE, TRUE)) |> pmap_dfr(game_win)
ep_r <- GW |> filter(pred == "epa") |> select(window, rest_out, season, r_epa = r)
GS <- GW |> left_join(ep_r, by = c("window", "rest_out", "season")) |> group_by(window, rest_out, pred) |>
  summarise(d_epa = mean(r - r_epa), se_d = sd(r - r_epa) / sqrt(n()), r = mean(r), seasons = n(), games = sum(n), .groups = "drop") |>
  arrange(window, rest_out, match(pred, M))
cli::cli_h1("Game by game: r(home rating − away rating, home margin), within season, averaged")
for (w in unique(out$window)) for (ro in c(FALSE, TRUE)) {
  x <- GS |> filter(window == w, rest_out == ro)
  cli::cli_h2(sprintf("%s, %s (%d seasons, %d games)", w, if (ro) "rest games out" else "all games", x$seasons[1], max(x$games)))
  print(x |> transmute(pred, r = round(r, 3), vs_epa = round(d_epa, 4), se = round(se_d, 4)) |> as.data.frame(), row.names = FALSE)
}
write_parquet(GW, file.path(PROJ_ROOT, "data", "processed", "metric_cross_games_dev.parquet"))
