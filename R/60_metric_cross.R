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
