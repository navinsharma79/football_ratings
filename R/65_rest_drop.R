# =============================================================================
# 65_rest_drop.R
# Week-17 filter, step 4: leave rest games (64_rest_filter.R; a game is out if
# either team rested) out of the model, and measure the effect.
#   v0  current model, all games
#   v1  v0's predictions, rest games out of scoring
#   v2  + rest games out of the stage A and smooth-fade fits
#   v3  + rest games' plays out of the s−1 and s−2 full-season xEPA ratings
#       that feed the preseason model (both teams' plays in those games)
# v1–v3, the spread and nfelo are scored on the same games (rest games out).
# Not touched (noted in the log): the xEPA weight fit (view A already
# excludes each team's last 4 games, so rest games never entered it); qbp's
# s−1 QB baseline (still includes backups' dropbacks in rest games); the
# in-season xEPA of opponents who faced a resting team in week 15/16.
# Output: data/processed/rest_drop_dev.parquet
# =============================================================================

options(preseason_lib = TRUE, preseason_rest_filter = FALSE)   # needs all games
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))

RF <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "rest_filter_dev.parquet"))
REST <- RF |> filter(rest) |> distinct(game_id) |> pull()
cat(sprintf("Rest games: %d (2002–15); in the scored set 2003–15: %d\n", length(REST), sum(G$game_id %in% REST)))

# --- s−1 / s−2 ratings without rest games ----------------------------------------------------------------------------
range_Sx <- function(s, drop) {
  rows <- which(P$season == s & !(P$game_id %in% drop))
  teams <- H$A[[as.character(s)]]$teams; nt <- length(teams); n <- length(rows)
  pos <- factor(P$posteam[rows], teams); def <- factor(P$defteam[rows], teams)
  D <- sparseMatrix(i = rep(seq_len(n), 3), j = c(rep(1L, n), 1L + as.integer(pos), 1L + nt + as.integer(def)),
                    x = c(P$is_home[rows], rep(1, 2 * n)), dims = c(n, 1 + 2 * nt))
  list(rows = rows, nt = nt, D = D[, -(2 + nt)], teams = teams)
}
tot_x <- function(s, bs, drop) { S <- range_Sx(s, drop); M <- xepa_cols(S, as.character(s), fe_fun = \(v, w) fe(S, v, w))
  b <- BETA[[as.character(bs)]]; tibble(team = S$teams, tot = as.vector(M[, names(b)] %*% b)) }
PRIX <- map_dfr(SEAS, function(s) tot_x(s - 1, s, REST) |> rename(p_tot_x = tot) |>
                  left_join(tot_x(s - 2, s, REST) |> select(team, p2_tot_x = tot), by = "team") |> mutate(season = s))
difx <- function(v) { h <- G |> select(season, team = home_team) |> left_join(PRIX, by = c("season", "team"))
  a <- G |> select(season, team = away_team) |> left_join(PRIX, by = c("season", "team")); coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
G$p_tot_x <- difx("p_tot_x"); G$p2_tot_x <- difx("p2_tot_x")
cat(sprintf("r(p_tot with all plays, without rest games) = %.4f; r(p2_tot) = %.4f\n", cor(G$p_tot, G$p_tot_x), cor(G$p2_tot, G$p2_tot_x)))

# --- variants ----------------------------------------------------------------------------------------------------------
G0 <- G
A0 <- stageA(c("p_xepa", "p2_tot", "qbp")); G0$v0 <- stageB_smooth(A0$pred)
A0t <- stageA(c("p_tot", "p2_tot", "qbp")); G0$v0t <- stageB_smooth(A0t$pred)      # same, ratings recomputed here (check)
G <- G0 |> filter(!(game_id %in% REST))                                             # stageA / stageB_smooth read the global G
A2 <- stageA(c("p_xepa", "p2_tot", "qbp")); G$v2 <- stageB_smooth(A2$pred, D = G)
A3 <- stageA(c("p_tot_x", "p2_tot_x", "qbp")); G$v3 <- stageB_smooth(A3$pred, D = G)
G$v1 <- G0$v0[match(G$game_id, G0$game_id)]; G$v0t <- G0$v0t[match(G$game_id, G0$game_id)]
G$pre1 <- A0$pred[match(G$game_id, G0$game_id)]; G$pre3 <- A3$pred
cat("Stage A coefficients: all games", paste(names(A0$coef), A0$coef, collapse = " "), "\n")
cat("                      rest out  ", paste(names(A3$coef), A3$coef, collapse = " "), "\n")

sc0 <- make_scorer(G0, all_label = "1-17"); sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(sc0$summ("v0", label = "v0 current, all games"), sc$summ("v1", label = "v1 rest out of scoring"),
                 sc$summ("v2", label = "v2 + out of the fits"), sc$summ("v3", label = "v3 + out of s−1/s−2 ratings"),
                 sc$summ("pre1", label = "preseason alone, v1"), sc$summ("pre3", label = "preseason alone, v3"),
                 sc$summ("spread_line", label = "spread, rest out"),
                 sc$summ("v3", nf_seasons, "v3 (2009–15)"), sc$summ("nfelo_live", nf_seasons, "nfelo, rest out (2009–15)"))
cli::cli_h2("DEV 2003–15: r by week bucket")
print(sc$wide(tab), width = 200)
cli::cli_h2("Paired differences (same games)")
print(bind_rows(sc$pair("v2", "v1"), sc$pair("v3", "v2"), sc$pair("v3", "v1"), sc$pair("pre3", "pre1"), sc$pair("v0t", "v1")) |>
        filter(bucket %in% c("1", "2-4", "5-8", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(G |> select(season, week, game_id, home_team, away_team, margin, v1, v2, v3, pre1, pre3, p_tot_x, p2_tot_x),
              file.path(PROJ_ROOT, "data", "processed", "rest_drop_dev.parquet"))
