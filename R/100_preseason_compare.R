# =============================================================================
# 100_preseason_compare.R
# Preseason ratings compared (user, 2026-12-20): how well does each preseason
# rating predict week 1, and how well does it predict the season if held fixed?
# Team ratings, home − away, from information before week 1:
#   ours        our preseason rating (stage A: last season's xEPA, two seasons
#               back, QB projection qbp; fitted leaving the season out), with
#               qbp frozen at each team's week-1 starter (a true preseason rating)
#   ours_gameqb the same with qbp for the game's actual starter (as the blend
#               uses it: known before kickoff, not before the season; 22% of
#               team-games have a starter other than the week-1 one)
#   ours_noqb   the same without the QB projection
#   last_xepa   last season's xEPA rating alone
#   last_margin last season's point margin per game (regular season)
#   fte_elo     FiveThirtyEight Elo, week-1 rating (last final rating reverted
#               1/3 to the mean: no market input)
#   fte_qb      FiveThirtyEight QB Elo, week-1 rating + its starting-QB
#               adjustment (preseason = 2/3 Vegas win totals: market)
#   nfelo       nfelo's week-1 starting Elo (blends market win totals; 2009–15)
# Game-level, week 1 only:
#   blend       our week-1 prediction (preseason rating + home-field terms)
#   spread      closing spread (market)
# Scored with R/_points_scorer.R: RMSE in points (each rating calibrated to a
# home margin on the other seasons, per week bucket; spread as quoted) and
# game-weighted r. Rest games out; DEV only.
#   Test 1: week-1 games.
#   Test 2: the preseason rating, never updated, for every game of weeks 1–17.
# Output: data/processed/preseason_compare_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
source(file.path(PROJ_ROOT, "R", "_points_scorer.R"))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$ours_gameqb <- A$pred; G$blend <- stageB_smooth(A$pred)
# qbp frozen at the week-1 starter: team-side values from R/74 (build rerun with tag _tg, identical game terms)
TG <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "qb_model_x_teamgames_dev_tg.parquet"))
TG1 <- TG |> arrange(week) |> slice_head(n = 1, by = c(season, team))
fz <- \(t) TG1$qbp[match(paste(G$season, t), paste(TG1$season, TG1$team))]
G$qbp_fixed <- fz(G$home_team) - fz(G$away_team)
stopifnot(!anyNA(G$qbp_fixed), isTRUE(all.equal(G$qbp_fixed[G$week == 1], G$qbp[G$week == 1])))
cli::cli_alert_info("qbp frozen at week-1 starter: differs from the game-day qbp in {round(100 * mean(abs(G$qbp_fixed - G$qbp) > 1e-9), 1)}% of games")
G$ours <- stageA(c("p_xepa", "p2_tot", "qbp_fixed"))$pred
G$ours_noqb <- stageA(c("p_xepa", "p2_tot"))$pred
G$last_xepa <- G$p_xepa
cli::cli_alert_info("Seasons in G: {min(G$season)}–{max(G$season)}, {nrow(G)} games")

team_join <- function(D, T) {                     # T: season, team, value -> home − away
  h <- T$val[match(paste(D$season, D$home_team), paste(T$season, T$team))]
  a <- T$val[match(paste(D$season, D$away_team), paste(T$season, T$team))]
  h - a
}
# last season's margin per game (regular season, weeks 1-17)
LM <- bind_rows(gsched |> filter(week <= 17) |> transmute(season, team = home_team, m = margin),
                gsched |> filter(week <= 17) |> transmute(season, team = away_team, m = -margin)) |>
  summarise(val = mean(m), games = n(), .by = c(season, team)) |> mutate(season = season + 1L)
G$last_margin <- team_join(G, LM)
# FiveThirtyEight: each team's first regular-season game of the season
FTE <- read_csv(file.path(PROJ_ROOT, "data", "external", "fte", "nfl_elo.csv"), show_col_types = FALSE) |>
  filter(season %in% SEAS, is.na(playoff)) |>
  mutate(across(c(team1, team2), \(x) recode(x, LAR = "LA", OAK = "LV", WSH = "WAS")))
F1 <- bind_rows(FTE |> transmute(season, date, team = team1, elo = elo1_pre, qb = qbelo1_pre + qb1_adj),
                FTE |> transmute(season, date, team = team2, elo = elo2_pre, qb = qbelo2_pre + qb2_adj)) |>
  slice_min(date, n = 1, by = c(season, team))
stopifnot(!anyDuplicated(F1[c("season", "team")]))
G$fte_elo <- team_join(G, F1 |> transmute(season, team, val = elo / 25))
G$fte_qb <- team_join(G, F1 |> transmute(season, team, val = qb / 25))
# nfelo: starting Elo in each team's week-1 game (2009-15)
NF <- read_csv(file.path(PROJ_ROOT, "data", "external", "nfelo", "nfelo_games.csv"), show_col_types = FALSE) |>
  mutate(game_id = str_replace_all(game_id, c("_LAR(?=_|$)" = "_STL", "_LAC(?=_|$)" = "_SD"))) |>
  select(game_id, elo_h = starting_nfelo_home, elo_a = starting_nfelo_away)
W1 <- G |> filter(week == min(week), season >= 2009, .by = season) |> inner_join(NF, by = "game_id")
N1 <- bind_rows(W1 |> transmute(season, team = home_team, val = elo_h / 25), W1 |> transmute(season, team = away_team, val = elo_a / 25))
stopifnot(!anyDuplicated(N1[c("season", "team")]), nrow(N1) == 32 * 7)
G$nfelo <- team_join(G, N1)
G$spread <- if_else(G$week == 1, G$spread_line, NA_real_)
G$blend1 <- if_else(G$week == 1, G$blend, NA_real_)

TEAM <- c("ours", "ours_noqb", "last_xepa", "last_margin", "fte_elo", "fte_qb", "nfelo")
miss <- G |> summarise(across(all_of(setdiff(TEAM, "nfelo")), \(x) sum(is.na(x))))
print(miss); stopifnot(all(miss == 0), !anyNA(G$nfelo[G$season >= 2009]))
cli::cli_h2("Correlations between the preseason ratings, week-1 games (home − away)")
print(round(cor(G |> filter(week == 1, season >= 2009) |> select(all_of(TEAM), spread)), 2))

PTS <- list()
run <- function(D, title, ms, pairs) {
  scp <- make_scorer_pts(D |> mutate(spread_quoted = spread), raw = "spread_quoted")
  for (lab in c("2009–15", "all seasons")) {
    keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
    use <- if (lab == "2009–15") ms else setdiff(ms, "nfelo")
    cli::cli_h1("{title}, {lab}")
    tab <- map_dfr(use, \(m) scp$summ(m, keep, m))
    cat("RMSE, points (lower is better)\n"); print(scp$wide(tab, "rmse"), n = Inf, width = 200)
    cat("game-weighted r\n"); print(scp$wide(tab, "r_w") |> filter(method != "home_only"), n = Inf, width = 200)
    cat("games\n"); print(tab |> select(method, bucket, games) |> pivot_wider(names_from = bucket, values_from = games), n = Inf, width = 200)
    pr <- map_dfr(pairs, \(ab) if (lab != "2009–15" && "nfelo" %in% ab) NULL else scp$pair(ab[1], ab[2], keep))
    cat("paired: a − b (RMSE: negative = a better; r: positive = a better), 95% intervals\n")
    print(pr |> mutate(across(c(d_rmse, rmse_lo, rmse_hi), \(x) round(x, 3)), across(c(d_rw, rw_lo, rw_hi), \(x) round(x, 4))), n = Inf, width = 200)
    PTS[[paste(title, lab)]] <<- bind_rows(tab |> mutate(kind = "level"), pr |> mutate(kind = "pair")) |> mutate(set = title, seasons = lab)
  }
}
VS <- c("ours_noqb", "last_xepa", "last_margin", "fte_elo", "fte_qb", "nfelo")
run(G |> filter(week == 1), "Test 1: week-1 games",
    c("home_only", "ours", "blend1", TEAM[-1], "spread_quoted"),
    c(map(VS, \(b) c("ours", b)), list(c("ours", "spread_quoted"), c("blend1", "ours"), c("blend1", "spread_quoted"), c("fte_qb", "fte_elo"))))
run(G, "Test 2: preseason rating held fixed, weeks 1–17",
    c("home_only", TEAM, "ours_gameqb"), c(map(VS, \(b) c("ours", b)), list(c("fte_qb", "fte_elo"), c("ours_gameqb", "ours"))))
write_parquet(bind_rows(PTS), file.path(PROJ_ROOT, "data", "processed", "preseason_compare_dev.parquet"))
cli::cli_alert_success("Wrote preseason_compare_dev.parquet")
