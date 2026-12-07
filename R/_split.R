# =============================================================================
# _split.R
# Shared train / validation / test definitions. Sourced by 06_validation.R and
# 07_components.R so the split can only be changed in one place.
#
# Season split (60 / 20 / 20, chronological, whole seasons):
#   DEV_SEASONS  = 2001-2015  — all experimentation
#   VAL_SEASONS  = 2016-2020  — periodic check of baseline + best only
#   TEST_SEASONS = 2021-2026  — LOCKED; never loaded during development.
#                  2026 added 2026-12-07 (user decision): never ingested or
#                  looked at during development, scored once with 2021-2025.
#                  2027 on = live forward tests.
#
# Within-season split (per team, game-based):
#   Holdout: each team's last HOLDOUT_GAMES regular-season games
#   Train  : games that are not a holdout game for EITHER team
# =============================================================================

DEV_SEASONS   <- 2001:2015
VAL_SEASONS   <- 2016:2020
TEST_SEASONS  <- 2021:2026
HOLDOUT_GAMES <- 4L

#' Label each team's games as train or holdout.
#'
#' @param schedules  schedules.parquet rows (REG season, already filtered to
#'                   the seasons in use)
#' @param game_dates tibble(game_id, game_date) from pbp, used to order games
#' @return list(team_games, train_game_ids)
#'   team_games: one row per (team, game): season, game_id, week, team,
#'               margin (team perspective), game_num, n_games, is_holdout
#'   train_game_ids: games that are train games for both teams
label_games <- function(schedules, game_dates) {
  schedules <- schedules |> filter(!is.na(result))

  team_games <- bind_rows(
    schedules |> transmute(season, game_id, week, team = home_team, margin =  result),
    schedules |> transmute(season, game_id, week, team = away_team, margin = -result)
  ) |>
    left_join(game_dates, by = "game_id") |>
    group_by(season, team) |>
    mutate(
      game_num   = rank(paste(game_date, week), ties.method = "first"),
      n_games    = n(),
      is_holdout = game_num > n_games - HOLDOUT_GAMES
    ) |>
    ungroup()

  train_game_ids <- team_games |>
    group_by(game_id) |>
    filter(!any(is_holdout)) |>
    ungroup() |>
    distinct(game_id) |>
    pull(game_id)

  list(team_games = team_games, train_game_ids = train_game_ids)
}
