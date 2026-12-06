# =============================================================================
# 12_dev_cache.R
# One wide play table for DEV seasons (2001-2015) for hypothesis testing
# (H_SPLIT=VAL with RUN_VAL=1: VAL seasons → val_plays.parquet):
# pbp_clean rows with EPA (the baseline's play set) plus extra raw nflverse
# columns joined by (game_id, play_id). Regular season only.
#
# Output: data/processed/dev_plays.parquet
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow); library(cli) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
SPLIT <- Sys.getenv("H_SPLIT", "DEV")
if (SPLIT == "VAL" && Sys.getenv("RUN_VAL") != "1") stop("H_SPLIT=VAL requires RUN_VAL=1")
SEASONS <- if (SPLIT == "VAL") VAL_SEASONS else DEV_SEASONS
OUT <- if (SPLIT == "VAL") "val_plays.parquet" else "dev_plays.parquet"

EXTRA <- c("shotgun", "no_huddle", "xpass", "pass_oe", "success", "vegas_wp", "spread_line",
           "total_line", "td_prob", "fg_prob", "fixed_drive", "fixed_drive_result", "drive",
           "qb_hit", "tackled_for_loss", "fumble_forced", "first_down", "temp", "wind",
           "div_game", "xyac_mean_yardage", "series", "series_success", "pass_location",
           "pass_length", "run_location", "run_gap", "posteam_timeouts_remaining",
           "defteam_timeouts_remaining", "penalty_team", "first_down_penalty", "goal_to_go",
           "punt_inside_twenty", "punt_fair_catch", "drive_play_count",
           "drive_start_yard_line", "sack_player_id", "interception_player_id",
           "fumble_recovery_1_team", "home_coach", "away_coach", "stadium_id",
           "drive_ended_with_score", "ydsnet", "yards_after_catch")

clean <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% SEASONS) |>
  collect() |>
  filter(!is.na(epa), !is.na(posteam), !is.na(defteam))

extra <- map_dfr(SEASONS, function(s) {
  read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)),
               col_select = any_of(c("game_id", "play_id", EXTRA))) |>
    mutate(across(any_of(c("temp", "wind")), as.double))
})
dup <- setdiff(intersect(names(extra), names(clean)), c("game_id", "play_id"))
dev <- clean |> left_join(extra |> select(-all_of(dup)), by = c("game_id", "play_id"))
stopifnot(nrow(dev) == nrow(clean))

write_parquet(dev, file.path(PROJ_ROOT, "data", "processed", OUT))
cli::cli_alert_success("{OUT}: {nrow(dev)} plays × {ncol(dev)} cols; missing extras: {paste(setdiff(EXTRA, names(dev)), collapse = ', ')}")
