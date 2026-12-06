# =============================================================================
# 06_validation.R
# Within-season train/holdout validation of adjusted EPA model choices
#
# Within-season design (game-based, per team):
#   Holdout: each team's last HOLDOUT_GAMES regular-season games
#            (12 train / 4 holdout in 16-game seasons, 13 / 4 in 17-game seasons)
#   Train  : all games that are not a holdout game for EITHER team, so no
#            holdout play ever enters the opponent-adjustment fit
#
# Season split (60 / 20 / 20, chronological, whole seasons):
#   DEV_SEASONS  = 2001-2015  — all experimentation; variants run here only
#   VAL_SEASONS  = 2016-2020  — periodic check of baseline + best (RUN_VAL=1)
#   TEST_SEASONS = 2021-2025  — LOCKED; not even loaded until project end
#
# Targets:
#   Stage 1 (stability): train-period metric vs holdout raw EPA per play
#   Headline preview   : train net rating (off + def) vs holdout point margin/game
#
# Significance: stratified bootstrap (resample teams within season, recompute
# every variant on the same resample) gives a paired CI on each variant's
# delta vs baseline.
#
# Fumble / sack / INT normalization constants are computed from DEV seasons
# only, so nothing about VAL or TEST leaks into the adjustments.
#
# Inputs:  data/processed/pbp_clean.parquet, data/raw/schedules.parquet
# Outputs: prints correlation tables; no files written
# =============================================================================

library(tidyverse)
library(arrow)
library(fixest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
setwd(PROJ_ROOT)

PROC_DIR <- file.path(PROJ_ROOT, "data", "processed")

HOLDOUT_GAMES <- 4L   # each team's last 4 regular-season games
N_BOOT        <- 2000L
RUN_VAL       <- Sys.getenv("RUN_VAL") == "1"

# Three-way chronological season split (60 / 20 / 20)
DEV_SEASONS  <- 2001:2015   # all variant experimentation
VAL_SEASONS  <- 2016:2020   # periodic sanity check (baseline + best only)
TEST_SEASONS <- 2021:2025   # LOCKED — do not evaluate until project end

# Ridge shrinkage constants (same as 03_opp_adjustments.R)
# Note: with only 13 games of data these will shrink slightly harder, which is
# appropriate — smaller samples deserve more shrinkage toward the mean.
K_RIDGE_PASS <- 100L
K_RIDGE_RUSH <-  70L
K_RIDGE_ST   <-  30L

# =============================================================================
# Fumble normalization
#
# expected_epa = epa_saved * p_recover + epa_lost * (1 - p_recover)
# flat50 uses 0.5/0.5 weights; by_type uses empirical per-type recovery rates.
# FUMBLE_NORMS is computed from DEV seasons in the "Load data" section.
#
# Only scrimmage fumbles adjusted here (pass + rush phase).
# Special teams fumbles affect ST EPA and are handled separately.
# =============================================================================

#' Classify scrimmage fumble type for each play.
#' Returns NA for non-fumble plays and special-teams fumbles.
classify_fumble_type <- function(pbp) {
  pbp |>
    mutate(
      fumble_type = case_when(
        coalesce(fumble, 0L) != 1L                             ~ NA_character_,
        phase == "special_teams"                               ~ NA_character_,
        coalesce(sack, 0L) == 1L                               ~ "sack_strip",
        coalesce(qb_scramble, 0L) == 1L                        ~ "qb_scramble",
        play_type == "pass" & coalesce(incomplete_pass, 0L) == 0L ~ "pass_reception",
        play_type == "run"                                     ~ "rush_carry",
        TRUE                                                   ~ NA_character_
      )
    )
}

#' Replace actual EPA on fumble plays with expected EPA.
#' variant: "flat50"   — 50/50 recovery weights
#'          "by_type"  — empirical per-type recovery rates
normalize_fumbles <- function(pbp, variant = "by_type") {
  col_expected <- if (variant == "flat50") "expected_epa_flat" else "expected_epa_type"
  lookup <- FUMBLE_NORMS |> select(fumble_type, expected_epa = all_of(col_expected))

  pbp |>
    classify_fumble_type() |>
    left_join(lookup, by = "fumble_type") |>
    mutate(epa = if_else(!is.na(fumble_type), expected_epa, epa)) |>
    select(-fumble_type, -expected_epa)
}

# =============================================================================
# Play-level EPA calibration helpers
# =============================================================================

#' Cap EPA at ±cap_val for rushes only, passes only, or all plays.
#' target: "rush", "pass", "all"
cap_epa <- function(pbp, cap_val, target = "all") {
  pbp |>
    mutate(epa = case_when(
      target == "rush" & phase == "rush" ~ pmax(pmin(epa, cap_val), -cap_val),
      target == "pass" & phase == "pass" ~ pmax(pmin(epa, cap_val), -cap_val),
      target == "all"                    ~ pmax(pmin(epa, cap_val), -cap_val),
      TRUE                               ~ epa
    ))
}

#' Discount the YAC component of pass EPA.
#' discount: fraction of yac_epa to KEEP (1.0 = no change, 0.0 = air yards only)
#' normalize_yac: if TRUE, replace yac_epa with xyac_epa (expected YAC)
discount_yac <- function(pbp, discount = 0.5, normalize_yac = FALSE) {
  pbp |>
    mutate(
      .yac_component = if (normalize_yac) coalesce(xyac_epa, yac_epa) else yac_epa,
      epa = if_else(
        phase == "pass" & !is.na(air_epa) & !is.na(.yac_component),
        air_epa + discount * .yac_component,
        epa
      )
    ) |>
    select(-.yac_component)
}

#' Normalize sack EPA: replace each sack's EPA with the average sack EPA.
#' AVG_SACK_EPA is computed from DEV seasons in the "Load data" section.
normalize_sacks <- function(pbp) {
  pbp |>
    mutate(epa = if_else(coalesce(sack, 0L) == 1L, AVG_SACK_EPA, epa))
}

#' Normalize interception EPA using completion probability (cp).
#' For each interception, blend actual EPA with expected EPA:
#'   adj_epa = cp * avg_completion_epa + (1 - cp) * actual_int_epa
#' This regresses toward the mean more for high-cp throws (unexpected INT)
#' and less for low-cp throws (expected INT).
#'
#' AVG_COMPLETION_EPA / AVG_INT_EPA are computed from DEV seasons in the
#' "Load data" section. Only applies to plays with cp available.

#' Normalize INT EPA to flat average (like sack normalization).
#' Removes return-distance luck while keeping "threw an INT" penalty.
normalize_int_flat <- function(pbp) {
  pbp |>
    mutate(epa = if_else(coalesce(interception, 0L) == 1L, AVG_INT_EPA, epa))
}

normalize_int_cp <- function(pbp) {
  pbp |>
    mutate(
      epa = if_else(
        coalesce(interception, 0L) == 1L & !is.na(cp),
        cp * AVG_COMPLETION_EPA + (1 - cp) * epa,   # blend toward expected
        epa
      )
    )
}

# =============================================================================
# Load data
# =============================================================================

cli::cli_h1("Loading data")

# TEST seasons are never loaded during development.
LOAD_SEASONS <- c(DEV_SEASONS, VAL_SEASONS)

pbp <- arrow::open_dataset(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% LOAD_SEASONS) |>
  collect()

cli::cli_alert_info("Loaded {nrow(pbp)} plays across seasons {min(pbp$season)}-{max(pbp$season)}")

# -----------------------------------------------------------------------------
# Normalization constants — DEV seasons only
# -----------------------------------------------------------------------------

dev_scrim <- pbp |>
  filter(season %in% DEV_SEASONS, !is.na(epa), phase %in% c("pass", "rush"))

FUMBLE_NORMS <- dev_scrim |>
  classify_fumble_type() |>
  filter(!is.na(fumble_type)) |>
  group_by(fumble_type) |>
  summarise(
    n         = n(),
    p_recover = 1 - mean(coalesce(fumble_lost, 0L) == 1L),
    epa_saved = mean(epa[coalesce(fumble_lost, 0L) == 0L]),
    epa_lost  = mean(epa[coalesce(fumble_lost, 0L) == 1L]),
    .groups   = "drop"
  ) |>
  mutate(
    expected_epa_type = epa_saved * p_recover + epa_lost * (1 - p_recover),
    expected_epa_flat = 0.5 * epa_saved + 0.5 * epa_lost
  )

AVG_SACK_EPA       <- mean(dev_scrim$epa[coalesce(dev_scrim$sack, 0L) == 1L])
AVG_INT_EPA        <- mean(dev_scrim$epa[coalesce(dev_scrim$interception, 0L) == 1L])
AVG_COMPLETION_EPA <- mean(dev_scrim$epa[coalesce(dev_scrim$complete_pass, 0L) == 1L])
rm(dev_scrim)

cli::cli_h2("Normalization constants (DEV {min(DEV_SEASONS)}-{max(DEV_SEASONS)})")
print(FUMBLE_NORMS |> mutate(across(where(is.double), \(x) round(x, 3))))
cli::cli_alert_info(
  "AVG_SACK_EPA = {round(AVG_SACK_EPA, 3)}, AVG_INT_EPA = {round(AVG_INT_EPA, 3)}, AVG_COMPLETION_EPA = {round(AVG_COMPLETION_EPA, 3)}"
)

# -----------------------------------------------------------------------------
# Game-based train / holdout labels
#   team_games: one row per (team, game) with that team's holdout flag and
#               point margin from the team's perspective.
#   A game enters the training fit only if it is a train game for BOTH teams.
# -----------------------------------------------------------------------------

schedules <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% LOAD_SEASONS, !is.na(result))

game_dates <- pbp |> distinct(game_id, game_date)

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

pbp <- pbp |> mutate(is_train_game = game_id %in% train_game_ids)

cli::cli_alert_info(
  "Train games: {length(train_game_ids)}; team-games in holdout: {sum(team_games$is_holdout)}"
)

# =============================================================================
# Helpers (identical to 03_opp_adjustments.R)
# =============================================================================

fe_tibble <- function(mod, fe_name, col_name) {
  if (is.null(mod)) return(tibble(team = character(), !!col_name := numeric()))
  fe <- fixest::fixef(mod, notes = FALSE)[[fe_name]]
  tibble(team = names(fe), !!col_name := fe - mean(fe, na.rm = TRUE))
}

apply_ridge <- function(fe_df, col, n_df, n_col, k) {
  fe_df |>
    left_join(n_df |> select(team, .n = all_of(n_col)), by = "team") |>
    mutate(!!sym(col) := !!sym(col) * coalesce(.n, 0L) / (coalesce(.n, 0L) + k)) |>
    select(-.n)
}

# =============================================================================
# Play adjustment dispatcher
#
# play_adj values:
#   "none"         — no adjustment (baseline)
#   "rush_cap_3"   — cap rush EPA at ±3
#   "rush_cap_4"   — cap rush EPA at ±4
#   "rush_cap_5"   — cap rush EPA at ±5
#   "yac_disc_50"  — discount YAC component to 50%
#   "yac_disc_0"   — air yards EPA only (drop YAC entirely)
#   "yac_expected" — replace YAC EPA with expected YAC EPA (xyac_epa)
#   "sack_norm"    — normalize all sack EPA to league average
#   "int_cp"       — blend INT EPA with expected EPA using cp (2016+ only)
# =============================================================================

apply_play_adj <- function(pbp, play_adj) {
  # Accept a character vector — apply each adjustment in sequence
  for (adj in play_adj) {
    pbp <- switch(adj,
      "none"         = pbp,
      "rush_cap_3"   = cap_epa(pbp, 3,  target = "rush"),
      "rush_cap_4"   = cap_epa(pbp, 4,  target = "rush"),
      "rush_cap_5"   = cap_epa(pbp, 5,  target = "rush"),
      "yac_disc_50"  = discount_yac(pbp, discount = 0.5,  normalize_yac = FALSE),
      "yac_disc_0"   = discount_yac(pbp, discount = 0.0,  normalize_yac = FALSE),
      "yac_expected" = discount_yac(pbp, discount = 1.0,  normalize_yac = TRUE),
      "sack_norm"    = normalize_sacks(pbp),
      "int_cp"       = normalize_int_cp(pbp),
      "int_flat"     = normalize_int_flat(pbp),
      stop("Unknown play_adj: ", adj)
    )
  }
  pbp
}

# =============================================================================
# Play filter functions — return logical vector (TRUE = keep the play)
# Applied AFTER play-level EPA adjustments, BEFORE feols
# =============================================================================

filter_no_hail_mary <- function(d) {
  # Exclude end-of-half desperation passes (<=15s remaining in half)
  !(coalesce(d$pass_attempt, 0L) == 1L & d$half_seconds_remaining <= 15)
}

filter_no_ot <- function(d) {
  # Exclude overtime plays (qtr >= 5 in nflfastR)
  d$qtr <= 4
}

filter_no_penalty <- function(d) {
  # Exclude plays where any penalty occurred
  coalesce(d$penalty, 0L) == 0L
}

# =============================================================================
# Play weight functions — return numeric vector, one weight per play
# Applied AFTER filters, as the `weights` argument to feols
# =============================================================================

# Exponential recency decay: recent weeks get higher weight
# decay=0.05 → week 1 gets ~0.55 weight relative to the last training week
wt_ema_soft <- function(d) {
  max_wk <- max(d$week, na.rm = TRUE)
  exp(-0.05 * pmax(0, max_wk - d$week))
}

# decay=0.10 → week 1 gets ~0.30 weight relative to the last training week
wt_ema_med <- function(d) {
  max_wk <- max(d$week, na.rm = TRUE)
  exp(-0.10 * pmax(0, max_wk - d$week))
}

# 3rd down plays get double weight (truer scheme/personnel signal)
wt_down3_x2 <- function(d) {
  if_else(coalesce(d$down, 0L) == 3L, 2.0, 1.0)
}

# =============================================================================
# Core: adjusted EPA on a subset of plays
#
# Parameters:
#   season_pbp           : PBP for one season (all weeks)
#   szn                  : season year (integer)
#   exclude_garbage_time : if TRUE, drop is_garbage plays from offense/defense
#   play_adj             : play-level EPA adjustment (see apply_play_adj)
#   Training plays are those in games flagged is_train_game.
# =============================================================================

adjust_season_val <- function(season_pbp, szn,
                              exclude_garbage_time = FALSE,
                              fumble_norm  = "none",  # "none", "flat50", "by_type"
                              play_adj     = "none",  # string or character vector
                              weight_fn    = NULL,    # function(d) → numeric weight vector
                              filter_fn    = NULL) {  # function(d) → logical keep vector

  train_pbp <- season_pbp |> filter(is_train_game)

  if (fumble_norm != "none") {
    train_pbp <- normalize_fumbles(train_pbp, variant = fumble_norm)
  }

  train_pbp <- apply_play_adj(train_pbp, play_adj)

  pbp_off <- train_pbp |> filter(epa_valid, phase %in% c("pass", "rush"))
  if (exclude_garbage_time) pbp_off <- pbp_off |> filter(!is_garbage)
  if (!is.null(filter_fn))  pbp_off <- pbp_off |> filter(filter_fn(pbp_off))

  pbp_pass <- pbp_off |> filter(phase == "pass")
  pbp_rush <- pbp_off |> filter(phase == "rush")
  pbp_st   <- train_pbp |> filter(epa_valid, phase == "special_teams")

  if (nrow(pbp_off) < 50) return(NULL)

  pbp_off  <- pbp_off  |> mutate(is_home = as.integer(posteam_type == "home"))
  pbp_pass <- pbp_pass |> mutate(is_home = as.integer(posteam_type == "home"))
  pbp_rush <- pbp_rush |> mutate(is_home = as.integer(posteam_type == "home"))

  # Play counts for ridge shrinkage
  off_counts <- pbp_off |>
    group_by(team = posteam) |>
    summarise(
      n_pass = sum(phase == "pass"),
      n_rush = sum(phase == "rush"),
      n_off  = n(),
      w_pass = n_pass / n_off,
      w_rush = n_rush / n_off,
      .groups = "drop"
    )

  def_counts <- pbp_off |>
    group_by(team = defteam) |>
    summarise(
      n_pass_def = sum(phase == "pass"),
      n_rush_def = sum(phase == "rush"),
      .groups = "drop"
    )

  league_w_pass <- nrow(pbp_pass) / nrow(pbp_off)
  league_w_rush <- 1 - league_w_pass

  # Apply weights if specified
  if (!is.null(weight_fn)) {
    pbp_off  <- pbp_off  |> mutate(.wt = weight_fn(pbp_off))
    pbp_pass <- pbp_pass |> mutate(.wt = weight_fn(pbp_pass))
    pbp_rush <- pbp_rush |> mutate(.wt = weight_fn(pbp_rush))
    wt_formula <- ~.wt
  } else {
    wt_formula <- NULL
  }

  run_feols <- function(dat, wt) {
    tryCatch(
      fixest::feols(epa ~ is_home | posteam + defteam,
                    data = dat, weights = wt, cluster = ~game_id,
                    warn = FALSE, notes = FALSE),
      error = function(e) NULL
    )
  }

  mod_all  <- run_feols(pbp_off,  wt_formula)
  mod_pass <- run_feols(pbp_pass, wt_formula)
  mod_rush <- run_feols(pbp_rush, wt_formula)

  off_pass_fe <- fe_tibble(mod_pass, "posteam", "off_pred_pass") |>
    apply_ridge("off_pred_pass", off_counts, "n_pass", K_RIDGE_PASS)
  off_rush_fe <- fe_tibble(mod_rush, "posteam", "off_pred_rush") |>
    apply_ridge("off_pred_rush", off_counts, "n_rush", K_RIDGE_RUSH)
  def_pass_fe <- fe_tibble(mod_pass, "defteam", "def_pred_pass_raw") |>
    apply_ridge("def_pred_pass_raw", def_counts, "n_pass_def", K_RIDGE_PASS) |>
    mutate(def_pred_pass = -def_pred_pass_raw) |> select(-def_pred_pass_raw)
  def_rush_fe <- fe_tibble(mod_rush, "defteam", "def_pred_rush_raw") |>
    apply_ridge("def_pred_rush_raw", def_counts, "n_rush_def", K_RIDGE_RUSH) |>
    mutate(def_pred_rush = -def_pred_rush_raw) |> select(-def_pred_rush_raw)

  teams <- season_pbp |> filter(!is.na(posteam)) |> distinct(team = posteam)

  teams |>
    left_join(off_counts |> select(team, w_pass, w_rush), by = "team") |>
    left_join(off_pass_fe,  by = "team") |>
    left_join(off_rush_fe,  by = "team") |>
    left_join(def_pass_fe,  by = "team") |>
    left_join(def_rush_fe,  by = "team") |>
    mutate(
      season = szn,
      off_pred_epa = coalesce(w_pass, league_w_pass) * coalesce(off_pred_pass, 0) +
                   coalesce(w_rush, league_w_rush) * coalesce(off_pred_rush, 0),
      def_pred_epa = league_w_pass * coalesce(def_pred_pass, 0) +
                   league_w_rush  * coalesce(def_pred_rush, 0)
    ) |>
    select(season, team, off_pred_epa, def_pred_epa, off_pred_pass, def_pred_pass)
}

# =============================================================================
# Holdout: each team's last HOLDOUT_GAMES games
#   - raw EPA per play (offense by posteam, defense by defteam), no filters
#   - point margin per game
# =============================================================================

compute_holdout <- function(season_pbp, szn) {

  tg_hold <- team_games |> filter(season == szn, is_holdout)

  scrim <- season_pbp |> filter(epa_valid, phase %in% c("pass", "rush"))

  off_pbp <- scrim |>
    semi_join(tg_hold, by = c("game_id", "posteam" = "team"))
  def_pbp <- scrim |>
    semi_join(tg_hold, by = c("game_id", "defteam" = "team"))

  if (nrow(off_pbp) < 20) return(NULL)

  margin_holdout <- tg_hold |>
    group_by(team) |>
    summarise(holdout_margin = mean(margin), holdout_n_games = n(), .groups = "drop")

  off_holdout <- off_pbp |>
    group_by(team = posteam) |>
    summarise(
      holdout_off_epa       = mean(epa, na.rm = TRUE),
      holdout_off_pass_epa  = mean(epa[phase == "pass"], na.rm = TRUE),
      holdout_n_off         = n(),
      .groups = "drop"
    )

  # Defense: flip sign (positive = good defense)
  def_holdout <- def_pbp |>
    group_by(team = defteam) |>
    summarise(
      holdout_def_epa = -mean(epa, na.rm = TRUE),
      holdout_n_def   = n(),
      .groups = "drop"
    )

  full_join(off_holdout, def_holdout, by = "team") |>
    left_join(margin_holdout, by = "team") |>
    mutate(season = szn)
}

# =============================================================================
# Raw train-period EPA and point margin (no opponent adjustment — naive baselines)
# =============================================================================

compute_raw_train <- function(season_pbp, szn) {

  train_pbp <- season_pbp |>
    filter(is_train_game, epa_valid, phase %in% c("pass", "rush"))

  off <- train_pbp |>
    group_by(team = posteam) |>
    summarise(raw_off_epa = mean(epa, na.rm = TRUE), .groups = "drop")

  def <- train_pbp |>
    group_by(team = defteam) |>
    summarise(raw_def_epa = -mean(epa, na.rm = TRUE), .groups = "drop")

  margin <- team_games |>
    filter(season == szn, game_id %in% train_game_ids) |>
    group_by(team) |>
    summarise(train_margin = mean(margin), train_n_games = n(), .groups = "drop")

  full_join(off, def, by = "team") |>
    left_join(margin, by = "team") |>
    mutate(season = szn)
}

# =============================================================================
# Run all variants across all seasons
# =============================================================================

cli::cli_h1("Running validation — DEV seasons ({min(DEV_SEASONS)}-{max(DEV_SEASONS)})")

seasons_available <- pbp |> distinct(season) |> pull(season) |> sort()

# All variant experiments run on DEV only
seasons_to_run <- intersect(DEV_SEASONS, seasons_available)

# =============================================================================
# Variants to run
#
# Each entry: sfx (name), fum (fumble norm), adj (play adj, vector ok),
#             wt (weight fn, optional), flt (filter fn, optional)
#
# Confirmed bad from prior runs (not re-run here):
#   rush_cap3/4/5  — marginal or negative, not worth iteration
#   yac_disc50/0   — large negative (strips real YAC signal)
#   yac_xpct       — large negative (situation neutral, loses field position)
# =============================================================================

VARIANTS <- list(
  # --- Reference anchors ---
  list(sfx = "baseline",    fum = "none",    adj = "none"),
  list(sfx = "fum_sack",    fum = "by_type", adj = "sack_norm"),    # best to date

  # --- Individual components of fum_sack (for decomposition) ---
  list(sfx = "fum_type",    fum = "by_type", adj = "none"),
  list(sfx = "sack_norm",   fum = "none",    adj = "sack_norm"),

  # --- INT normalization ---
  list(sfx = "int_cp",      fum = "none",    adj = "int_cp"),        # cp-weighted blend
  list(sfx = "int_flat",    fum = "none",    adj = "int_flat"),       # flat avg (like sack_norm)

  # --- Play exclusions ---
  list(sfx = "hail_mary_x", fum = "none",    adj = "none",           flt = filter_no_hail_mary),
  list(sfx = "ot_excl",     fum = "none",    adj = "none",           flt = filter_no_ot),
  list(sfx = "no_penalty",  fum = "none",    adj = "none",           flt = filter_no_penalty),

  # --- Recency weighting ---
  list(sfx = "ema_soft",    fum = "none",    adj = "none",           wt = wt_ema_soft),
  list(sfx = "ema_med",     fum = "none",    adj = "none",           wt = wt_ema_med),

  # --- Down weighting ---
  list(sfx = "down3_x2",    fum = "none",    adj = "none",           wt = wt_down3_x2),

  # --- Stacks: fum_sack base + each new feature ---
  list(sfx = "fs_ema",      fum = "by_type", adj = "sack_norm",      wt = wt_ema_soft),
  list(sfx = "fs_int",      fum = "by_type", adj = c("sack_norm", "int_flat")),
  list(sfx = "fs_hm",       fum = "by_type", adj = "sack_norm",      flt = filter_no_hail_mary),
  list(sfx = "fs_d3",       fum = "by_type", adj = "sack_norm",      wt = wt_down3_x2)
)

results <- map(seasons_to_run, function(szn) {
  szn_pbp <- pbp |> filter(season == szn)
  holdout  <- compute_holdout(szn_pbp, szn)
  raw      <- compute_raw_train(szn_pbp, szn)
  if (is.null(holdout)) return(NULL)

  variant_results <- map(VARIANTS, function(v) {
    res <- adjust_season_val(szn_pbp, szn,
                             fumble_norm = v$fum,
                             play_adj    = v$adj,
                             weight_fn   = v[["wt"]],
                             filter_fn   = v[["flt"]])
    if (is.null(res)) return(NULL)
    res |>
      select(season, team,
             !!paste0(v$sfx, "_off") := off_pred_epa,
             !!paste0(v$sfx, "_def") := def_pred_epa)
  }) |>
    compact() |>
    reduce(full_join, by = c("season", "team"))

  holdout |>
    left_join(raw, by = c("season", "team")) |>
    left_join(variant_results, by = c("season", "team"))
}) |>
  compact() |>
  bind_rows()

cli::cli_alert_info("Validation data: {nrow(results)} team-seasons across {n_distinct(results$season)} seasons")

# =============================================================================
# Scoring helpers
#
# score_variants(): for a results table, returns one row per variant with
#   r_off    — train off metric vs holdout off EPA/play     (stage 1)
#   r_def    — train def metric vs holdout def EPA/play     (stage 1)
#   r_margin — train net (off + def) vs holdout margin/game (headline preview)
# Each r is computed within season, then averaged across seasons.
#
# boot_deltas(): stratified bootstrap (teams resampled within season, same
# resample for every variant) → paired CI on each variant's delta vs baseline.
# =============================================================================

# Predictor columns: c(name = c(off_col, def_col))
build_predictors <- function(sfxs) {
  preds <- list(raw = c("raw_off_epa", "raw_def_epa"))
  for (s in sfxs) preds[[s]] <- c(paste0(s, "_off"), paste0(s, "_def"))
  preds
}

# Matrix of per-season, per-variant correlations for one target.
# idx_by_season: list of row-index vectors (one per season) into `d`
season_cors <- function(d, idx_by_season, preds, target) {
  sapply(names(preds), function(nm) {
    p <- preds[[nm]]
    x <- switch(target,
      off    = d[[p[1]]],
      def    = d[[p[2]]],
      margin = d[[p[1]]] + d[[p[2]]]
    )
    y <- switch(target,
      off    = d$holdout_off_epa,
      def    = d$holdout_def_epa,
      margin = d$holdout_margin
    )
    vapply(idx_by_season, function(i) cor(x[i], y[i], use = "complete.obs"), numeric(1))
  })
}

score_and_boot <- function(d, preds, baseline = "baseline", n_boot = N_BOOT, seed = 2026) {
  d <- d |> filter(!is.na(holdout_off_epa), !is.na(holdout_def_epa), !is.na(holdout_margin))
  idx <- split(seq_len(nrow(d)), d$season)

  targets <- c("off", "def", "margin")

  point <- map_dfr(targets, function(tg) {
    m <- season_cors(d, idx, preds, tg)
    tibble(target = tg, variant = colnames(m), mean_r = colMeans(m))
  })

  set.seed(seed)
  boot <- map_dfr(seq_len(n_boot), function(b) {
    idx_b <- lapply(idx, function(i) sample(i, length(i), replace = TRUE))
    map_dfr(targets, function(tg) {
      m <- colMeans(season_cors(d, idx_b, preds, tg))
      tibble(b = b, target = tg, variant = names(m), delta = m - m[[baseline]])
    })
  })

  ci <- boot |>
    group_by(target, variant) |>
    summarise(
      ci_lo  = quantile(delta, 0.025),
      ci_hi  = quantile(delta, 0.975),
      p_gt_0 = mean(delta > 0),
      .groups = "drop"
    )

  point |>
    group_by(target) |>
    mutate(delta = mean_r - mean_r[variant == baseline]) |>
    ungroup() |>
    left_join(ci, by = c("target", "variant"))
}

print_scores <- function(scores, title) {
  cli::cli_h2(title)
  for (tg in c("off", "def", "margin")) {
    lbl <- switch(tg,
      off    = "Offense: train metric → holdout off EPA/play",
      def    = "Defense: train metric → holdout def EPA/play",
      margin = "Net (off + def) → holdout point margin/game"
    )
    cli::cli_h3(lbl)
    scores |>
      filter(target == tg) |>
      arrange(desc(mean_r)) |>
      transmute(variant,
                mean_r = round(mean_r, 4),
                delta  = round(delta, 4),
                ci_95  = sprintf("[%+.4f, %+.4f]", ci_lo, ci_hi),
                p_gt_0 = round(p_gt_0, 3)) |>
      print(n = Inf)
  }
}

# =============================================================================
# Results — DEV
# =============================================================================

cli::cli_h1("DEV results (train: all but last {HOLDOUT_GAMES} games → holdout: last {HOLDOUT_GAMES} games)")
cli::cli_alert_info("r = within-season Pearson r, averaged over {n_distinct(results$season)} seasons")
cli::cli_alert_info("delta / ci_95 / p_gt_0 vs baseline from {N_BOOT} stratified bootstrap resamples")

variant_sfxs <- map_chr(VARIANTS, "sfx")
preds        <- build_predictors(variant_sfxs)

# Naive benchmark: train-period point margin predicting holdout margin
naive_margin_r <- results |>
  filter(!is.na(holdout_margin), !is.na(train_margin)) |>
  group_by(season) |>
  summarise(r = cor(train_margin, holdout_margin), .groups = "drop") |>
  summarise(mean(r)) |>
  pull()
cli::cli_alert_info("Benchmark: train point margin → holdout point margin, mean r = {round(naive_margin_r, 4)}")

dev_scores <- score_and_boot(results, preds)
print_scores(dev_scores, "DEV seasons {min(DEV_SEASONS)}-{max(DEV_SEASONS)}")

# =============================================================================
# VAL check: baseline + best DEV variant (opt-in with RUN_VAL=1)
#
# Run sparingly. Purpose: confirm DEV results generalize to unseen seasons.
# Run baseline + the top variant only — do not iterate on VAL.
# =============================================================================

if (!RUN_VAL) {
  cli::cli_alert_info("VAL ({min(VAL_SEASONS)}-{max(VAL_SEASONS)}) skipped. Set RUN_VAL=1 to run baseline + best DEV variant.")
} else {
  cli::cli_h1("VAL check ({min(VAL_SEASONS)}-{max(VAL_SEASONS)}) — baseline + best DEV variant only")
  cli::cli_alert_warning("VAL is a one-way door: results seen here cannot be unseen. Use sparingly.")

  # Best DEV variant by holdout-margin r (the headline target)
  top_sfx <- dev_scores |>
    filter(target == "margin", variant %in% variant_sfxs) |>
    slice_max(mean_r, n = 1) |>
    pull(variant)

  val_variants <- unique(c("baseline", top_sfx))
  val_variants <- VARIANTS[map_chr(VARIANTS, "sfx") %in% val_variants]

  val_results <- map(intersect(VAL_SEASONS, seasons_available), function(szn) {
    szn_pbp <- pbp |> filter(season == szn)
    holdout <- compute_holdout(szn_pbp, szn)
    raw     <- compute_raw_train(szn_pbp, szn)
    if (is.null(holdout)) return(NULL)

    variant_results <- map(val_variants, function(v) {
      res <- adjust_season_val(szn_pbp, szn,
                               fumble_norm = v$fum,
                               play_adj    = v$adj,
                               weight_fn   = v[["wt"]],
                               filter_fn   = v[["flt"]])
      if (is.null(res)) return(NULL)
      res |> select(season, team,
                    !!paste0(v$sfx, "_off") := off_pred_epa,
                    !!paste0(v$sfx, "_def") := def_pred_epa)
    }) |> compact() |> reduce(full_join, by = c("season", "team"))

    holdout |>
      left_join(raw, by = c("season", "team")) |>
      left_join(variant_results, by = c("season", "team"))
  }) |> compact() |> bind_rows()

  cli::cli_alert_info("Top DEV variant: {top_sfx}")
  val_scores <- score_and_boot(val_results, build_predictors(map_chr(val_variants, "sfx")))
  print_scores(val_scores, "VAL seasons {min(VAL_SEASONS)}-{max(VAL_SEASONS)}")
}

# =============================================================================
# TEST seasons (2021-2025) — LOCKED
# =============================================================================
#
# Not loaded during development (see LOAD_SEASONS). At project end, add
# TEST_SEASONS to LOAD_SEASONS once, run baseline + the chosen production
# variant, report r, and stop iterating.
