# =============================================================================
# 06_validation.R
# Within-season train/holdout validation of adjusted EPA model choices
#
# Design:
#   Train  : weeks 1-TRAIN_CUTOFF  (opponent-adjusted EPA computed here)
#   Holdout: weeks (TRAIN_CUTOFF+1)-17 (raw EPA per play, no adjustment)
#
# Season split (3-way chronological):
#   DEV_SEASONS  = 2001-2020  — all experimentation; variants run here only
#   VAL_SEASONS  = 2021-2022  — baseline + current best run as a sanity check;
#                               use sparingly to avoid overfitting feature choices
#   TEST_SEASONS = 2023-2025  — LOCKED; not evaluated until project is complete
#
# This prevents overfitting feature selection to any specific holdout window:
# all variant comparisons use DEV only, VAL is a periodic reality check, and
# TEST remains genuinely unseen until the end.
#
# Fumble normalization:
#   Replace actual EPA on fumble plays with expected EPA:
#     expected_epa = epa_saved * p_recover + epa_lost * (1 - p_recover)
#   Constants from full 2010-2025 sample (stable; recompute if range shifts).
#
# Inputs:  data/processed/pbp_clean.parquet
# Outputs: prints correlation table; no files written
# =============================================================================

library(tidyverse)
library(arrow)
library(fixest)
library(cli)

PROJ_ROOT <- "//wsl.localhost/FedoraLinux-44/home/navin/football_ratings"
setwd(PROJ_ROOT)

PROC_DIR <- file.path(PROJ_ROOT, "data", "processed")

TRAIN_CUTOFF <- 13L   # weeks 1-13 train, 14-17 holdout

# Three-way chronological season split
DEV_SEASONS  <- 2001:2020   # all variant experimentation
VAL_SEASONS  <- 2021:2022   # periodic sanity check (baseline + best only)
TEST_SEASONS <- 2023:2025   # LOCKED — do not evaluate until project end

# Ridge shrinkage constants (same as 03_opp_adjustments.R)
# Note: with only 13 games of data these will shrink slightly harder, which is
# appropriate — smaller samples deserve more shrinkage toward the mean.
K_RIDGE_PASS <- 100L
K_RIDGE_RUSH <-  70L
K_RIDGE_ST   <-  30L

# =============================================================================
# Fumble normalization constants
# Source: full 2010-2025 regular-season analysis (10,723 fumble plays)
#
# expected_epa = epa_saved * p_recover + epa_lost * (1 - p_recover)
# flat50 uses 0.5/0.5 weights; by_type uses empirical per-type recovery rates.
#
# Only scrimmage fumbles adjusted here (pass + rush phase).
# Special teams fumbles affect ST EPA and are handled separately.
# =============================================================================

FUMBLE_NORMS <- tibble(
  fumble_type        = c("rush_carry", "sack_strip", "pass_reception", "qb_scramble"),
  # Empirical recovery rates (offense = 1 - fumble_lost rate)
  p_recover          = c(0.564,  0.481,  0.476,  0.565),
  # Conditional mean EPA when offense recovers vs. defense recovers
  epa_saved          = c(-0.685, -1.250,  0.484,  0.233),
  epa_lost           = c(-4.280, -4.450, -3.420, -3.210),
  # Pre-computed expected EPA at empirical recovery rates
  expected_epa_type  = c(-2.252, -2.910, -1.562, -1.264),
  # Pre-computed expected EPA at flat 50/50
  expected_epa_flat  = c(-2.483, -2.850, -1.468, -1.489)
)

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
#' avg_sack_epa estimated from full 2010-2025 data: approximately -2.65
#' (computed below in the data-loading section and stored as a constant)
AVG_SACK_EPA <- -1.45   # mean epa for sack plays, 2010-2025 regular season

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
#' avg_completion_epa ≈ mean EPA of completed passes (from 2010-2025 data)
#' Only applies to seasons with cp data (2016+).
AVG_COMPLETION_EPA <- 0.733  # mean epa on completed passes, 2010-2025
AVG_INT_EPA        <- -3.584 # mean epa on interception plays, 2001-2025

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

pbp <- arrow::read_parquet(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type == "REG")

cli::cli_alert_info("Loaded {nrow(pbp)} plays across seasons {min(pbp$season)}-{max(pbp$season)}")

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
#   train_weeks          : integer vector of weeks to train on
# =============================================================================

adjust_season_val <- function(season_pbp, szn,
                              exclude_garbage_time = FALSE,
                              fumble_norm  = "none",  # "none", "flat50", "by_type"
                              play_adj     = "none",  # string or character vector
                              weight_fn    = NULL,    # function(d) → numeric weight vector
                              filter_fn    = NULL,    # function(d) → logical keep vector
                              train_weeks  = 1:TRAIN_CUTOFF) {

  train_pbp <- season_pbp |> filter(week %in% train_weeks)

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
# Holdout: raw EPA per play in weeks 14-17 (no filters — truly raw)
# =============================================================================

compute_holdout <- function(season_pbp, szn,
                            holdout_weeks = (TRAIN_CUTOFF + 1):17) {

  holdout_pbp <- season_pbp |>
    filter(week %in% holdout_weeks, epa_valid, phase %in% c("pass", "rush"))

  if (nrow(holdout_pbp) < 20) return(NULL)

  off_holdout <- holdout_pbp |>
    group_by(team = posteam) |>
    summarise(
      holdout_off_epa       = mean(epa, na.rm = TRUE),
      holdout_off_pass_epa  = mean(epa[phase == "pass"], na.rm = TRUE),
      holdout_n_off         = n(),
      .groups = "drop"
    )

  # Defense: flip sign (positive = good defense)
  def_holdout <- holdout_pbp |>
    group_by(team = defteam) |>
    summarise(
      holdout_def_epa = -mean(epa, na.rm = TRUE),
      holdout_n_def   = n(),
      .groups = "drop"
    )

  full_join(off_holdout, def_holdout, by = "team") |>
    mutate(season = szn)
}

# =============================================================================
# Raw train-period EPA (no opponent adjustment — the naive baseline)
# =============================================================================

compute_raw_train <- function(season_pbp, szn,
                              train_weeks = 1:TRAIN_CUTOFF) {

  train_pbp <- season_pbp |>
    filter(week %in% train_weeks, epa_valid, phase %in% c("pass", "rush"))

  off <- train_pbp |>
    group_by(team = posteam) |>
    summarise(raw_off_epa = mean(epa, na.rm = TRUE), .groups = "drop")

  def <- train_pbp |>
    group_by(team = defteam) |>
    summarise(raw_def_epa = -mean(epa, na.rm = TRUE), .groups = "drop")

  full_join(off, def, by = "team") |> mutate(season = szn)
}

# =============================================================================
# Run all variants across all seasons
# =============================================================================

cli::cli_h1("Running validation — DEV seasons (2001-2020)")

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
# Results
# =============================================================================

cli::cli_h1("Validation results (train weeks 1-{TRAIN_CUTOFF} → holdout weeks {TRAIN_CUTOFF+1}-17)")
cli::cli_alert_info("Metric: Pearson r with holdout raw EPA per play")

# Build per-season correlations dynamically from VARIANTS list
variant_sfxs <- map_chr(VARIANTS, "sfx")

per_season_list <- results |>
  filter(!is.na(holdout_off_epa), !is.na(holdout_def_epa)) |>
  group_by(season) |>
  group_split()

per_season <- map_dfr(per_season_list, function(d) {
  szn_row <- tibble(season = unique(d$season), n = nrow(d))

  # Raw
  szn_row$r_raw_off <- cor(d$raw_off_epa, d$holdout_off_epa, use = "complete.obs")
  szn_row$r_raw_def <- cor(d$raw_def_epa, d$holdout_def_epa, use = "complete.obs")

  for (sfx in variant_sfxs) {
    off_col <- paste0(sfx, "_off")
    def_col <- paste0(sfx, "_def")
    if (off_col %in% names(d)) {
      szn_row[[paste0("r_", sfx, "_off")]] <- cor(d[[off_col]], d$holdout_off_epa, use = "complete.obs")
      szn_row[[paste0("r_", sfx, "_def")]] <- cor(d[[def_col]], d$holdout_def_epa, use = "complete.obs")
    }
  }
  szn_row
})

cli::cli_h2("Per-season correlations with holdout EPA (offense)")
per_season |>
  select(season, n, r_raw_off, all_of(paste0("r_", variant_sfxs, "_off"))) |>
  mutate(across(starts_with("r_"), \(x) round(x, 3))) |>
  print(n = Inf)

cli::cli_h2("Average across all seasons")
mean_r <- per_season |>
  summarise(across(starts_with("r_"), \(x) mean(x, na.rm = TRUE)))

baseline_off <- mean_r$r_baseline_off
baseline_def <- mean_r$r_baseline_def
raw_off      <- mean_r$r_raw_off
raw_def      <- mean_r$r_raw_def

summary_tbl <- bind_rows(
  tibble(phase = "Offense", variant = "Raw (no opp adj)", mean_r = raw_off, delta = raw_off - baseline_off),
  tibble(phase = "Defense", variant = "Raw (no opp adj)", mean_r = raw_def, delta = raw_def - baseline_def),
  map_dfr(variant_sfxs, function(sfx) {
    r_off <- mean_r[[paste0("r_", sfx, "_off")]]
    r_def <- mean_r[[paste0("r_", sfx, "_def")]]
    bind_rows(
      tibble(phase = "Offense", variant = sfx, mean_r = r_off, delta = r_off - baseline_off),
      tibble(phase = "Defense", variant = sfx, mean_r = r_def, delta = r_def - baseline_def)
    )
  })
) |>
  mutate(across(c(mean_r, delta), \(x) round(x, 4))) |>
  arrange(phase, desc(mean_r))

print(summary_tbl, n = Inf)

cli::cli_h2("Offense ranking (best to worst vs baseline)")
summary_tbl |>
  filter(phase == "Offense") |>
  arrange(desc(mean_r)) |>
  print()

cli::cli_h2("Defense ranking (best to worst vs baseline)")
summary_tbl |>
  filter(phase == "Defense") |>
  arrange(desc(mean_r)) |>
  print()

# =============================================================================
# VAL sanity check: baseline + best variant on 2021-2022
#
# Run sparingly. Purpose: confirm DEV results generalize to unseen seasons
# without spending our test budget. Run baseline + the top variant only —
# do not iterate on VAL to avoid inadvertently optimizing toward it.
# =============================================================================

cli::cli_h1("VAL sanity check (2021-2022) — baseline + best variant only")
cli::cli_alert_warning("VAL is a one-way door: results seen here cannot be unseen. Use sparingly.")

val_seasons_available <- intersect(VAL_SEASONS, seasons_available)

if (length(val_seasons_available) == 0) {
  cli::cli_alert_warning("No VAL seasons in data yet. Run 01_ingest.R to add 2021-2022.")
} else {
  # Identify the top-performing DEV variant (by offense + defense combined r)
  top_sfx <- summary_tbl |>
    group_by(variant) |>
    summarise(combined = sum(mean_r), .groups = "drop") |>
    arrange(desc(combined)) |>
    slice_head(n = 1) |>
    pull(variant)

  top_variant <- VARIANTS[[which(map_chr(VARIANTS, "sfx") == top_sfx)]]

  val_variants <- list(
    list(sfx = "baseline", fum = "none",           adj = "none"),
    top_variant
  )

  val_results <- map(val_seasons_available, function(szn) {
    szn_pbp <- pbp |> filter(season == szn)
    holdout  <- compute_holdout(szn_pbp, szn)
    if (is.null(holdout)) return(NULL)

    variant_results <- map(val_variants, function(v) {
      res <- adjust_season_val(szn_pbp, szn, fumble_norm = v$fum, play_adj = v$adj)
      if (is.null(res)) return(NULL)
      res |> select(season, team,
                    !!paste0(v$sfx, "_off") := off_pred_epa,
                    !!paste0(v$sfx, "_def") := def_pred_epa)
    }) |> compact() |> reduce(full_join, by = c("season", "team"))

    holdout |> left_join(variant_results, by = c("season", "team"))
  }) |> compact() |> bind_rows()

  val_per_season <- val_results |>
    filter(!is.na(holdout_off_epa)) |>
    group_by(season) |>
    group_split() |>
    map_dfr(function(d) {
      row <- tibble(season = unique(d$season))
      row$r_baseline_off <- cor(d$baseline_off, d$holdout_off_epa, use = "complete.obs")
      row$r_baseline_def <- cor(d$baseline_def, d$holdout_def_epa, use = "complete.obs")
      if (top_sfx != "baseline") {
        row[[paste0("r_", top_sfx, "_off")]] <- cor(d[[paste0(top_sfx, "_off")]], d$holdout_off_epa, use = "complete.obs")
        row[[paste0("r_", top_sfx, "_def")]] <- cor(d[[paste0(top_sfx, "_def")]], d$holdout_def_epa, use = "complete.obs")
      }
      row
    })

  val_means <- val_per_season |> summarise(across(starts_with("r_"), \(x) mean(x, na.rm = TRUE)))
  cli::cli_alert_info("Top DEV variant: {top_sfx}")
  print(val_means |> mutate(across(everything(), \(x) round(x, 4))))
}

# =============================================================================
# TEST seasons (2023-2025) — LOCKED
# =============================================================================
#
# DO NOT evaluate against TEST_SEASONS during development.
# Uncomment the block below only once, at the very end of the project,
# to report the final out-of-sample performance.
#
# cli::cli_h1("FINAL TEST (2023-2025) — run once only")
# test_seasons_available <- intersect(TEST_SEASONS, seasons_available)
# ... (run baseline + chosen production variant, report r, then stop iterating)
