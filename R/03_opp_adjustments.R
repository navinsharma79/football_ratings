# =============================================================================
# 03_opp_adjustments.R
# Opponent-adjust raw EPA ratings via simultaneous two-way fixed effects
#
# Method: for every play, EPA is modeled as:
#   epa ~ offense_effect[posteam] + defense_effect[defteam] + home_advantage
#
# Solving this via OLS (fixest::feols) gives us both offense and defense
# ratings simultaneously — no iterative adjustment needed.
#
# Key design choices vs. earlier version:
#   1. Phase-specific totals: off_pred_epa = offense's actual pass/rush-weighted
#      combination of off_pred_pass + off_pred_rush. def_pred_epa = league-average
#      weighted combination of def_pred_pass + def_pred_rush. This removes the
#      "pass funnel / run funnel" bias where bad pass defenses face more passes
#      (inflating their total EPA allowed) and skewing the combined defensive FE.
#
#   2. Ridge shrinkage on FEs: each team's fixed effect is shrunk toward zero
#      by n / (n + k), where n is their play count and k is set so a full
#      17-game season retains ~80–85% of the raw FE. Teams with small samples
#      (early season, partial years) are pulled harder toward league average.
#      This is applied to the DESCRIPTIVE rating — not just the predictive one.
#
#   3. mod_all (pooled pass+rush) is retained only for the home-field advantage
#      coefficient. The team-level ratings come entirely from phase-specific models.
#
#   4. Validation compares new vs old approach so we can confirm the changes help.
#
# Inputs:  data/processed/pbp_clean.parquet
#          data/raw/schedules.parquet
# Outputs: data/processed/pred_ratings_season.parquet
# =============================================================================

library(tidyverse)
library(arrow)
library(fixest)
library(cli)
library(glue)

PROJ_ROOT  <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
setwd(PROJ_ROOT)

PROC_DIR    <- file.path(PROJ_ROOT, "data", "processed")
OUTPUT_DIR  <- file.path(PROJ_ROOT, "output", "ratings")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

SEASONS_ALL <- 2010:2025

INCLUDE_PLAYOFFS <- Sys.getenv("INCLUDE_PLAYOFFS", unset = "FALSE") == "TRUE"
VALID_GAME_TYPES <- if (INCLUDE_PLAYOFFS) c("REG","WC","DIV","CON","SB") else "REG"

# =============================================================================
# Ridge shrinkage constants
# k = half-shrinkage point (plays at which shrinkage factor = 0.5)
# Full-season retention at typical play counts:
#   Pass offense:  ~550 plays → 550/(550+100) ≈ 85%
#   Rush offense:  ~270 plays → 270/(270+70)  ≈ 79%
#   ST:            ~130 plays → 130/(130+30)  ≈ 81%
# =============================================================================

K_RIDGE_PASS <- 100L
K_RIDGE_RUSH <-  70L
K_RIDGE_ST   <-  30L

# =============================================================================
# Fumble and sack normalization constants (from 2010–2025, full dataset)
#
# Fumble expected EPA = p_recover × epa_saved + (1 − p_recover) × epa_lost
# Removes recovery luck while preserving the signal that a fumble occurred.
#
# Sack mean EPA: used for defense-side sack depth normalization only.
# A sack's depth (how many yards back the QB was driven) is offensive signal
# (QB pocket mobility, OL quality) — kept in epa_off, stripped in epa_def.
# =============================================================================

FUM_EXP_EPA <- c(
  rush_carry     = -2.252,  # p=0.564; epa_saved=-0.685, epa_lost=-4.280
  sack_strip     = -2.910,  # p=0.481; epa_saved=-1.250, epa_lost=-4.450  (defense / fallback)
  pass_reception = -1.562,  # p=0.476; epa_saved= 0.484, epa_lost=-3.420
  qb_scramble    = -1.264   # p=0.565; epa_saved= 0.233, epa_lost=-3.210
)
SACK_MEAN_EPA <- -1.45

# Strip sack decomposition for offense:
#   total EPA = sack_depth_epa + fumble_possession_outcome
#   possession cost of losing fumble = epa_lost - epa_saved = -4.450 - (-1.250) = -3.200
#   expected fumble cost (offense) = (1 - p_recover) * (-3.200) = 0.519 * (-3.200) = -1.661
#   epa_off = sack_depth_epa + expected_fumble_cost
#           = (epa + fumble_lost * 3.2) - 1.661
#   Average result ≈ -1.250 + (-1.661) = -2.910 — same mean as FUM_EXP_EPA["sack_strip"],
#   but now varies with actual sack depth rather than being flat for every strip sack.
SACK_STRIP_POSSESSION_COST  <- -3.2    # epa_lost - epa_saved = -4.450 - (-1.250)
SACK_STRIP_P_RECOVER        <-  0.481
SACK_STRIP_EXP_FUM_COST     <- (1 - SACK_STRIP_P_RECOVER) * SACK_STRIP_POSSESSION_COST  # -1.661

# =============================================================================
# Load data
# =============================================================================

cli::cli_h1("Loading data")
cli::cli_alert_info("INCLUDE_PLAYOFFS = {INCLUDE_PLAYOFFS}")

pbp <- arrow::read_parquet(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type %in% VALID_GAME_TYPES)

# Win % always uses regular season for validation consistency
schedules <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG")

cli::cli_alert_info("Loaded {nrow(pbp)} plays ({if (INCLUDE_PLAYOFFS) 'REG + playoffs' else 'REG only'})")

# =============================================================================
# Helpers
# =============================================================================

#' Extract a named fixed-effect vector from a feols model, center at 0
fe_tibble <- function(mod, fe_name, col_name) {
  if (is.null(mod)) return(tibble(team = character(), !!col_name := numeric()))
  fe <- fixest::fixef(mod, notes = FALSE)[[fe_name]]
  tibble(team = names(fe), !!col_name := fe - mean(fe, na.rm = TRUE))
}

#' Add epa_off and epa_def variants to a play-level data frame.
#'
#' epa_off: fumble recovery luck removed; sack depth preserved (offensive signal)
#' epa_def: fumble recovery luck removed; non-fumble sack depth normalized to
#'          league average (defense: a sack is a sack regardless of depth)
add_epa_variants <- function(d) {
  d |>
    mutate(
      fum_type = case_when(
        coalesce(fumble, 0L) == 1L & coalesce(sack,         0L) == 1L ~ "sack_strip",
        coalesce(fumble, 0L) == 1L & coalesce(qb_scramble,  0L) == 1L ~ "qb_scramble",
        coalesce(fumble, 0L) == 1L & coalesce(pass_attempt, 0L) == 1L ~ "pass_reception",
        coalesce(fumble, 0L) == 1L & coalesce(rush_attempt, 0L) == 1L ~ "rush_carry",
        TRUE ~ NA_character_
      ),
      fum_xepa = case_when(
        fum_type == "sack_strip"     ~ FUM_EXP_EPA[["sack_strip"]],  # defense / fallback
        fum_type == "qb_scramble"    ~ FUM_EXP_EPA[["qb_scramble"]],
        fum_type == "pass_reception" ~ FUM_EXP_EPA[["pass_reception"]],
        fum_type == "rush_carry"     ~ FUM_EXP_EPA[["rush_carry"]],
        TRUE ~ NA_real_
      ),
      # Offense: preserve sack depth signal on strip sacks; normalize fumble luck only.
      #   epa_off = sack_depth_epa + expected_fumble_cost
      #           = (epa + fumble_lost * 3.2) + (-1.661)
      #   For other fumble types: replace with expected EPA as before.
      epa_off = case_when(
        fum_type == "sack_strip" ~
          epa + coalesce(fumble_lost, 0L) * abs(SACK_STRIP_POSSESSION_COST) + SACK_STRIP_EXP_FUM_COST,
        !is.na(fum_type)         ~ fum_xepa,
        TRUE                     ~ epa
      ),
      # Defense: normalize both sack depth and fumble luck.
      #   sack_strip → flat expected EPA (−2.910, based on avg strip-sack depth)
      #   non-fumble sack → league avg sack EPA (−1.45)
      epa_def = case_when(
        !is.na(fum_type)         ~ fum_xepa,
        coalesce(sack, 0L) == 1L ~ SACK_MEAN_EPA,
        TRUE                     ~ epa
      )
    )
}

#' Apply ridge shrinkage: FE * n / (n + k), shrinking toward 0
#' n_col: name of the play-count column in n_df
apply_ridge <- function(fe_df, col, n_df, n_col, k) {
  fe_df |>
    left_join(n_df |> select(team, .n = all_of(n_col)), by = "team") |>
    mutate(!!sym(col) := !!sym(col) * coalesce(.n, 0L) / (coalesce(.n, 0L) + k)) |>
    select(-.n)
}

# =============================================================================
# Core: run one season's opponent adjustment
# =============================================================================

adjust_season <- function(season_pbp, season_schedules, szn) {

  cli::cli_alert_info("Adjusting season {szn}...")

  # --- Phase filters ---------------------------------------------------------
  # All valid plays included; garbage time scaling is a future refinement
  pbp_off  <- season_pbp |>
    filter(epa_valid, phase %in% c("pass", "rush")) |>
    add_epa_variants()
  pbp_pass <- pbp_off |> filter(phase == "pass")
  pbp_rush <- pbp_off |> filter(phase == "rush")
  pbp_st   <- season_pbp |> filter(epa_valid, phase == "special_teams")

  if (nrow(pbp_off) < 100) {
    cli::cli_alert_warning("Season {szn}: insufficient offense plays, skipping.")
    return(NULL)
  }

  # --- Home field indicator --------------------------------------------------

  pbp_off  <- pbp_off  |> mutate(is_home = as.integer(posteam_type == "home"))
  pbp_pass <- pbp_pass |> mutate(is_home = as.integer(posteam_type == "home"))
  pbp_rush <- pbp_rush |> mutate(is_home = as.integer(posteam_type == "home"))
  pbp_st   <- pbp_st   |> mutate(is_home = as.integer(posteam_type == "home"))

  # --- Play counts (needed for ridge shrinkage) ------------------------------

  off_counts <- pbp_off |>
    group_by(team = posteam) |>
    summarise(
      n_pass  = sum(phase == "pass"),
      n_rush  = sum(phase == "rush"),
      n_off   = n(),
      w_pass  = n_pass / n_off,     # this offense's actual pass fraction
      w_rush  = n_rush / n_off,
      .groups = "drop"
    )

  def_counts <- pbp_off |>
    group_by(team = defteam) |>
    summarise(
      n_pass_def = sum(phase == "pass"),
      n_rush_def = sum(phase == "rush"),
      .groups = "drop"
    )

  st_off_counts <- pbp_st |>
    group_by(team = posteam) |>
    summarise(n_st_off = n(), .groups = "drop")

  st_def_counts <- pbp_st |>
    filter(play_type %in% c("kickoff", "punt")) |>
    group_by(team = defteam) |>
    summarise(n_st_def = n(), .groups = "drop")

  # League-average pass/rush split (used to weight defense totals)
  # Removes pass-funnel bias: def_pred_epa is "how good vs a typical game plan"
  league_w_pass <- nrow(pbp_pass) / nrow(pbp_off)
  league_w_rush <- 1 - league_w_pass

  # --- Fit models ------------------------------------------------------------

  # mod_all: raw EPA, used only for home-field advantage coefficient
  mod_all <- tryCatch(
    fixest::feols(epa ~ is_home | posteam + defteam,
                  data = pbp_off, cluster = ~game_id,
                  warn = FALSE, notes = FALSE),
    error = function(e) { cli::cli_alert_warning("mod_all failed: {e$message}"); NULL }
  )

  # Separate offense / defense models per phase.
  # epa_off: fumble luck removed, sack depth kept   → extract posteam FEs
  # epa_def: fumble luck removed, sack depth normed → extract defteam FEs
  # (For rush plays epa_off == epa_def since there are no sacks, but we keep
  #  the pattern consistent so future adjustments only touch the right column.)
  mod_pass_off <- tryCatch(
    fixest::feols(epa_off ~ is_home | posteam + defteam,
                  data = pbp_pass, cluster = ~game_id,
                  warn = FALSE, notes = FALSE),
    error = function(e) NULL
  )
  mod_pass_def <- tryCatch(
    fixest::feols(epa_def ~ is_home | posteam + defteam,
                  data = pbp_pass, cluster = ~game_id,
                  warn = FALSE, notes = FALSE),
    error = function(e) NULL
  )
  mod_rush_off <- tryCatch(
    fixest::feols(epa_off ~ is_home | posteam + defteam,
                  data = pbp_rush, cluster = ~game_id,
                  warn = FALSE, notes = FALSE),
    error = function(e) NULL
  )
  mod_rush_def <- tryCatch(
    fixest::feols(epa_def ~ is_home | posteam + defteam,
                  data = pbp_rush, cluster = ~game_id,
                  warn = FALSE, notes = FALSE),
    error = function(e) NULL
  )

  mod_st <- if (nrow(pbp_st) >= 20) {
    tryCatch(
      fixest::feols(epa ~ is_home | posteam + defteam,
                    data = pbp_st, cluster = ~game_id,
                    warn = FALSE, notes = FALSE),
      error = function(e) NULL
    )
  } else NULL

  # --- Extract FEs with ridge shrinkage --------------------------------------
  # Offense FEs come from _off models (sack depth preserved).
  # Defense FEs come from _def models (sack depth normalized to league avg).

  # Offense pass
  off_pass_fe <- fe_tibble(mod_pass_off, "posteam", "off_pred_pass") |>
    apply_ridge("off_pred_pass", off_counts, "n_pass", K_RIDGE_PASS)

  # Offense rush
  off_rush_fe <- fe_tibble(mod_rush_off, "posteam", "off_pred_rush") |>
    apply_ridge("off_pred_rush", off_counts, "n_rush", K_RIDGE_RUSH)

  # Defense pass (sign-flip: higher = better defense)
  def_pass_fe <- fe_tibble(mod_pass_def, "defteam", "def_pred_pass_raw") |>
    apply_ridge("def_pred_pass_raw", def_counts, "n_pass_def", K_RIDGE_PASS) |>
    mutate(def_pred_pass = -def_pred_pass_raw) |>
    select(-def_pred_pass_raw)

  # Defense rush
  def_rush_fe <- fe_tibble(mod_rush_def, "defteam", "def_pred_rush_raw") |>
    apply_ridge("def_pred_rush_raw", def_counts, "n_rush_def", K_RIDGE_RUSH) |>
    mutate(def_pred_rush = -def_pred_rush_raw) |>
    select(-def_pred_rush_raw)

  # ST possession + coverage
  st_poss <- fe_tibble(mod_st, "posteam", "st_pred_poss") |>
    apply_ridge("st_pred_poss", st_off_counts, "n_st_off", K_RIDGE_ST)

  st_cov <- fe_tibble(mod_st, "defteam", "st_pred_cov_raw") |>
    apply_ridge("st_pred_cov_raw", st_def_counts, "n_st_def", K_RIDGE_ST) |>
    mutate(st_pred_cov = -st_pred_cov_raw) |>
    select(-st_pred_cov_raw)

  # --- OLD approach FEs (from mod_all / raw EPA, no shrinkage) for comparison

  off_all_fe <- fe_tibble(mod_all, "posteam", "off_pred_epa_pooled")
  def_all_fe <- fe_tibble(mod_all, "defteam", "def_pred_epa_pooled_raw") |>
    mutate(def_pred_epa_pooled = -def_pred_epa_pooled_raw) |>
    select(-def_pred_epa_pooled_raw)

  # Home field advantage from mod_all
  hfa <- if (!is.null(mod_all)) coef(mod_all)["is_home"] else NA_real_

  # --- Join all FEs ----------------------------------------------------------

  teams <- season_pbp |>
    filter(!is.na(posteam)) |>
    distinct(team = posteam) |>
    arrange(team)

  ratings <- teams |>
    left_join(off_counts |> select(team, w_pass, w_rush), by = "team") |>
    left_join(off_pass_fe,  by = "team") |>
    left_join(off_rush_fe,  by = "team") |>
    left_join(def_pass_fe,  by = "team") |>
    left_join(def_rush_fe,  by = "team") |>
    left_join(st_poss,      by = "team") |>
    left_join(st_cov,       by = "team") |>
    left_join(off_all_fe,   by = "team") |>
    left_join(def_all_fe,   by = "team") |>
    mutate(
      season = szn,
      hfa    = hfa,

      # --- New approach -------------------------------------------------------
      # Offense total: weighted by this team's actual pass/rush split.
      # An offense that passes 65% of the time gets 65% weight on their
      # pass rating, correctly reflecting their game plan.
      off_pred_epa = coalesce(w_pass, league_w_pass) * coalesce(off_pred_pass, 0) +
                   coalesce(w_rush, league_w_rush) * coalesce(off_pred_rush, 0),

      # Defense total: weighted by league-average pass/rush split.
      # Removes pass-funnel/run-funnel bias — evaluates every defense against
      # the same "standard" offensive game plan.
      def_pred_epa = league_w_pass * coalesce(def_pred_pass, 0) +
                   league_w_rush  * coalesce(def_pred_rush, 0),

      # ST: average of possession and coverage sides
      st_pred_epa = rowMeans(
        cbind(coalesce(st_pred_poss, 0), coalesce(st_pred_cov, 0)),
        na.rm = TRUE
      ),

      total_pred_epa = off_pred_epa + def_pred_epa + (0.5 * st_pred_epa),

      # --- Old approach (pooled, no shrinkage) for comparison -----------------
      total_pred_epa_pooled = coalesce(off_pred_epa_pooled, 0) +
                             coalesce(def_pred_epa_pooled, 0) +
                             (0.5 * coalesce(st_pred_epa, 0))
    ) |>
    select(
      season, team, hfa,
      # New phase-specific, ridge-shrunk ratings
      off_pred_epa, off_pred_pass, off_pred_rush,
      def_pred_epa, def_pred_pass, def_pred_rush,
      st_pred_poss, st_pred_cov, st_pred_epa,
      total_pred_epa,
      # Old pooled ratings for comparison
      off_pred_epa_pooled, def_pred_epa_pooled, total_pred_epa_pooled
    )

  ratings
}

# =============================================================================
# Run adjustment for every season
# =============================================================================

cli::cli_h1("Running opponent adjustments by season")

seasons_available <- pbp |> distinct(season) |> pull(season) |> sort()
seasons_to_run    <- intersect(SEASONS_ALL, seasons_available)

all_ratings <- map(seasons_to_run, function(szn) {
  adjust_season(
    season_pbp       = pbp       |> filter(season == szn),
    season_schedules = schedules |> filter(season == szn),
    szn              = szn
  )
}) |>
  compact() |>
  bind_rows()

cli::cli_alert_info("Opponent-adjusted ratings: {nrow(all_ratings)} team-seasons")

# =============================================================================
# Add win % for validation
# =============================================================================

cli::cli_h1("Joining win % for validation")

win_pct <- schedules |>
  filter(game_type == "REG", !is.na(result)) |>
  select(season, home_team, away_team, result) |>
  pivot_longer(
    cols      = c(home_team, away_team),
    names_to  = "location",
    values_to = "team"
  ) |>
  mutate(
    win = case_when(
      location == "home_team" & result > 0  ~ 1,
      location == "away_team" & result < 0  ~ 1,
      result == 0                            ~ 0.5,
      TRUE                                   ~ 0
    )
  ) |>
  group_by(season, team) |>
  summarise(
    wins    = sum(win),
    games   = n(),
    win_pct = wins / games,
    .groups = "drop"
  )

all_ratings <- all_ratings |>
  left_join(win_pct, by = c("season", "team"))

# =============================================================================
# Validation: new (phase-weighted, ridge) vs old (pooled, no shrinkage)
# =============================================================================

cli::cli_h1("Validation: new vs old approach")

val <- all_ratings |>
  filter(!is.na(win_pct))

cli::cli_h2("New approach — phase-weighted totals + ridge shrinkage")
val |>
  summarise(
    r_total   = cor(total_pred_epa,  win_pct, use = "complete.obs"),
    r_offense = cor(off_pred_epa,    win_pct, use = "complete.obs"),
    r_defense = cor(def_pred_epa,    win_pct, use = "complete.obs"),
    r_st      = cor(st_pred_epa,     win_pct, use = "complete.obs"),
    r_pass    = cor(off_pred_pass,   win_pct, use = "complete.obs"),
    r_rush    = cor(off_pred_rush,   win_pct, use = "complete.obs"),
    r_def_pass = cor(def_pred_pass,  win_pct, use = "complete.obs"),
    r_def_rush = cor(def_pred_rush,  win_pct, use = "complete.obs")
  ) |>
  mutate(across(everything(), \(x) round(x, 3))) |>
  print()

cli::cli_h2("Old approach — pooled mod_all, no shrinkage")
val |>
  summarise(
    r_total   = cor(total_pred_epa_pooled, win_pct, use = "complete.obs"),
    r_offense = cor(off_pred_epa_pooled,   win_pct, use = "complete.obs"),
    r_defense = cor(def_pred_epa_pooled,   win_pct, use = "complete.obs")
  ) |>
  mutate(across(everything(), \(x) round(x, 3))) |>
  print()

cli::cli_h2("Improvement (new - old)")
tibble(
  metric    = c("total", "offense", "defense"),
  new_r     = c(
    cor(val$total_pred_epa,       val$win_pct, use = "complete.obs"),
    cor(val$off_pred_epa,         val$win_pct, use = "complete.obs"),
    cor(val$def_pred_epa,         val$win_pct, use = "complete.obs")
  ),
  old_r     = c(
    cor(val$total_pred_epa_pooled, val$win_pct, use = "complete.obs"),
    cor(val$off_pred_epa_pooled,   val$win_pct, use = "complete.obs"),
    cor(val$def_pred_epa_pooled,   val$win_pct, use = "complete.obs")
  )
) |>
  mutate(
    delta = round(new_r - old_r, 4),
    new_r = round(new_r, 3),
    old_r = round(old_r, 3)
  ) |>
  print()

# Top/bottom sanity check
cli::cli_h2("Top 10 team-seasons (new ratings)")
all_ratings |>
  slice_max(total_pred_epa, n = 10) |>
  select(season, team, off_pred_epa, def_pred_epa, st_pred_epa, total_pred_epa, win_pct) |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print()

cli::cli_h2("Home field advantage by season")
all_ratings |>
  distinct(season, hfa) |>
  arrange(season) |>
  mutate(hfa = round(hfa, 4)) |>
  print(n = Inf)

# =============================================================================
# Write output
# =============================================================================

cli::cli_h1("Writing output")

arrow::write_parquet(
  all_ratings,
  file.path(PROC_DIR, "pred_ratings_season.parquet")
)
cli::cli_alert_success("Wrote pred_ratings_season.parquet")

cli::cli_alert_success("Opponent adjustment complete.")
