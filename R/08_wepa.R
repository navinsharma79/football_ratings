# =============================================================================
# 08_wepa.R
# Replicate nfelo's weighted EPA (wEPA v2) and score it on our DEV split.
#
# Source: github.com/greerreNFL/wepa_v2, calculate_wepa.py ("best_guesses_all_time"
# weights). Write-up: nfeloapp.com/analysis/weighted-EPA-methodology-and-performance/
#
# wEPA in brief:
#   - every play with EPA (incl. special teams) is multiplied by a product of
#     weights; offense and defense use separate weight sets
#   - off value  = epa × Π w_off,             capped at ±10
#   - def value  = epa × 0.80 × Π w_def,      capped at ±10
#   - team net per game = Σ off value (team on offense)
#                       − Σ def value (opponent on offense)
#   - no opponent adjustment
#   The original fits weights so net over games 1-8 predicts margin in 9-16, and
#   refits per season on data THROUGH that season (in-sample). Here the
#   all-time weights are held fixed. They were tuned on 1999-2019, which
#   overlaps DEV, so wEPA's edge here is, if anything, overstated.
#
# Faithful-replication notes:
#   - neutral 2nd-down rush filter in the source uses (wp < .9 | wp > .1),
#     which is always true; replicated as written (no wp filter in effect)
#   - "Run" play call = rush_attempt and not a dropback, as in the source
#   - air_yards is missing before 2006, so incompletion depth has no effect
#     in 2001-2005 (the source also zeroes NaN depth)
#
# Scored on DEV (2001-2015): train = all but each team's last 4 games,
# holdout = last 4 games. Every variant: within-season r with holdout point
# margin per game, averaged over seasons; paired stratified bootstrap of the
# delta vs plain EPA (same play universe and aggregation).
#
# Inputs:  data/processed/pbp_clean.parquet, data/raw/schedules.parquet
# Outputs: prints tables; data/processed/wepa_dev_scores.parquet
# =============================================================================

library(tidyverse)
library(arrow)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
setwd(PROJ_ROOT)
PROC_DIR <- file.path(PROJ_ROOT, "data", "processed")

source(file.path(PROJ_ROOT, "R", "_split.R"))

N_BOOT  <- 2000L

source(file.path(PROJ_ROOT, "R", "_wepa.R"))   # WEPA_W, add_wepa_factors()

# =============================================================================
# Load
# =============================================================================

cli::cli_h1("Loading DEV seasons {min(DEV_SEASONS)}-{max(DEV_SEASONS)}")

PBP_COLS <- c(
  "season", "game_id", "game_date", "game_type", "posteam", "defteam",
  "down", "yardline_100", "wp", "play_type", "phase", "epa", "epa_valid",
  "qb_dropback", "rush_attempt", "qb_scramble", "sack", "fumble_lost",
  "interception", "incomplete_pass", "air_yards"
)

pbp <- arrow::open_dataset(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% DEV_SEASONS) |>
  select(all_of(PBP_COLS)) |>
  collect() |>
  filter(!is.na(epa), !is.na(posteam), !is.na(defteam))

schedules <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% DEV_SEASONS)

split_labels   <- label_games(schedules, pbp |> distinct(game_id, game_date))
team_games     <- split_labels$team_games
train_game_ids <- split_labels$train_game_ids

# =============================================================================
# Per-play weight factors (one column per feature, multiplier form)
# =============================================================================

pbp <- add_wepa_factors(pbp)

W            <- WEPA_W
OFF_FEATURES <- WEPA_OFF_FEATURES
DEF_FEATURES <- WEPA_DEF_FEATURES

cap <- function(x) pmin(pmax(x, -WEPA_CAP), WEPA_CAP)

# =============================================================================
# Variants: each defines the off value and def value per play, plus aggregation
# =============================================================================

prod_cols <- function(d, cols) if (length(cols) == 0) rep(1, nrow(d)) else Reduce(`*`, d[cols])

variant_defs <- c(
  list(
    epa_game      = list(off = character(), def = character(), agg = "game", cap = FALSE),
    epa_game_cap  = list(off = character(), def = character(), agg = "game", cap = TRUE),
    wepa          = list(off = paste0("f_", OFF_FEATURES), def = paste0("g_", DEF_FEATURES), agg = "game", cap = TRUE),
    wepa_off_only = list(off = paste0("f_", OFF_FEATURES), def = character(),               agg = "game", cap = TRUE),
    wepa_def_only = list(off = character(),               def = paste0("g_", DEF_FEATURES), agg = "game", cap = TRUE),
    epa_play      = list(off = character(), def = character(), agg = "play", cap = FALSE),
    wepa_play     = list(off = paste0("f_", OFF_FEATURES), def = paste0("g_", DEF_FEATURES), agg = "play", cap = TRUE)
  ),
  setNames(map(OFF_FEATURES, \(f) list(off = paste0("f_", f), def = character(), agg = "game", cap = FALSE)),
           paste0("off:", OFF_FEATURES)),
  setNames(map(DEF_FEATURES, \(f) list(off = character(), def = paste0("g_", f), agg = "game", cap = FALSE)),
           paste0("def:", DEF_FEATURES))
)

train_pbp <- pbp |> filter(game_id %in% train_game_ids)
n_train_games <- team_games |>
  filter(game_id %in% train_game_ids) |>
  count(season, team, name = "n_g")

team_metric <- function(v) {
  d <- train_pbp |>
    mutate(
      off_val = epa * prod_cols(train_pbp, v$off),
      def_val = epa * prod_cols(train_pbp, v$def)
    )
  if (v$cap) d <- d |> mutate(off_val = cap(off_val), def_val = cap(def_val))

  off <- d |> group_by(season, team = posteam) |>
    summarise(off_sum = sum(off_val), off_n = n(), .groups = "drop")
  def <- d |> group_by(season, team = defteam) |>
    summarise(def_sum = sum(def_val), def_n = n(), .groups = "drop")

  full_join(off, def, by = c("season", "team")) |>
    left_join(n_train_games, by = c("season", "team")) |>
    transmute(
      season, team,
      value = if (v$agg == "game") (off_sum - def_sum) / n_g
              else off_sum / off_n - def_sum / def_n
    )
}

cli::cli_h1("Computing {length(variant_defs)} variants on train games")

wide <- imap(variant_defs, \(v, nm) team_metric(v) |> rename(!!nm := value)) |>
  reduce(full_join, by = c("season", "team"))

# Benchmarks: train point margin, and our scrimmage per-play raw net (06 "raw")
margins <- team_games |>
  group_by(season, team) |>
  summarise(
    train_margin = mean(margin[game_id %in% train_game_ids]),
    ho_margin    = mean(margin[is_holdout]),
    .groups = "drop"
  )

scrim_raw <- train_pbp |>
  filter(epa_valid, phase %in% c("pass", "rush"))
scrim_raw <- full_join(
  scrim_raw |> group_by(season, team = posteam) |> summarise(o = mean(epa), .groups = "drop"),
  scrim_raw |> group_by(season, team = defteam) |> summarise(d = mean(epa), .groups = "drop"),
  by = c("season", "team")
) |> transmute(season, team, scrim_play_raw = o - d)

wide <- wide |>
  left_join(scrim_raw, by = c("season", "team")) |>
  inner_join(margins, by = c("season", "team")) |>
  filter(!is.na(ho_margin))

cli::cli_alert_info("{nrow(wide)} team-seasons across {n_distinct(wide$season)} seasons")

# =============================================================================
# Score: r with holdout margin, bootstrap delta vs epa_game
# =============================================================================

pred_cols <- c("train_margin", "scrim_play_raw", names(variant_defs))
X   <- as.matrix(wide[, pred_cols])
y   <- wide$ho_margin
idx <- split(seq_len(nrow(wide)), wide$season)

mean_r <- function(idx_list) {
  colMeans(t(vapply(idx_list, function(i) cor(X[i, , drop = FALSE], y[i])[, 1],
                    numeric(ncol(X)))))
}

point <- mean_r(idx)

set.seed(2026)
boot <- vapply(seq_len(N_BOOT), function(b) {
  r <- mean_r(lapply(idx, function(i) sample(i, length(i), replace = TRUE)))
  r - r[["epa_game"]]
}, numeric(ncol(X)))

scores <- tibble(
  variant = pred_cols,
  r       = point,
  delta   = point - point[["epa_game"]],
  ci_lo   = apply(boot, 1, quantile, 0.025),
  ci_hi   = apply(boot, 1, quantile, 0.975),
  p_gt_0  = rowMeans(boot > 0)
)

arrow::write_parquet(scores, file.path(PROC_DIR, "wepa_dev_scores.parquet"))

show <- function(tbl, title) {
  cli::cli_h2(title)
  tbl |>
    transmute(variant, r = round(r, 4), delta = round(delta, 4),
              ci_95 = sprintf("[%+.4f, %+.4f]", ci_lo, ci_hi), p_gt_0 = round(p_gt_0, 3)) |>
    print(n = Inf)
}

cli::cli_h1("DEV: train → holdout point margin/game (delta vs epa_game, {N_BOOT} bootstrap reps)")
show(scores |> filter(!str_detect(variant, ":")), "Whole models and benchmarks")
show(scores |> filter(str_detect(variant, "^off:")) |> arrange(desc(delta)), "Single offensive weights (on top of epa_game)")
show(scores |> filter(str_detect(variant, "^def:")) |> arrange(desc(delta)), "Single defensive weights (on top of epa_game)")
