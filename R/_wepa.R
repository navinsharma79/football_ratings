# =============================================================================
# _wepa.R
# nfelo weighted EPA (wEPA v2) definitions, shared by 08_wepa.R and
# 09_margin_model.R.
#
# Source: github.com/greerreNFL/wepa_v2, calculate_wepa.py ("best_guesses_all_time").
# Multiplier on a play = 1 + weight. Offense factors are f_*, defense g_*.
# Replication notes are in 08_wepa.R.
# =============================================================================

WEPA_W <- list(
  qb_rush = 1.15, n2d_rush = 1.30, inc_depth = -0.69, nonsack_fum = -0.60,
  int = -0.15, goalline = -1.00, wp_scale = -0.55,
  d_qb_rush = 1.17, d_n2d_rush = 1.49, d_inc_depth = -1.00, d_sack_fum = -0.90,
  d_int = -0.75, d_fg = -0.85, d_third_pos = -0.45, d_adj = -0.20
)

WEPA_OFF_FEATURES <- c("qb_rush", "n2d_rush", "inc_depth", "nonsack_fum", "int", "goalline", "wp_scale")
WEPA_DEF_FEATURES <- c("qb_rush", "n2d_rush", "inc_depth", "sack_fum", "int", "fg", "third_pos", "adj")

WEPA_PBP_COLS <- c(
  "season", "game_id", "posteam", "defteam", "down", "yardline_100", "wp",
  "play_type", "epa", "qb_dropback", "rush_attempt", "qb_scramble", "sack",
  "fumble_lost", "interception", "incomplete_pass", "air_yards"
)

WEPA_CAP <- 10

#' Add wEPA multiplier columns (f_<feature>, g_<feature>) to play-by-play.
add_wepa_factors <- function(pbp, W = WEPA_W) {
  pbp |>
    mutate(
      .scr   = coalesce(qb_scramble, 0) == 1,
      .flost = coalesce(fumble_lost, 0) == 1,
      .sack  = coalesce(sack, 0) == 1,
      .int   = coalesce(interception, 0) == 1,
      .inc   = coalesce(incomplete_pass, 0) == 1 & !.int,
      .run   = coalesce(rush_attempt, 0) == 1 & coalesce(qb_dropback, 0) != 1,
      # source filter (wp < .9 | wp > .1) is always true, so no wp term here
      .n2d   = coalesce(down, 0) == 2 & .run &
               coalesce(yardline_100, 0) > 20 & coalesce(yardline_100, 100) < 85 &
               !.scr & !.flost & epa < 0,
      # depth sigmoid: -0.36 at 0 air yards, → +1 deep; NA depth → no effect
      .depth = coalesce(2 * (1 / (1 + exp(-0.1 * air_yards + 0.75)) - 0.5), 0),
      # win-prob bell: +0.49 at wp = .5, → -0.5 at the tails
      .wpb   = coalesce(if_else(wp <= 0.5,
                                1 / (1 + exp(-10 * (2 * wp - 0.5))) - 0.5,
                                1 / (1 + exp(-10 * (2 * (1 - wp) - 0.5))) - 0.5), 0),
      # offense factors
      f_qb_rush     = if_else(.scr & !.flost, 1 + W$qb_rush, 1),
      f_n2d_rush    = if_else(.n2d, 1 + W$n2d_rush, 1),
      f_inc_depth   = 1 + if_else(.inc, W$inc_depth * .depth, 0),
      f_nonsack_fum = if_else(!.sack & .flost, 1 + W$nonsack_fum, 1),
      f_int         = if_else(.int, 1 + W$int, 1),
      f_goalline    = if_else(coalesce(yardline_100, 99) < 3 & coalesce(down, 4) < 4, 1 + W$goalline, 1),
      f_wp_scale    = 1 - W$wp_scale * .wpb,
      # defense factors
      g_qb_rush     = if_else(.scr & !.flost, 1 + W$d_qb_rush, 1),
      g_n2d_rush    = if_else(.n2d, 1 + W$d_n2d_rush, 1),
      g_inc_depth   = 1 + if_else(.inc, W$d_inc_depth * .depth, 0),
      g_sack_fum    = if_else(.sack & .flost, 1 + W$d_sack_fum, 1),
      g_int         = if_else(.int, 1 + W$d_int, 1),
      g_fg          = if_else(play_type == "field_goal", 1 + W$d_fg, 1),
      g_third_pos   = if_else(coalesce(down, 0) == 3 & epa > 0, 1 + W$d_third_pos, 1),
      g_adj         = 1 + W$d_adj
    ) |>
    select(-starts_with("."))
}

#' Full wEPA net per game for each team-season over the given games.
#' pbp must already carry add_wepa_factors() columns; plays need non-NA epa,
#' posteam and defteam. Returns season, team, wepa (net per game).
wepa_team_net <- function(pbp, game_ids, team_games) {
  d <- pbp |>
    filter(game_id %in% game_ids) |>
    mutate(
      off_val = epa * Reduce(`*`, pick(all_of(paste0("f_", WEPA_OFF_FEATURES)))),
      def_val = epa * Reduce(`*`, pick(all_of(paste0("g_", WEPA_DEF_FEATURES)))),
      off_val = pmin(pmax(off_val, -WEPA_CAP), WEPA_CAP),
      def_val = pmin(pmax(def_val, -WEPA_CAP), WEPA_CAP)
    )
  n_g <- team_games |> filter(game_id %in% game_ids) |> count(season, team, name = "n_g")
  full_join(
    d |> group_by(season, team = posteam) |> summarise(o = sum(off_val), .groups = "drop"),
    d |> group_by(season, team = defteam) |> summarise(a = sum(def_val), .groups = "drop"),
    by = c("season", "team")
  ) |>
    left_join(n_g, by = c("season", "team")) |>
    transmute(season, team, wepa = (o - a) / n_g)
}
