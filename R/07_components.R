# =============================================================================
# 07_components.R
# Stage 1 (stability) test for every rating component, DEV seasons only.
#
# Offense / defense cells (non-overlapping, so groups are exact sums):
#   play type (pass / rush) × field zone (red zone: yardline_100 <= 20 / field)
#   × down group (early: 1st-2nd / late: 3rd-4th)  → 8 cells per side
#   plus the groups all, pass, rush, early, late, rz, field.
#
# Special teams (per-play values, attributed to the unit's team):
#   fg          — FG points above expected (logistic: distance, dome, grass)
#   punt_gross  — gross punt yards above expected given field position, dome
#   punt_net04  — 04_special_teams.R punt metric: net yards above expected
#                 GIVEN kick distance (so mostly return yards allowed)
#   punt_cov    — punting-team EPA on all non-blocked punts
#   punt_ret    — return-team EPA (sign-flipped) on live punt returns
#   ko_tb       — touchback rate by kicking team (pre-2024 leg-strength proxy)
#   ko_cov      — kicking-team EPA (sign-flipped) on live kickoff returns
#   ko_ret      — return-team EPA on live kickoff returns
#   ST models are fit on DEV train games only.
#
# For each component, per team-season:
#   tr_raw  — raw mean over train games
#   tr_adj  — opponent-adjusted (two-way FE on train games; scrimmage only)
#   ho      — raw mean over the team's last HOLDOUT_GAMES games
# Reported (within-season r, averaged over seasons; 95% CI from a stratified
# bootstrap that resamples teams within season):
#   r_self_raw / r_self_adj — train metric → same metric in holdout (stage 1)
#   r_side   — train metric → holdout overall off (or def) EPA/play
#   r_margin — train metric → holdout point margin per game
#
# Inputs:  data/processed/pbp_clean.parquet, data/raw/schedules.parquet
# Outputs: data/processed/component_stability_dev.parquet
# =============================================================================

library(tidyverse)
library(arrow)
library(fixest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
setwd(PROJ_ROOT)
PROC_DIR <- file.path(PROJ_ROOT, "data", "processed")

source(file.path(PROJ_ROOT, "R", "_split.R"))

N_BOOT      <- 1000L
RZ_YARDLINE <- 20L

# =============================================================================
# Load DEV seasons only
# =============================================================================

cli::cli_h1("Loading DEV seasons {min(DEV_SEASONS)}-{max(DEV_SEASONS)}")

PBP_COLS <- c(
  "season", "game_id", "game_date", "game_type",
  "posteam", "defteam", "posteam_type",
  "down", "yardline_100", "play_type", "phase", "epa", "epa_valid",
  "kick_distance", "field_goal_result", "roof", "surface",
  "return_yards", "punt_blocked", "touchback"
)

pbp <- arrow::open_dataset(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% DEV_SEASONS) |>
  select(all_of(PBP_COLS)) |>
  collect() |>
  mutate(is_home = as.integer(posteam_type == "home"))

schedules <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% DEV_SEASONS)

split_labels   <- label_games(schedules, pbp |> distinct(game_id, game_date))
team_games     <- split_labels$team_games
train_game_ids <- split_labels$train_game_ids
hold_keys      <- team_games |> filter(is_holdout) |> select(game_id, team)

pbp <- pbp |> mutate(is_train_game = game_id %in% train_game_ids)

cli::cli_alert_info("{nrow(pbp)} plays; {length(train_game_ids)} train games")

# =============================================================================
# Helpers
# =============================================================================

#' Train and holdout raw means of `value` by attributed `team`.
#' d: season, game_id, team, value
team_means <- function(d) {
  tr <- d |>
    filter(game_id %in% train_game_ids) |>
    group_by(season, team) |>
    summarise(tr_raw = mean(value), n_tr = n(), .groups = "drop")
  ho <- d |>
    semi_join(hold_keys, by = c("game_id", "team")) |>
    group_by(season, team) |>
    summarise(ho = mean(value), n_ho = n(), .groups = "drop")
  full_join(tr, ho, by = c("season", "team"))
}

#' Opponent-adjusted train metric: two-way FE per season on train games.
#' Returns season, team, off_adj (posteam FE), def_adj (-defteam FE), centered.
opp_adjust <- function(d) {
  map_dfr(sort(unique(d$season)), function(szn) {
    dat <- d |> filter(season == szn, is_train_game)
    mod <- tryCatch(
      feols(epa ~ is_home | posteam + defteam, data = dat,
            warn = FALSE, notes = FALSE),
      error = function(e) NULL
    )
    if (is.null(mod)) return(NULL)
    fe  <- fixef(mod, notes = FALSE)
    off <- fe$posteam - mean(fe$posteam)
    def <- -(fe$defteam - mean(fe$defteam))
    full_join(
      tibble(team = names(off), off_adj = unname(off)),
      tibble(team = names(def), def_adj = unname(def)),
      by = "team"
    ) |> mutate(season = szn)
  })
}

# =============================================================================
# 1. Offense / defense cells
# =============================================================================

cli::cli_h1("1. Offense / defense cells")

scrim <- pbp |>
  filter(epa_valid, phase %in% c("pass", "rush"), !is.na(down), !is.na(yardline_100)) |>
  mutate(
    zone = if_else(yardline_100 <= RZ_YARDLINE, "rz", "field"),
    dgrp = if_else(down <= 2, "early", "late")
  )

# Components: name, level, and the (phase, zone, dgrp) values they include
SCRIM_COMPONENTS <- c(
  list(
    list(name = "all",   level = "total", phase = c("pass", "rush"), zone = c("rz", "field"), dgrp = c("early", "late")),
    list(name = "pass",  level = "group", phase = "pass",            zone = c("rz", "field"), dgrp = c("early", "late")),
    list(name = "rush",  level = "group", phase = "rush",            zone = c("rz", "field"), dgrp = c("early", "late")),
    list(name = "early", level = "group", phase = c("pass", "rush"), zone = c("rz", "field"), dgrp = "early"),
    list(name = "late",  level = "group", phase = c("pass", "rush"), zone = c("rz", "field"), dgrp = "late"),
    list(name = "field", level = "group", phase = c("pass", "rush"), zone = "field",          dgrp = c("early", "late")),
    list(name = "rz",    level = "group", phase = c("pass", "rush"), zone = "rz",             dgrp = c("early", "late"))
  ),
  pmap(
    expand_grid(phase = c("pass", "rush"), zone = c("field", "rz"), dgrp = c("early", "late")),
    function(phase, zone, dgrp) {
      list(name = paste(phase, zone, dgrp, sep = "_"), level = "cell",
           phase = phase, zone = zone, dgrp = dgrp)
    }
  )
)

scrim_long <- map_dfr(SCRIM_COMPONENTS, function(cmp) {
  sub <- scrim |> filter(phase %in% cmp$phase, zone %in% cmp$zone, dgrp %in% cmp$dgrp)
  adj <- opp_adjust(sub)

  off <- team_means(sub |> transmute(season, game_id, team = posteam, value = epa)) |>
    left_join(adj |> select(season, team, tr_adj = off_adj), by = c("season", "team")) |>
    mutate(side = "off")
  def <- team_means(sub |> transmute(season, game_id, team = defteam, value = -epa)) |>
    left_join(adj |> select(season, team, tr_adj = def_adj), by = c("season", "team")) |>
    mutate(side = "def")

  bind_rows(off, def) |> mutate(component = cmp$name, level = cmp$level)
})

cli::cli_alert_success("{n_distinct(scrim_long$component)} scrimmage components × 2 sides")

# =============================================================================
# 2. Special teams components
# =============================================================================

cli::cli_h1("2. Special teams components")

# --- Field goals: points above expected ---
fg <- pbp |>
  filter(play_type == "field_goal", !is.na(kick_distance), !is.na(field_goal_result),
         kick_distance >= 17, kick_distance <= 70) |>
  mutate(
    made     = as.integer(field_goal_result == "made"),
    is_dome  = as.integer(roof %in% c("dome", "retractable")),
    is_grass = as.integer(surface %in% c("grass", "natural_grass", "dessograss"))
  )
fg_model <- glm(made ~ kick_distance + I(kick_distance^2) + is_dome + is_grass,
                data = fg |> filter(is_train_game), family = binomial())
fg <- fg |> mutate(value = 3 * (made - predict(fg_model, fg, type = "response")))

# --- Punts ---
punts <- pbp |>
  filter(play_type == "punt", coalesce(punt_blocked, 0) == 0, !is.na(epa)) |>
  mutate(
    is_dome   = as.integer(roof %in% c("dome", "retractable")),
    kick_from = 100L - as.integer(yardline_100),
    net_yards = kick_distance - coalesce(return_yards, 0L)
  )
punt_kicks <- punts |> filter(!is.na(kick_distance), kick_distance >= 10, kick_distance <= 80)

gross_model <- lm(kick_distance ~ kick_from + is_dome, data = punt_kicks |> filter(is_train_game))
punt_gross  <- punt_kicks |> mutate(value = kick_distance - predict(gross_model, punt_kicks))

punt_net <- punt_kicks |> filter(!is.na(net_yards), net_yards >= -10, net_yards <= 80)
net_model <- lm(net_yards ~ kick_distance + kick_from + is_dome, data = punt_net |> filter(is_train_game))
punt_net  <- punt_net |> mutate(value = net_yards - predict(net_model, punt_net))

# --- Kickoffs (posteam = receiving team, defteam = kicking team) ---
kos <- pbp |>
  filter(play_type == "kickoff", !is.na(kick_distance), !is.na(epa),
         kick_distance >= 30, kick_distance <= 80) |>
  mutate(is_tb = as.integer(coalesce(touchback, 0L) == 1L))
ko_live <- kos |> filter(is_tb == 0L)

st_long <- bind_rows(
  team_means(fg         |> transmute(season, game_id, team = posteam, value))       |> mutate(component = "fg"),
  team_means(punt_gross |> transmute(season, game_id, team = posteam, value))       |> mutate(component = "punt_gross"),
  team_means(punt_net   |> transmute(season, game_id, team = posteam, value))       |> mutate(component = "punt_net04"),
  team_means(punts      |> transmute(season, game_id, team = posteam, value = epa)) |> mutate(component = "punt_cov"),
  team_means(punts |> filter(coalesce(return_yards, 0L) > 0) |>
               transmute(season, game_id, team = defteam, value = -epa))           |> mutate(component = "punt_ret"),
  team_means(kos     |> transmute(season, game_id, team = defteam, value = is_tb))  |> mutate(component = "ko_tb"),
  team_means(ko_live |> transmute(season, game_id, team = defteam, value = -epa))   |> mutate(component = "ko_cov"),
  team_means(ko_live |> transmute(season, game_id, team = posteam, value = epa))    |> mutate(component = "ko_ret")
) |>
  mutate(side = "st", level = "st", tr_adj = tr_raw)

# =============================================================================
# 3. Assemble wide team-season table
# =============================================================================

long <- bind_rows(scrim_long, st_long) |>
  mutate(key = paste(side, component, sep = "."))

wide <- long |>
  select(season, team, key, tr_raw, tr_adj, ho) |>
  pivot_wider(names_from = key, values_from = c(tr_raw, tr_adj, ho), names_sep = "|")

holdout_side <- long |>
  filter(component == "all") |>
  select(season, team, side, ho) |>
  pivot_wider(names_from = side, values_from = ho, names_prefix = "ho_side_")

holdout_margin <- team_games |>
  filter(is_holdout) |>
  group_by(season, team) |>
  summarise(ho_margin = mean(margin), .groups = "drop")

wide <- wide |>
  inner_join(holdout_side,   by = c("season", "team")) |>
  inner_join(holdout_margin, by = c("season", "team"))

cli::cli_alert_info("{nrow(wide)} team-seasons across {n_distinct(wide$season)} seasons")

# =============================================================================
# 4. Correlations with stratified bootstrap
# =============================================================================

cli::cli_h1("3. Stability and usefulness (bootstrap {N_BOOT} reps)")

components <- long |> distinct(side, component, level, key)

pairs <- components |>
  rowwise() |>
  reframe(
    key   = key,
    stat  = c("r_self_raw", "r_self_adj", "r_side", "r_margin"),
    x     = paste0(c("tr_raw|", "tr_adj|", "tr_adj|", "tr_adj|"), key),
    y     = c(paste0("ho|", key), paste0("ho|", key),
              if (side == "st") NA_character_ else paste0("ho_side_", side),
              "ho_margin")
  ) |>
  filter(!is.na(y))

fast_cor <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 8) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok]))
}

X <- as.matrix(wide[, unique(pairs$x)])
Y <- as.matrix(wide[, unique(pairs$y)])
px <- match(pairs$x, colnames(X))
py <- match(pairs$y, colnames(Y))

mean_r <- function(idx_list) {
  vapply(seq_len(nrow(pairs)), function(k) {
    xk <- X[, px[k]]; yk <- Y[, py[k]]
    mean(vapply(idx_list, function(i) fast_cor(xk[i], yk[i]), numeric(1)), na.rm = TRUE)
  }, numeric(1))
}

idx <- split(seq_len(nrow(wide)), wide$season)
point <- mean_r(idx)

set.seed(2026)
boot <- vapply(seq_len(N_BOOT), function(b) {
  mean_r(lapply(idx, function(i) sample(i, length(i), replace = TRUE)))
}, numeric(nrow(pairs)))

results <- pairs |>
  mutate(
    r     = point,
    ci_lo = apply(boot, 1, quantile, 0.025, na.rm = TRUE),
    ci_hi = apply(boot, 1, quantile, 0.975, na.rm = TRUE)
  ) |>
  left_join(components, by = "key")

sizes <- long |>
  group_by(key) |>
  summarise(n_tr = mean(n_tr, na.rm = TRUE), n_ho = mean(n_ho, na.rm = TRUE), .groups = "drop")

summary_tbl <- results |>
  select(side, level, component, key, stat, r, ci_lo, ci_hi) |>
  left_join(sizes, by = "key")

arrow::write_parquet(summary_tbl, file.path(PROC_DIR, "component_stability_dev.parquet"))

# =============================================================================
# 5. Print
# =============================================================================

fmt_ci <- function(r, lo, hi) sprintf("%.3f [%+.2f,%+.2f]", r, lo, hi)

print_side <- function(sd, title) {
  cli::cli_h2(title)
  summary_tbl |>
    filter(side == sd) |>
    mutate(val = if_else(stat %in% c("r_self_adj", "r_margin"),
                         fmt_ci(r, ci_lo, ci_hi), sprintf("%.3f", r))) |>
    select(level, component, n_tr, n_ho, stat, val) |>
    pivot_wider(names_from = stat, values_from = val) |>
    mutate(level = factor(level, c("total", "group", "cell", "st")),
           n_tr = round(n_tr), n_ho = round(n_ho, 1)) |>
    arrange(level) |>
    print(n = Inf, width = Inf)
}

print_side("off", "Offense (EPA/play; holdout = last 4 games)")
print_side("def", "Defense (EPA/play, sign flipped: + = good)")
print_side("st",  "Special teams (raw per-play values; no opponent adjustment)")

cli::cli_alert_success("Wrote component_stability_dev.parquet")
