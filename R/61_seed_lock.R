# =============================================================================
# 61_seed_lock.R
# Games where a team has nothing to play for (user request in the walkthrough
# doc, 2026-12-11): late-season games of a team whose playoff seed is already
# fixed. Step 1 of the week-17 filter: which teams were locked, entering each
# of weeks 15, 16 and 17.
#
# Method: nflseedR (full NFL tiebreakers, 6 seeds and 2 byes per conference,
# the 2002–2019 format). Results through week w−1 are fixed, and the remaining
# regular-season games are simulated (nflseedR's default game model), 2,000
# seasons per (season, w). A team is locked entering week w if its seed
# (1–6, or out) is the same in every simulation. A seed change that needs a
# combination of outcomes rarer than ~1 in 700 can be missed; such a team is
# treated as locked, which is also how a coach would treat it.
#
# 2001 is skipped: it used the old division alignment, which nflseedR does not
# carry. DEV only; uses schedules (no play-by-play).
# Output: data/processed/seed_lock_dev.parquet
#   season, entry_week, team, n_seeds (distinct seeds over sims), modal_seed
#   (NA = out), p_modal, p_playoff, seed_min, seed_max, locked
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow); library(nflseedR) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
SEASONS <- intersect(DEV_SEASONS, 2002:2015)
N_SIM <- 2000L

sched <- read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(season %in% SEASONS, game_type == "REG") |>
  select(season, game_type, week, away_team, home_team, result, location) |>
  mutate(away_rest = 7L, home_rest = 7L)
stopifnot(all(unique(c(sched$home_team, sched$away_team)) %in% nflseedR::divisions$team))

set.seed(61)
out <- map_dfr(SEASONS, function(s) map_dfr(15:17, function(w) {
  g <- sched |> filter(season == s) |> mutate(result = if_else(week >= w, NA_real_, result))
  st <- nfl_simulations(g, playoff_seeds = 6L, byes_per_conf = 2L, simulations = N_SIM, chunks = 2L,
                        sim_include = "REG", verbosity = "NONE")$standings
  x <- st |> as_tibble() |> mutate(seed = conf_rank) |>
    group_by(team) |>
    summarise(n_seeds = n_distinct(seed), modal_seed = as.integer(names(which.max(table(coalesce(seed, 0L))))),
              p_modal = max(table(coalesce(seed, 0L))) / n(), p_playoff = mean(!is.na(seed)),
              seed_min = suppressWarnings(min(seed, na.rm = TRUE)), seed_max = suppressWarnings(max(seed, na.rm = TRUE)),
              .groups = "drop") |>
    mutate(modal_seed = na_if(modal_seed, 0L), seed_min = if_else(is.finite(seed_min), as.integer(seed_min), NA_integer_),
           seed_max = if_else(is.finite(seed_max), as.integer(seed_max), NA_integer_),
           locked = n_seeds == 1, season = s, entry_week = w)
  cli::cli_alert_info("{s} entering week {w}: locked in the playoffs {sum(x$locked & x$p_playoff == 1)}, eliminated {sum(x$p_playoff == 0)}")
  x
}))
cli::cli_h2("Locked playoff teams (seed fixed), by entry week")
print(out |> filter(locked, p_playoff == 1) |> arrange(season, entry_week, modal_seed) |>
        group_by(season, entry_week) |> summarise(teams = paste0(team, "(", modal_seed, ")", collapse = " "), .groups = "drop"), n = Inf)
write_parquet(out |> relocate(season, entry_week), file.path(PROJ_ROOT, "data", "processed", "seed_lock_dev.parquet"))
