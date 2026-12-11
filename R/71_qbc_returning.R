# =============================================================================
# 71_qbc_returning.R
# Does the starter-change flag (qbc) misfire on a returning starter?
# (user, 2026-12-11: a backup starts week 1, the real starter returns in week
# 2 or 3.) Diagnostic only; nothing adopted.
#
# qbc (R/36) = today's starter is not the team's most-used QB so far this
# season. If a backup starts the opening games, the regular starter is flagged
# (−1.1 points in the adopted blend) when he comes back. qbv, which compares
# the starter's value with the team's QB mix so far, already credits him.
#
# Each flagged team-game (week ≥ 2) is classed by who the starter is:
#   returning  he led this team in dropbacks last season, or started its
#              week-1 game this season (the team's regular starter coming back)
#   other      everyone else (backups, new starters, rookies)
# Residual = margin − (adopted blend + home), signed to the flagged side; a
# positive mean means the model under-rates that side (the flag over-penalizes).
# Also: the share of flagged team-games in weeks 2–4 that are returning starters.
# Reads pbp_clean for DEV seasons only (≤ 2015).
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_starter.R"))
db <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
  filter(game_type == "REG", season <= 2015, qb_dropback == 1) |>
  select(season, week, game_id, play_id, team = posteam, passer_player_id, rusher_player_id, epa) |> collect() |>
  filter(!is.na(epa), !is.na(team)) |> mutate(qb = coalesce(passer_player_id, rusher_player_id)) |> filter(!is.na(qb))
stopifnot(max(db$season) <= 2015)
st <- pick_starters(db) |> select(season, week, game_id, team, starter = qb)
last_lead <- db |> count(season, team, qb) |> group_by(season, team) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |>
  transmute(season = season + 1, team, last_lead = qb)
wk1 <- st |> group_by(season, team) |> slice_min(week, n = 1) |> ungroup() |> select(season, team, wk1_starter = starter)
side <- st |> filter(week >= 2) |> left_join(last_lead, by = c("season", "team")) |> left_join(wk1, by = c("season", "team"))
side$primary <- pmap_chr(side |> select(season, team, week), function(season, team, week) {
  x <- db[db$season == season & db$team == team & db$week < week, "qb", drop = TRUE]; if (!length(x)) NA_character_ else names(which.max(table(x))) })
side <- side |> mutate(flag = is.na(primary) | starter != primary,
                       back = coalesce(starter == last_lead, FALSE) | coalesce(starter == wk1_starter, FALSE),
                       class = case_when(!flag ~ "not flagged", back ~ "returning", TRUE ~ "other"))
cat("Flagged team-games (qbc side = 1), weeks 2–17, DEV 2001–15:\n")
print(side |> filter(flag) |> mutate(wk = cut(week, c(1, 4, 8, 12, 17), labels = c("2-4", "5-8", "9-12", "13-17"))) |>
        count(wk, class) |> pivot_wider(names_from = class, values_from = n) |> mutate(share_returning = round(returning / (returning + other), 3)))

G <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "qb_prior_game_preds.parquet")) |>
  left_join(read_parquet(file.path(PROJ_ROOT, "data", "processed", "weekly_prior_dev.parquet")) |> select(game_id, home_team, away_team, home), by = "game_id")
G$res <- residuals(lm(margin ~ blend + home, data = G))
S <- bind_rows(G |> transmute(game_id, week, team = home_team, sgn = 1, res, qbv),
               G |> transmute(game_id, week, team = away_team, sgn = -1, res, qbv)) |>
  inner_join(side |> select(game_id, team, class), by = c("game_id", "team")) |>
  mutate(res_side = sgn * res, qbv_side = sgn * qbv)
cli::cli_h2("Adopted blend residual for the flagged side (points; + = model under-rates it), DEV 2003–15, rest games out")
print(S |> group_by(class) |> summarise(team_games = n(), mean_res = mean(res_side), se = sd(res_side) / sqrt(n()), mean_qbv_diff = mean(qbv_side), .groups = "drop") |>
        mutate(across(where(is.double), \(x) round(x, 2))))
cat("\nReturning starters by week bucket:\n")
print(S |> filter(class == "returning") |> mutate(wk = cut(week, c(1, 4, 8, 12, 17), labels = c("2-4", "5-8", "9-12", "13-17"))) |>
        group_by(wk) |> summarise(n = n(), mean_res = round(mean(res_side), 2), se = round(sd(res_side) / sqrt(n()), 2)))
pl <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet"), col_select = c("gsis_id", "display_name"))
cat("\nExamples (returning, weeks 2–4):\n")
print(side |> filter(class == "returning", week <= 4) |> mutate(starter = pl$display_name[match(starter, pl$gsis_id)], primary = pl$display_name[match(primary, pl$gsis_id)]) |>
        select(season, week, team, starter, primary) |> head(20))
write_parquet(side, file.path(PROJ_ROOT, "data", "processed", "qbc_returning_dev.parquet"))
