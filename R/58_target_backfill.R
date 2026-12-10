# =============================================================================
# 58_target_backfill.R
# Receiver ids for incomplete passes, 2003-08 (follow-up to R/56, 2026-12-10).
# In nflverse pbp, incomplete passes carry a receiver id only in 2001-02 and
# 2009+; in 2003-08 almost none do, so per-target WR/TE stats were limited
# to 2009-15. The play description names the intended receiver
# ("... pass incomplete short left to 81-T.Owens"), so the id can be
# recovered: parse the abbreviated name after " to ", then look it up among
# the team-season's receivers and rushers whose ids nflverse does give
# (completions, carries). A name that maps to more than one id in the
# team-season is left blank.
# Validation: run the same recovery on the incompletions that do have ids
# (2001-02, 2009-15) and check agreement.
# Reads raw DEV seasons only (2001-2015).
# Output: data/processed/target_backfill_dev.parquet (game_id, play_id,
#   receiver_bf) for pass plays with no receiver id
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
stopifnot(max(DEV_SEASONS) <= 2015)
COLS <- c("game_id", "play_id", "season", "posteam", "desc", "play_type", "pass_attempt", "sack", "complete_pass",
          "receiver_player_id", "receiver_player_name", "rusher_player_id", "rusher_player_name")
R <- map_dfr(DEV_SEASONS, \(s) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)), col_select = all_of(COLS)))
stopifnot(all(R$season %in% DEV_SEASONS))

# name lookup: (season, team, name) -> id, from plays where nflverse gives both
LK <- bind_rows(R |> transmute(season, posteam, name = receiver_player_name, id = receiver_player_id),
                R |> transmute(season, posteam, name = rusher_player_name, id = rusher_player_id)) |>
  filter(!is.na(name), !is.na(id), !is.na(posteam)) |> distinct() |>
  group_by(season, posteam, name) |> filter(n_distinct(id) == 1) |> ungroup() |> distinct(season, posteam, name, id)

# intended receiver from the description: the abbreviated name after " to " (jersey number optional)
RX <- " to (?:[0-9]{1,2}-)?([A-Z][A-Za-z]{0,3}\\.[ ]?[A-Z][A-Za-z'\\-]+(?: (?:Jr|Sr|II|III|IV)\\.?)?)"
PA <- R |> filter(play_type == "pass", coalesce(sack, 0) == 0, coalesce(pass_attempt, 0) == 1, !is.na(posteam)) |>
  mutate(name = str_match(desc, RX)[, 2] |> str_remove("\\.$") |> str_replace("\\. ", "."),
         inc = coalesce(complete_pass, 0) == 0) |>
  left_join(LK, by = c("season", "posteam", "name"))
# fallback for names written differently in the description and in nflverse ("A.Randle" vs "A.Randle El",
# "R.Moss" vs "Ra.Moss"): same first letter, nflverse surname starts with the parsed surname, unique in the team-season
sur <- \(x) str_remove(x, "^[^.]*\\.")
FB <- PA |> filter(is.na(id), !is.na(name)) |> distinct(season, posteam, name) |>
  inner_join(LK |> rename(lk_name = name), by = c("season", "posteam"), relationship = "many-to-many") |>
  filter(substr(lk_name, 1, 1) == substr(name, 1, 1), startsWith(sur(lk_name), sur(name))) |>
  group_by(season, posteam, name) |> filter(n_distinct(id) == 1) |> summarise(id_fb = first(id), .groups = "drop")
PA <- PA |> left_join(FB, by = c("season", "posteam", "name")) |> mutate(fb = is.na(id) & !is.na(id_fb), id = coalesce(id, id_fb)) |> select(-id_fb)

cli::cli_h1("Coverage and validation")
cov <- PA |> filter(inc) |> group_by(season) |>
  summarise(incompletions = n(), nflverse_id = mean(!is.na(receiver_player_id)), name_parsed = mean(!is.na(name)),
            recovered = mean(!is.na(id)), agree = mean(id[!is.na(id) & !is.na(receiver_player_id)] == receiver_player_id[!is.na(id) & !is.na(receiver_player_id)]),
            .groups = "drop")
print(cov |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
val <- PA |> filter(!is.na(receiver_player_id), !is.na(id))
cat(sprintf("Agreement where nflverse has the id (all pass attempts, 2001-15): %.4f over %d plays\n", mean(val$id == val$receiver_player_id), nrow(val)))
cat(sprintf("  by the fallback match only: %.4f over %d plays\n", mean(val$id[val$fb] == val$receiver_player_id[val$fb]), sum(val$fb)))
cat(sprintf("  completions only: %.4f; incompletions only: %.4f\n", mean(val$id[!val$inc] == val$receiver_player_id[!val$inc]), mean(val$id[val$inc] == val$receiver_player_id[val$inc])))
# completions without "to" in the desc can't be parsed; for incompletions in the gap years, how many unparsed are throwaways?
gap <- PA |> filter(inc, season %in% 2003:2008, is.na(receiver_player_id))
cat(sprintf("2003-08 incompletions without id: %d; name parsed %.3f; id recovered %.3f; no ' to ' in desc %.3f (throwaways, spikes, etc.)\n",
            nrow(gap), mean(!is.na(gap$name)), mean(!is.na(gap$id)), mean(!grepl(" to ", gap$desc))))
cat("Unrecovered names (sample):\n"); print(head(sort(table(gap$name[is.na(gap$id) & !is.na(gap$name)]), decreasing = TRUE), 10))

OUT <- PA |> filter(is.na(receiver_player_id), !is.na(id)) |> select(game_id, play_id, receiver_bf = id)
write_parquet(OUT, file.path(PROJ_ROOT, "data", "processed", "target_backfill_dev.parquet"))
cli::cli_alert_success("Wrote target_backfill_dev.parquet ({nrow(OUT)} plays)")
