# =============================================================================
# 63_rest_starters.R
# Week-17 filter, step 2b (user request, 2026-12-11): how many regular
# starters played in the late-season games of locked-in teams?
#
# Play-by-play has no snap counts before 2012, so "played" means the player
# shows up in the play-by-play:
#   offense  the QB (most dropbacks so far), RB1 (most carries so far, QBs
#            excluded), the top 3 targets so far: played = at least one
#            dropback / carry / target in the game
#   defense  the 11 players with the most defensive plays so far (tackles,
#            assists, sacks, passes defensed, INTs): played = at least one
#            defensive play in the game
# "So far" = the team's earlier games this season; games from week 4 on, so
# the regulars rest on at least 3 games. A regular can miss a game for injury
# too, so the comparison is with the same count in other weeks, not with 5/5
# and 11/11. Usage shares (the regulars' share of the team's touches or
# defensive plays) measure partial rest.
# Incomplete-pass targets for 2003–08 come from R/58's description backfill.
# Reads raw play-by-play for DEV seasons 2003–2015 only.
# Input: rest_games_dev.parquet (62_rest_games.R). Output: rest_starters_dev.parquet
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
SEAS <- intersect(DEV_SEASONS, 2003:2015)

DEFC <- c("solo_tackle_1_player_id", "solo_tackle_2_player_id", "assist_tackle_1_player_id", "assist_tackle_2_player_id",
          "assist_tackle_3_player_id", "assist_tackle_4_player_id", "tackle_with_assist_1_player_id",
          "tackle_with_assist_2_player_id", "sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id",
          "pass_defense_1_player_id", "pass_defense_2_player_id", "interception_player_id")
COLS <- c("game_id", "play_id", "season", "week", "season_type", "posteam", "defteam", "qb_dropback", "passer_player_id",
          "rusher_player_id", "receiver_player_id", "rush_attempt", "pass_attempt", "sack", DEFC)
bf <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "target_backfill_dev.parquet")) |> mutate(play_id = as.numeric(play_id))
raw <- map_dfr(SEAS, \(s) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)), col_select = any_of(COLS)) |>
                 filter(season_type == "REG", !is.na(posteam)) |> mutate(play_id = as.numeric(play_id)))
raw <- raw |> left_join(bf, by = c("game_id", "play_id")) |> mutate(receiver = coalesce(receiver_player_id, receiver_bf))
cat(sprintf("Plays %d; share of plays with any defensive player id, by season: %s\n", nrow(raw),
            raw |> mutate(any_d = if_any(all_of(DEFC), \(x) !is.na(x))) |> group_by(season) |> summarise(p = mean(any_d)) |>
              with(paste(season, round(p, 2), collapse = " "))))

# --- per team-game involvement --------------------------------------------------------------------------------------
qbs <- raw |> filter(qb_dropback == 1, !is.na(passer_player_id)) |> distinct(season, passer_player_id)
off <- bind_rows(
  raw |> filter(qb_dropback == 1, !is.na(passer_player_id)) |> transmute(season, week, game_id, team = posteam, p = passer_player_id, kind = "qb"),
  raw |> filter(rush_attempt == 1, !is.na(rusher_player_id), qb_dropback != 1 | is.na(qb_dropback)) |>
    anti_join(qbs, by = c("season", "rusher_player_id" = "passer_player_id")) |> transmute(season, week, game_id, team = posteam, p = rusher_player_id, kind = "rb"),
  raw |> filter(pass_attempt == 1, sack != 1 | is.na(sack), !is.na(receiver)) |> transmute(season, week, game_id, team = posteam, p = receiver, kind = "tgt")) |>
  count(season, week, game_id, team, kind, p)
def <- raw |> select(season, week, game_id, team = defteam, all_of(DEFC)) |> pivot_longer(all_of(DEFC), values_to = "p") |>
  filter(!is.na(p)) |> count(season, week, game_id, team, p) |> mutate(kind = "def")
inv <- bind_rows(off, def)
games <- inv |> distinct(season, week, game_id, team)

# regulars from the team's earlier games, and whether they played
TOPN <- c(qb = 1, rb = 1, tgt = 3, def = 11)
reg <- games |> filter(week >= 4) |> group_by(season, team) |> group_modify(function(g, k) {
  d <- inv |> filter(season == k$season, team == k$team)
  map_dfr(seq_len(nrow(g)), function(i) {
    w <- g$week[i]; prev <- d |> filter(week < w); now <- d |> filter(game_id == g$game_id[i])
    if (n_distinct(prev$game_id) < 3) return(NULL)
    imap_dfr(TOPN, function(n, kd) {
      top <- prev |> filter(kind == kd) |> group_by(p) |> summarise(n = sum(n), .groups = "drop") |> slice_max(n, n = n, with_ties = FALSE)
      nk <- now |> filter(kind == kd)
      # usage share for this kind: regulars' share of the team's count now vs before
      tibble(game_id = g$game_id[i], week = w, kind = kd, n_reg = nrow(top), played = sum(top$p %in% nk$p),
             share_now = sum(nk$n[nk$p %in% top$p]) / max(sum(nk$n), 1),
             share_before = sum(top$n) / max(sum(prev$n[prev$kind == kd]), 1))
    })
  })
}) |> ungroup()

off_s <- reg |> filter(kind != "def") |> group_by(season, team, game_id, week) |>
  summarise(off_played = sum(played), off_n = sum(n_reg),
            off_share_now = sum(share_now[kind != "qb"]) / 2, off_share_before = sum(share_before[kind != "qb"]) / 2, .groups = "drop")
def_s <- reg |> filter(kind == "def") |> transmute(season, team, game_id, def_played = played, def_n = n_reg,
                                                   def_share_now = share_now, def_share_before = share_before)
ST <- off_s |> left_join(def_s, by = c("season", "team", "game_id"))

# --- compare with lock status ------------------------------------------------------------------------------------------
RG <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "rest_games_dev.parquet")) |> select(game_id, team, status, modal_seed, lead_share)
ST <- ST |> left_join(RG, by = c("game_id", "team")) |> mutate(status = coalesce(status, "weeks 4–14"),
  wk = if_else(week < 15, "4–14", as.character(week)))
cli::cli_h2("Regular starters who played (offense of 5: QB, RB1, top-3 targets; defense of 11)")
print(ST |> group_by(status, wk) |>
        summarise(n = n(), off_all = mean(off_played == off_n), def_le8 = mean(def_played <= 8, na.rm = TRUE),
                  off_played = mean(off_played), def_played = mean(def_played, na.rm = TRUE),
                  off_usage = mean(off_share_now - off_share_before), def_usage = mean(def_share_now - def_share_before, na.rm = TRUE),
                  .groups = "drop") |>
        arrange(match(status, c("weeks 4–14", "still playing for something", "eliminated", "locked in")), wk) |>
        mutate(across(where(is.double), \(x) round(x, 2))), n = Inf, width = 160)
cat("Locked-in team-games, one row each:\n")
print(ST |> filter(status == "locked in") |> arrange(season, week) |>
        transmute(season, week, team, seed = modal_seed, qb_share = round(lead_share, 2), off = paste0(off_played, "/", off_n),
                  def = paste0(def_played, "/", def_n), off_usage = round(off_share_now - off_share_before, 2),
                  def_usage = round(def_share_now - def_share_before, 2)), n = Inf)
write_parquet(ST, file.path(PROJ_ROOT, "data", "processed", "rest_starters_dev.parquet"))
