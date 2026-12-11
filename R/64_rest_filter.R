# =============================================================================
# 64_rest_filter.R
# Week-17 filter, step 3 (user decision 2026-12-11): games in which a team
# rested its starters do not measure team strength. Teams announce the plan
# before kickoff; we have no record of the announcements, so the in-game
# evidence stands in for them. Flagged games are to be left out of fitting,
# rating and scoring (both teams' sides), not predicted.
#
# A team-game is a rest game if all of:
#   1. weeks 15–17, and the team had clinched a playoff spot entering the week
#      (R/61; seed locked or not). Outside that, a missing starter is an
#      injury or a benching, which is part of what we predict.
#   2. starters were held out while the game was still close (|score| ≤ 14 at
#      the snap), so blowout pulls do not count:
#      QB   the reference starter took < half of the close dropbacks, and
#           he started the team's next game (playoff or regular season),
#           which rules out injury and benching. Reference = the previous
#           game's starter; in weeks 15–17, the starter of the last game
#           before week 15 (so a week-16 rest start does not become it)
#      REGULARS  RB1 + top-3 targets (offense) or the top-11 defenders
#           (defense), from the team's earlier games: their share of the
#           team's close-state touches / defensive plays fell by ≥ OFF_DROP
#           (0.45) or ≥ DEF_DROP (0.30) from their share in earlier games
#   Seed locked (R/61): QB or REGULARS. Playoff spot clinched but seed still
#   open: QB only; the regulars signs fire there no more often than in
#   ordinary weeks 4–14 (injuries, rotation), so they would add false flags.
#   Rates in ordinary weeks 4–14: QB 1.5%, defense 0.1–1.2%, offense 1.9%.
# A game is flagged if either team rests. User rulings on lookalikes override (RULINGS). Reads raw play-by-play for DEV 2002–2015 only.
# Output: data/processed/rest_filter_dev.parquet (team-game rows, weeks ≥ 4)
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
SEAS <- intersect(DEV_SEASONS, 2002:2015)
CLOSE <- 14; DEF_DROP <- 0.30; OFF_DROP <- 0.45

DEFC <- c("solo_tackle_1_player_id", "solo_tackle_2_player_id", "assist_tackle_1_player_id", "assist_tackle_2_player_id",
          "assist_tackle_3_player_id", "assist_tackle_4_player_id", "tackle_with_assist_1_player_id",
          "tackle_with_assist_2_player_id", "sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id",
          "pass_defense_1_player_id", "pass_defense_2_player_id", "interception_player_id")
COLS <- c("game_id", "play_id", "season", "week", "season_type", "posteam", "defteam", "score_differential", "qb_dropback",
          "passer_player_id", "rusher_player_id", "receiver_player_id", "rush_attempt", "pass_attempt", "sack", DEFC)
bf <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "target_backfill_dev.parquet")) |> mutate(play_id = as.numeric(play_id))
raw <- map_dfr(SEAS, \(s) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)), col_select = any_of(COLS)) |>
                 filter(season_type %in% c("REG", "POST"), !is.na(posteam)) |> mutate(play_id = as.numeric(play_id)))
raw <- raw |> left_join(bf, by = c("game_id", "play_id")) |>
  mutate(receiver = coalesce(receiver_player_id, receiver_bf), close = abs(coalesce(score_differential, 0)) <= CLOSE)

# --- QB: previous starter, close-state share, next starter ------------------------------------------------------------
dbk <- raw |> filter(qb_dropback == 1, !is.na(passer_player_id))
source(file.path(PROJ_ROOT, "R", "_starter.R"))              # first dropback, trick plays skipped
gq <- dbk |> transmute(season, season_type, week, game_id, team = posteam, play_id, qb = passer_player_id) |> pick_starters() |>
  transmute(season, season_type, week, game_id, team, starter = qb) |>
  arrange(season, team, season_type != "REG", week) |> group_by(season, team) |>
  mutate(prev_starter = lag(starter), next_starter = lead(starter),
         # weeks 15–17: the reference QB is the starter of the last game before week 15 (a week-16 rest start is not it)
         pre15 = last(starter[season_type == "REG" & week < 15]),
         prev_starter = if_else(season_type == "REG" & week >= 15, pre15, prev_starter)) |> ungroup()
qsh <- dbk |> filter(close) |> left_join(gq |> select(game_id, team, prev_starter), by = c("game_id", "posteam" = "team")) |>
  group_by(game_id, team = posteam) |> summarise(qb_close_share = mean(passer_player_id == prev_starter), n_close_db = n(), .groups = "drop")

# --- regulars: close-state usage share vs earlier games ---------------------------------------------------------------
REG <- raw |> filter(season_type == "REG")
qbs <- dbk |> distinct(season, passer_player_id)
inv <- bind_rows(
  REG |> filter(rush_attempt == 1, !is.na(rusher_player_id), qb_dropback != 1 | is.na(qb_dropback)) |>
    anti_join(qbs, by = c("season", "rusher_player_id" = "passer_player_id")) |> transmute(season, week, game_id, team = posteam, p = rusher_player_id, kind = "rb", close),
  REG |> filter(pass_attempt == 1, sack != 1 | is.na(sack), !is.na(receiver)) |> transmute(season, week, game_id, team = posteam, p = receiver, kind = "tgt", close),
  REG |> select(season, week, game_id, team = defteam, close, all_of(DEFC)) |> pivot_longer(all_of(DEFC), values_to = "p") |>
    filter(!is.na(p)) |> transmute(season, week, game_id, team, p, kind = "def", close)) |>
  count(season, week, game_id, team, kind, p, close)
TOPN <- c(rb = 1, tgt = 3, def = 11)
games <- inv |> distinct(season, week, game_id, team) |> filter(week >= 4)
usage <- games |> group_by(season, team) |> group_modify(function(g, k) {
  d <- inv |> filter(season == k$season, team == k$team)
  map_dfr(seq_len(nrow(g)), function(i) {
    prev <- d |> filter(week < g$week[i]); now <- d |> filter(game_id == g$game_id[i], close)
    if (n_distinct(prev$game_id) < 3) return(NULL)
    sh <- imap_dbl(TOPN, function(n, kd) {
      tp <- prev |> filter(kind == kd) |> group_by(p) |> summarise(n = sum(n), .groups = "drop")
      top <- tp |> slice_max(n, n = n, with_ties = FALSE); nk <- now |> filter(kind == kd)
      if (sum(nk$n) == 0) return(NA_real_)
      sum(nk$n[nk$p %in% top$p]) / sum(nk$n) - sum(top$n) / sum(tp$n)
    })
    tibble(game_id = g$game_id[i], week = g$week[i], off_drop = mean(sh[c("rb", "tgt")], na.rm = TRUE), def_drop = sh[["def"]])
  })
}) |> ungroup()

# --- combine -------------------------------------------------------------------------------------------------------------
SL <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "seed_lock_dev.parquet"))
RULINGS <- tribble(~season, ~week, ~team, ~ruling,
                   2011L, 16L, "PIT", FALSE, 2005L, 16L, "CHI", FALSE, 2002L, 17L, "TB", FALSE)
RF <- usage |> left_join(gq |> filter(season_type == "REG") |> select(game_id, team, starter, prev_starter, next_starter), by = c("game_id", "team")) |>
  left_join(qsh, by = c("game_id", "team")) |>
  left_join(SL |> select(season, week = entry_week, team, locked, p_playoff, modal_seed), by = c("season", "week", "team")) |>
  mutate(clinched = coalesce(p_playoff == 1, FALSE) & week >= 15,
         qb_rest = coalesce(qb_close_share < 0.5, FALSE) & coalesce(next_starter == prev_starter, FALSE),
         reg_rest = coalesce(off_drop <= -OFF_DROP, FALSE) | coalesce(def_drop <= -DEF_DROP, FALSE),
         locked_in = clinched & coalesce(locked, FALSE),
         rest = (locked_in & (qb_rest | reg_rest)) | (clinched & !locked_in & qb_rest)) |>
  # user rulings on lookalikes (2026-12-11, after checking the games): 2011 PIT wk 16, 2005 CHI wk 16 and
  # 2002 TB wk 17 are not rest games and stay in the modeling (TB: Brad Johnson was injured, out weeks 16 and 17)
  left_join(RULINGS, by = c("season", "week", "team")) |> mutate(rest = coalesce(ruling, rest)) |> select(-ruling)

cli::cli_h2("How often each sign fires (team-games)")
print(RF |> mutate(grp = case_when(week < 15 ~ "weeks 4–14", clinched & coalesce(locked, FALSE) ~ "15–17 locked", clinched ~ "15–17 clinched, seed open",
                                   p_playoff == 0 ~ "15–17 eliminated", TRUE ~ "15–17 in the hunt")) |>
        group_by(grp) |> summarise(n = n(), any_sign = mean(qb_rest | reg_rest), qb = mean(qb_rest), off_drop_hit = mean(off_drop <= -OFF_DROP, na.rm = TRUE),
                                   def_drop_hit = mean(def_drop <= -DEF_DROP, na.rm = TRUE), .groups = "drop") |>
        mutate(across(where(is.double), \(x) round(x, 3))))
cli::cli_h2("Rest games (clinched, weeks 15–17)")
print(RF |> filter(rest) |> arrange(season, week) |>
        transmute(season, week, team, seed = modal_seed, locked, qb_close = round(qb_close_share, 2), qb_back_next = next_starter == prev_starter,
                  off_drop = round(off_drop, 2), def_drop = round(def_drop, 2), by = paste0(if_else(qb_rest, "QB ", ""), if_else(reg_rest, "regulars", ""))), n = Inf)
cat("Clinched team-games NOT flagged:\n")
print(RF |> filter(clinched, !rest) |> arrange(season, week) |>
        transmute(season, week, team, seed = modal_seed, locked, qb_close = round(qb_close_share, 2), off_drop = round(off_drop, 2), def_drop = round(def_drop, 2)), n = Inf)
write_parquet(RF, file.path(PROJ_ROOT, "data", "processed", "rest_filter_dev.parquet"))
