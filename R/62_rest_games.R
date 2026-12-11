# =============================================================================
# 62_rest_games.R
# Week-17 filter, step 2 (user request, 2026-12-11): do teams whose seed is
# locked (61_seed_lock.R) actually play differently, and what does it do to
# the model's scores?
#
# 1. Flag: a team is "locked" for a week-15/16/17 game if its playoff seed was
#    fixed in every simulation entering that week (playoff teams only;
#    eliminated teams are reported separately). 2003–2015 (the preseason table starts in 2003).
# 2. Starters: the team's leading QB so far (dropbacks, weeks before the
#    game). His share of the team's dropbacks in the game, and whether he
#    took the first dropback.
# 3. Results: margin from the flagged team's side minus (a) our adopted
#    prediction (stage A + smooth fade, LOSO) and (b) the closing spread.
#    The spread is used only to describe the flagged games, never as an input.
# 4. Scores: r of our prediction, the spread and nfelo, by week bucket, with
#    and without the flagged games (the same game set for all three).
# Diagnostic; changes nothing in the model.
# Output: data/processed/rest_games_dev.parquet (one row per team-game, weeks 15–17)
# =============================================================================

options(preseason_lib = TRUE, preseason_rest_filter = FALSE)   # needs all games
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A$pred; G$blend <- stageB_smooth(A$pred)

SL <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "seed_lock_dev.parquet"))

# --- QB share per team-game ----------------------------------------------------------------------------------------
db <- tibble(season = P$season, week = P$week, game_id = P$game_id, team = P$posteam, qb = P$passer_player_id,
             play_id = P$play_id, d = P$qb_dropback) |> filter(d == 1, !is.na(qb), !is.na(team))
tg_qb <- db |> group_by(season, week, game_id, team, qb) |> summarise(n = n(), first = min(play_id), .groups = "drop")
lead <- tg_qb |> group_by(season, team) |> arrange(week, .by_group = TRUE) |>
  group_modify(\(d, k) { wk <- sort(unique(d$week))
    map_dfr(wk, \(w) { prev <- d |> filter(week < w) |> group_by(qb) |> summarise(n = sum(n), .groups = "drop")
      tibble(week = w, lead_qb = if (nrow(prev)) prev$qb[which.max(prev$n)] else NA_character_) }) }) |> ungroup()
share <- tg_qb |> group_by(season, week, game_id, team) |>
  summarise(team_db = sum(n), first_qb = qb[which.min(first)], .groups = "drop") |>
  left_join(lead, by = c("season", "team", "week")) |>
  left_join(tg_qb |> select(game_id, team, lead_qb = qb, lead_n = n), by = c("game_id", "team", "lead_qb")) |>
  mutate(lead_share = coalesce(lead_n, 0L) / team_db, lead_first = first_qb == lead_qb)

# --- team-game table, weeks 15–17 -----------------------------------------------------------------------------------
side <- function(is_h) G |> transmute(season, week, game_id, team = if (is_h) home_team else away_team,
                                      opp = if (is_h) away_team else home_team, sgn = if (is_h) 1 else -1,
                                      margin = sgn * margin, pred = sgn * blend, spread = sgn * spread_line, bucket)
TGm <- bind_rows(side(TRUE), side(FALSE)) |> filter(season >= 2002) |>
  left_join(SL |> select(season, week = entry_week, team, locked, p_playoff, modal_seed, p_modal), by = c("season", "week", "team")) |>
  left_join(SL |> select(season, week = entry_week, opp = team, opp_locked = locked, opp_p_playoff = p_playoff), by = c("season", "week", "opp")) |>
  left_join(share |> select(game_id, team, lead_share, lead_first), by = c("game_id", "team")) |>
  mutate(status = case_when(week < 15 ~ "weeks 1–14",
                            locked & p_playoff == 1 ~ "locked in",
                            p_playoff == 0 ~ "eliminated",
                            TRUE ~ "still playing for something"),
         res_model = margin - pred, res_spread = margin - spread)

cli::cli_h2("Who is locked, and do their starters play? (team-games, 2003–15)")
summ <- TGm |> group_by(status, week = if_else(week < 15, "1–14", as.character(week))) |>
  summarise(n = n(), qb_share = median(lead_share, na.rm = TRUE), qb_share_mean = mean(lead_share, na.rm = TRUE),
            qb_under_half = mean(lead_share < 0.5, na.rm = TRUE), qb_not_first = mean(!lead_first, na.rm = TRUE),
            res_model = mean(res_model), res_spread = mean(res_spread), .groups = "drop") |>
  arrange(match(status, c("weeks 1–14", "still playing for something", "eliminated", "locked in")), week)
print(summ |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 160)

cli::cli_h2("Locked-in team-games: margin vs our prediction and vs the spread (team's side, points)")
lk <- TGm |> filter(status == "locked in")
se <- \(x) sd(x) / sqrt(length(x))
cat(sprintf("n %d; vs our model %+.2f (se %.2f); vs spread %+.2f (se %.2f); spread − our model %+.2f\n",
            nrow(lk), mean(lk$res_model), se(lk$res_model), mean(lk$res_spread), se(lk$res_spread), mean(lk$spread - lk$pred)))
for (cut_ in c("starter played (share ≥ 0.5)", "starter rested (share < 0.5)")) {
  x <- if (grepl("rested", cut_)) lk |> filter(lead_share < 0.5) else lk |> filter(lead_share >= 0.5)
  cat(sprintf("  %-30s n %3d; vs our model %+.2f (se %.2f); vs spread %+.2f (se %.2f); spread − ours %+.2f\n", cut_, nrow(x),
              mean(x$res_model), se(x$res_model), mean(x$res_spread), se(x$res_spread), mean(x$spread - x$pred)))
}
cat("Locked-in teams by seed and week:\n")
print(lk |> count(week, seed = modal_seed) |> pivot_wider(names_from = seed, values_from = n, values_fill = 0))
cat("Locked-in team-games with the starter under half the dropbacks:\n")
print(lk |> filter(lead_share < 0.5) |> select(season, week, team, opp, seed = modal_seed, lead_share, margin, pred, spread) |>
        mutate(across(where(is.double), \(x) round(x, 2))), n = Inf)

# --- scores with and without flagged games --------------------------------------------------------------------------
flag_g <- TGm |> filter(status == "locked in") |> distinct(game_id) |> pull()
G$flagged <- G$game_id %in% flag_g
cli::cli_h2("Scores, 2003–15: all games vs games with a locked-in team removed ({length(flag_g)} games)")
G2 <- G |> filter(season >= 2002)
sc_all <- make_scorer(G2, all_label = "1-17"); sc_cut <- make_scorer(G2 |> filter(!flagged), all_label = "1-17")
tab <- bind_rows(sc_all$summ("blend", label = "ours, all"), sc_cut$summ("blend", label = "ours, flagged out"),
                 sc_all$summ("spread_line", label = "spread, all"), sc_cut$summ("spread_line", label = "spread, flagged out"))
print(sc_all$wide(tab), width = 200)
nfs <- nf_seasons
tab2 <- bind_rows(sc_all$summ("blend", nfs, "ours 2009–15, all"), sc_cut$summ("blend", nfs, "ours 2009–15, flagged out"),
                  sc_all$summ("nfelo_live", nfs, "nfelo 2009–15, all"), sc_cut$summ("nfelo_live", nfs, "nfelo 2009–15, flagged out"))
print(sc_all$wide(tab2), width = 200)
write_parquet(TGm |> filter(week >= 15), file.path(PROJ_ROOT, "data", "processed", "rest_games_dev.parquet"))
