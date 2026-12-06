# =============================================================================
# 17_hyp_team2.R
# Second wave of team-level hypotheses (player, aging, home field, weather/dome,
# travel). Same machinery as 14_hyp_team.R: base rating + β·feature, β fit
# leave-one-season-out on within-season z-scores; views A and B; DEV only.
#
# Features (target games = holdout games in A, games 9-12 in B; everything about
# target games is knowable before kickoff: starters/inactives, schedule, venue,
# weather forecast ≈ observed weather):
#   qb_grid      QB value delta with (k, m0, d) chosen per held-out season on the
#                other seasons (nested); grid k ∈ {50,150,400}, m0 ∈ {0,−.1,−.2},
#                d ∈ {0,.5,1}
#   qb_age       age of the train-period primary QB (Dec 1)
#   qb_age_tgt   mean age of target-game starters
#   off_lost     usage share (targets + non-QB rushes) of players absent in target
#                games minus their absence rate in train games (stars = ≥10% share)
#   def_lost     same for defensive impact plays (sacks, QB hits, TFL, INT, PD, FF)
#   off_age / def_age / team_age   involvement-weighted age (fatigue/decline)
#   team_hfa     team-specific home edge from prior seasons (shrunk) × home share
#   dome_cold    dome team playing outdoors at ≤40°F in target games, net of opponent
#   wind_x_R     rating × mean wind in target games (weather compresses margins)
#   cold_x_R     rating × share of target games ≤32°F
#   west_early   West-coast team playing 1 pm ET away games, net of opponent
# Players: nflverse players table (data/external/nflverse/players.parquet).
#
# Output: data/processed/hyp_team2_results.parquet
# =============================================================================

options(hyp_team_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "14_hyp_team.R"))

ratings_named <- function(rl) map(rl, \(x) setNames(x$rating, x$teams))

players <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |>
  transmute(pid = gsis_id, birth = as.Date(birth_date), pos = position) |> filter(!is.na(pid))

# --- raw per-play ids and game conditions -------------------------------------------------
DEF_ID <- c("sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id", "qb_hit_1_player_id",
            "qb_hit_2_player_id", "tackle_for_loss_1_player_id", "interception_player_id",
            "pass_defense_1_player_id", "pass_defense_2_player_id", "forced_fumble_player_1_player_id",
            "solo_tackle_1_player_id", "solo_tackle_2_player_id", "assist_tackle_1_player_id",
            "assist_tackle_2_player_id")
raw <- map_dfr(DEV_SEASONS, \(s) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)),
  col_select = any_of(c("game_id", "play_id", "posteam", "defteam", "receiver_player_id", "rusher_player_id",
                        "play_type", "start_time", "temp", "wind", "roof", "home_team", "away_team", DEF_ID))) |>
  mutate(season = s, across(any_of(c("temp", "wind")), as.double)))
raw <- raw |> filter(game_id %in% unique(P$game_id))
qb_ids <- players$pid[players$pos == "QB"]

# involvement per (game, team, player): offense = targets + non-QB rushes; defense = impact plays;
# presence = any recorded line (tackles included for defenders)
off_inv <- bind_rows(
  raw |> filter(play_type == "pass", !is.na(receiver_player_id)) |> transmute(season, game_id, team = posteam, pid = receiver_player_id),
  raw |> filter(play_type == "run", !is.na(rusher_player_id), !rusher_player_id %in% qb_ids) |> transmute(season, game_id, team = posteam, pid = rusher_player_id)
) |> count(season, game_id, team, pid, name = "n")
def_long <- raw |> select(season, game_id, team = defteam, all_of(intersect(DEF_ID, names(raw)))) |>
  pivot_longer(-c(season, game_id, team), names_to = "kind", values_to = "pid") |> filter(!is.na(pid))
def_inv <- def_long |> filter(!grepl("tackle_[12]|solo|assist", kind) | grepl("tackle_for_loss", kind)) |>
  count(season, game_id, team, pid, name = "n")
def_pres <- def_long |> distinct(season, game_id, team, pid)
team_games_played <- bind_rows(raw |> distinct(season, game_id, team = home_team), raw |> distinct(season, game_id, team = away_team))

lost_share <- function(inv, pres, v, min_share = .10) {
  tg <- train_games(v); tgt <- VIEW[[v]]$tgt
  tr <- inv |> filter(game_id %in% tg) |> group_by(season, team, pid) |> summarise(n = sum(n), .groups = "drop") |>
    group_by(season, team) |> mutate(share = n / sum(n)) |> ungroup() |> filter(share >= min_share)
  gp <- team_games_played |> semi_join(tr |> distinct(season, team), by = c("season", "team"))
  played <- pres |> distinct(season, game_id, team, pid)
  absent_rate <- function(games) {
    tr |> select(season, team, pid, share) |>
      inner_join(games, by = c("season", "team"), relationship = "many-to-many") |>
      left_join(played |> mutate(p = 1), by = c("season", "game_id", "team", "pid")) |>
      group_by(season, team, pid, share) |> summarise(abs = mean(is.na(p)), .groups = "drop")
  }
  a_tr  <- absent_rate(gp |> filter(game_id %in% tg))
  a_tgt <- absent_rate(tgt |> select(season, team, game_id))
  a_tgt |> left_join(a_tr |> select(season, team, pid, abs_tr = abs), by = c("season", "team", "pid")) |>
    group_by(season, team) |> summarise(lost = sum(share * (abs - coalesce(abs_tr, 0))), .groups = "drop")
}

age_at <- function(pid, season) {
  b <- players$birth[match(pid, players$pid)]
  as.numeric(as.Date(sprintf("%d-12-01", season)) - b) / 365.25
}
inv_age <- function(inv, v) {
  inv |> filter(game_id %in% train_games(v)) |> mutate(age = age_at(pid, season)) |> filter(!is.na(age)) |>
    group_by(season, team) |> summarise(age = weighted.mean(age, n), .groups = "drop")
}

# --- game conditions ----------------------------------------------------------------------------
games <- raw |> group_by(season, game_id, home_team, away_team) |>
  summarise(roof = first(roof), temp = first(na.omit(temp)) %||% NA, wind = first(na.omit(wind)) %||% NA,
            hour = as.integer(str_match(first(start_time), ",? (\\d{1,2}):")[, 2]), .groups = "drop") |>
  mutate(outdoor = roof %in% c("outdoors", "open"))
home_dome <- games |> group_by(season, team = home_team) |> summarise(dome = mean(!outdoor) > .5, .groups = "drop")
west <- function(team, season) team %in% c("SEA", "SF", "LV", "LAC", "ARI") | (team == "LA" & season >= 2016)

cond_features <- function(v, base_ratings) {
  base_long <- imap_dfr(base_ratings, \(r, s) tibble(season = as.integer(s), team = names(r), R = r))
  VIEW[[v]]$tgt |> left_join(games, by = c("season", "game_id")) |>
    mutate(opp = ifelse(team == home_team, away_team, home_team), away = team == away_team) |>
    left_join(home_dome, by = c("season", "team")) |>
    left_join(home_dome |> rename(opp = team, opp_dome = dome), by = c("season", "opp")) |>
    mutate(cold_out = outdoor & coalesce(temp, 60) <= 40,
           dome_cold = (coalesce(dome, FALSE) & cold_out) - (coalesce(opp_dome, FALSE) & cold_out),
           we = (west(team, season) & away & coalesce(hour, 16) <= 13) - (west(opp, season) & !away & coalesce(hour, 16) <= 13),
           wind0 = ifelse(outdoor, coalesce(wind, 0), 0), freezing = outdoor & coalesce(temp, 60) <= 32) |>
    group_by(season, team) |>
    summarise(dome_cold = mean(dome_cold), west_early = mean(we), wind_t = mean(wind0), cold_t = mean(freezing), .groups = "drop") |>
    left_join(base_long, by = c("season", "team")) |>
    mutate(wind_x_R = R * wind_t, cold_x_R = R * cold_t) |> select(-R)
}

# team-specific home edge from prior seasons: (home margin − away margin)/2, shrunk
hfa_tbl <- TG |> left_join(sched |> select(game_id, home_team, location), by = "game_id") |>
  filter(location != "Neutral") |> mutate(home = team == home_team) |>
  group_by(season, team) |> summarise(h = (mean(margin[home]) - mean(margin[!home])) / 2, n = n(), .groups = "drop")
team_hfa <- map_dfr(DEV_SEASONS, function(s) {
  pr <- hfa_tbl |> filter(season < s)
  if (!nrow(pr)) return(tibble(season = s, team = unique(hfa_tbl$team), thfa = 0))
  pr |> group_by(team) |> summarise(dev = sum((h - mean(pr$h)) * n) / (sum(n) + 48), .groups = "drop") |>   # shrink: 3 seasons of games
    transmute(season = s, team, thfa = dev)
})

wave2_features <- function(v, base_ratings, qbf) {
  tg <- train_games(v)
  prim <- db |> filter(game_id %in% tg) |> count(season, team, qb) |> group_by(season, team) |>
    slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |> transmute(season, team, qb_age = age_at(qb, season))
  tgt_age <- VIEW[[v]]$tgt |> left_join(starters, by = c("season", "game_id", "team")) |>
    mutate(a = age_at(qb, season)) |> group_by(season, team) |> summarise(qb_age_tgt = mean(a, na.rm = TRUE), .groups = "drop")
  home_share <- team_features(v, base_ratings) |> select(season, team, home_target)
  imap_dfr(base_ratings, \(r, s) tibble(season = as.integer(s), team = names(r))) |>
    left_join(prim, by = c("season", "team")) |> left_join(tgt_age, by = c("season", "team")) |>
    left_join(lost_share(off_inv, off_inv, v) |> rename(off_lost = lost), by = c("season", "team")) |>
    left_join(lost_share(def_inv, def_pres, v) |> rename(def_lost = lost), by = c("season", "team")) |>
    left_join(inv_age(off_inv, v) |> rename(off_age = age), by = c("season", "team")) |>
    left_join(inv_age(def_inv, v) |> rename(def_age = age), by = c("season", "team")) |>
    mutate(team_age = (off_age + def_age) / 2) |>
    left_join(home_share, by = c("season", "team")) |>
    left_join(team_hfa, by = c("season", "team")) |> mutate(team_hfa = home_target * coalesce(thfa, 0)) |>
    left_join(cond_features(v, base_ratings), by = c("season", "team")) |>
    left_join(qbf, by = c("season", "team"))
}

# --- nested QB grid --------------------------------------------------------------------------------
QB_GRID <- expand_grid(k = c(50, 150, 400), m0 = c(0, -.1, -.2), d = c(0, .5, 1))
nested_qb <- function(rb, view) {
  preds <- pmap(QB_GRID, function(k, m0, d) loso_combine(rb, qb_features(view, k, m0, d), "qb_delta", view))
  rmat <- map(preds, \(p) map2_dbl(p, H[[view]][names(p)], \(x, S) cor(x[S$ok], S$y[S$ok]))) |> do.call(what = rbind)
  ss <- names(rb)
  pick <- map_int(ss, \(s) which.max(rowMeans(rmat[, setdiff(ss, s), drop = FALSE])))
  list(ratings = map2(ss, pick, \(s, i) preds[[i]][[s]]) |> set_names(ss),
       pick = paste(apply(QB_GRID[as.integer(names(which.max(table(pick)))), ], 1, \(x) paste(names(x), x, sep = "=", collapse = ",")), collapse = ""))
}

TESTS2 <- list(qb_age = "qb_age", qb_age_tgt = "qb_age_tgt", off_lost = "off_lost", def_lost = "def_lost",
               star_lost = c("off_lost", "def_lost"), off_age = "off_age", def_age = "def_age", team_age = "team_age",
               team_hfa = "team_hfa", dome_cold = "dome_cold", wind_x_R = "wind_x_R", cold_x_R = "cold_x_R",
               west_early = "west_early", qb_change_star = c("qb_change", "off_lost", "def_lost"),
               qb_sched_star = c("qb_change", "opp_target", "off_lost", "def_lost"))

res <- list(); store <- list()
for (bn in names(BASES)) {
  rb <- list(A = ratings_named(rate(H, BASES[[bn]], "A")), B = ratings_named(rate(H, BASES[[bn]], "B")))
  f1 <- list(A = team_features("A", rb$A), B = team_features("B", rb$B))
  fe <- map(c(A = "A", B = "B"), \(v) wave2_features(v, rb[[v]], f1[[v]] |> select(season, team, qb_change, opp_target)))
  store[[bn]] <- fe
  nqA <- nested_qb(rb$A, "A"); nqB <- nested_qb(rb$B, "B")
  res[[paste("qb_grid", bn)]] <- compare(H, nqA$ratings, nqB$ratings, map(rb$A, unname), map(rb$B, unname)) |>
    mutate(id = "qb_grid", base = bn, coefs = paste("modal pick", nqA$pick), .before = 1)
  for (tn in names(TESTS2)) {
    cols <- TESTS2[[tn]]
    cA <- loso_combine(rb$A, fe$A, cols, "A"); cB <- loso_combine(rb$B, fe$B, cols, "B")
    cf <- coef_full(rb$A, fe$A, cols, "A")
    res[[paste(tn, bn)]] <- compare(H, cA, cB, map(rb$A, unname), map(rb$B, unname)) |>
      mutate(id = tn, base = bn, coefs = paste(names(cf), cf, sep = "=", collapse = " "), .before = 1)
  }
  cli::cli_alert_info("base {bn} done")
}
res <- bind_rows(res)
print(res |> select(id, base, rA, dA, dA_lo, dA_hi, dA_h1, dA_h2, dB, coefs) |>
        mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 250)
cli::cli_alert_info("Feature coverage (A, plain): {paste(names(store$plain$A)[-(1:2)], round(colMeans(!is.na(store$plain$A[-(1:2)])), 2), sep = '=', collapse = ' ')}")
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "hyp_team2_results.parquet"))
saveRDS(store, file.path(PROJ_ROOT, "data", "processed", "hyp_team2_features.rds"))
cli::cli_alert_success("Wrote hyp_team2_results.parquet")
