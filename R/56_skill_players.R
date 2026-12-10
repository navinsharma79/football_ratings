# =============================================================================
# 56_skill_players.R
# Are RB and WR/TE stats useful for valuing those players individually?
# (user, 2026-12-10). DEV only, no xEPA machinery (light on memory).
# Data limits: carries and completions carry player ids every DEV season;
# incomplete targets only in 2001-02 and 2009-15, so per-target stats use
# 2009-15; CPOE-style catch over expected and YAC over expected need air
# yards (2006+).
# Stats (per opportunity):
#   RB (designed runs by RB/FB; scrambles, kneels excluded): EPA/carry minus the
#     defense's season mean (opp-adjusted), success rate, explosive rate (10+
#     yds), stuff rate (≤ 0 yds); and each one relative to the team's other
#     backs that season (removes line and scheme).
#   WR/TE (targets 2009-15): EPA/target (opp-adjusted), success, catch over
#     expected (complete − cp), YAC over expected per catch (2006-15),
#     aDOT and target share (role, not skill); and EPA/target relative to the
#     team's other receivers (removes the QB).
# Tests:
#   1. split-half reliability (odd vs even weeks) and the stabilization point
#      K = n·(1 − r)/r (opportunities where signal = noise)
#   2. year to year, stayers vs players who changed teams: a skill should
#      travel with the player
#   3. team level: next season's offensive EPA/play ~ last season's + the
#      change in RB / WR quality, with an honest roster (players credited in
#      the team's first game; values shrunk with K from test 1, known
#      before the season)
# Output: data/processed/skill_players_dev.parquet (player-season stats)
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
P <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "dev_plays.parquet")) |>
  select(season, week, game_id, game_date, posteam, defteam, play_type, qb_scramble, qb_kneel, sack, rusher_player_id, receiver_player_id,
         epa, success, yards_gained, complete_pass, cp, yards_after_catch, xyac_mean_yardage, air_yards, interception) |> collect()
stopifnot(all(P$season %in% DEV_SEASONS))
POS <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |> select(id = gsis_id, position) |> filter(!is.na(id)) |> distinct(id, .keep_all = TRUE)
z <- \(x) coalesce(as.numeric(x), 0)

# --- opportunities ------------------------------------------------------------------------------------------
RU <- P |> filter(play_type == "run", z(qb_scramble) == 0, z(qb_kneel) == 0, !is.na(rusher_player_id), !is.na(epa)) |>
  left_join(POS, by = c("rusher_player_id" = "id")) |> filter(position %in% c("RB", "FB")) |>
  group_by(season, defteam) |> mutate(epa_adj = epa - mean(epa)) |> ungroup() |>
  transmute(season, week, game_id, game_date, team = posteam, id = rusher_player_id, epa = epa_adj, success = z(success),
            expl = as.numeric(yards_gained >= 10), stuff = as.numeric(yards_gained <= 0))
TG <- P |> filter(play_type == "pass", z(sack) == 0, !is.na(receiver_player_id), !is.na(epa), season >= 2006) |>
  left_join(POS, by = c("receiver_player_id" = "id")) |> filter(position %in% c("WR", "TE")) |>
  group_by(season, defteam) |> mutate(epa_adj = epa - mean(epa)) |> ungroup() |>
  transmute(season, week, game_id, game_date, team = posteam, id = receiver_player_id, comp = z(complete_pass), epa = epa_adj, success = z(success),
            cox = ifelse(!is.na(cp), comp - cp, NA), yacoe = ifelse(comp == 1 & !is.na(yards_after_catch) & !is.na(xyac_mean_yardage), yards_after_catch - xyac_mean_yardage, NA),
            adot = air_yards, full = season >= 2009)
cat(sprintf("RB carries %d (%d player-seasons); WR/TE targets 2009-15 %d, completions 2006-15 %d\n",
            nrow(RU), n_distinct(paste(RU$season, RU$id)), sum(TG$full), sum(TG$comp == 1)))

# teammate-relative: the player's opportunities minus the mean of the team's other players' (same unit, season)
rel <- function(d, v) d |> group_by(season, team) |> mutate(.s = sum(.data[[v]], na.rm = TRUE), .n = sum(!is.na(.data[[v]]))) |>
  group_by(season, team, id) |> mutate(.ps = sum(.data[[v]], na.rm = TRUE), .pn = sum(!is.na(.data[[v]]))) |> ungroup() |>
  mutate(!!paste0(v, "_rel") := ifelse(.n - .pn > 0 & !is.na(.data[[v]]), .data[[v]] - (.s - .ps) / (.n - .pn), NA)) |> select(-starts_with("."))
RU <- RU |> rel("epa") |> rel("success")
TGf <- TG |> filter(full) |> rel("epa") |> rel("success")

# --- 1. split-half reliability ---------------------------------------------------------------------------------
half_r <- function(d, v, minh) { x <- d |> filter(!is.na(.data[[v]])) |> mutate(h = week %% 2) |> group_by(season, id, h) |> summarise(m = mean(.data[[v]]), n = n(), .groups = "drop") |>
  pivot_wider(names_from = h, values_from = c(m, n)) |> filter(n_0 >= minh, n_1 >= minh)
  r <- cor(x$m_0, x$m_1); nb <- mean(c(x$n_0, x$n_1)); tibble(stat = v, players = nrow(x), n_half = round(nb), r_split = r, K = nb * (1 - r) / r) }
REL <- bind_rows(
  map_dfr(c("epa", "success", "expl", "stuff", "epa_rel", "success_rel"), \(v) half_r(RU, v, 40) |> mutate(group = "RB carries")),
  map_dfr(c("epa", "success", "cox", "adot", "epa_rel", "success_rel"), \(v) half_r(TGf, v, 25) |> mutate(group = "WR/TE targets 2009-15")),
  half_r(TG |> filter(comp == 1), "yacoe", 15) |> mutate(group = "WR/TE catches 2006-15"))
cli::cli_h1("1. Split-half reliability (odd vs even weeks)")
print(REL |> select(group, stat, players, n_half, r_split, K) |> mutate(across(c(r_split, K), \(x) round(x, 3))), n = Inf, width = 200)

# --- 2. year to year: stayers vs movers ------------------------------------------------------------------------
ps <- function(d, v, min_n) d |> filter(!is.na(.data[[v]])) |> group_by(season, id) |> summarise(team = names(which.max(table(team))), m = mean(.data[[v]]), n = n(), .groups = "drop") |> filter(n >= min_n)
yoy <- function(d, v, min_n, group) { x <- ps(d, v, min_n); y <- x |> inner_join(x |> mutate(season = season - 1), by = c("season", "id"), suffix = c("", "_nx"))
  bind_rows(tibble(who = "all", r = cor(y$m, y$m_nx), pairs = nrow(y)),
            tibble(who = "stayed", r = cor(y$m[y$team == y$team_nx], y$m_nx[y$team == y$team_nx]), pairs = sum(y$team == y$team_nx)),
            tibble(who = "moved", r = cor(y$m[y$team != y$team_nx], y$m_nx[y$team != y$team_nx]), pairs = sum(y$team != y$team_nx))) |> mutate(stat = v, group = group) }
YOY <- bind_rows(map_dfr(c("epa", "success", "expl", "stuff", "epa_rel"), \(v) yoy(RU, v, 80, "RB (80+ carries)")),
                 map_dfr(c("epa", "success", "cox", "adot", "epa_rel"), \(v) yoy(TGf, v, 40, "WR/TE (40+ targets, 2009-15)")),
                 yoy(TG |> filter(comp == 1), "yacoe", 25, "WR/TE (25+ catches, 2006-15)"))
cli::cli_h1("2. Year to year (same player, consecutive seasons)")
print(YOY |> mutate(r = round(r, 3)) |> pivot_wider(names_from = who, values_from = c(r, pairs)), n = Inf, width = 200)

# --- 3. team level: change in skill-player quality vs next season's offense -------------------------------------
Kof <- \(g, v) REL$K[REL$group == g & REL$stat == v]
val_tab <- function(d, v, K, s) d |> filter(season %in% (s - 2):(s - 1), !is.na(.data[[v]])) |> group_by(id) |>
  summarise(v = sum(.data[[v]]) / (n() + K), o_prev = sum(season == s - 1), .groups = "drop")      # shrunk to league average (0)
first_game <- P |> filter(!is.na(posteam)) |> group_by(season, posteam) |> summarise(g1 = game_id[which.min(week)], .groups = "drop")
team_off <- P |> filter(play_type %in% c("pass", "run"), !is.na(epa)) |> group_by(season, defteam) |> mutate(e = epa - mean(epa)) |> ungroup() |>
  group_by(season, team = posteam) |> summarise(off = mean(e), .groups = "drop")
skill_delta <- function(d, v, K, seasons, label) map_dfr(seasons, function(s) {
  vt <- val_tab(d, v, K, s)
  old <- d |> filter(season == s - 1) |> count(team, id, name = "o") |> left_join(vt, by = "id") |> group_by(team) |> summarise(old = sum(o * coalesce(v, 0)) / sum(o))
  g1 <- first_game |> filter(season == s)
  new <- d |> filter(season == s, game_id %in% g1$g1) |> distinct(team, id) |> left_join(vt, by = "id") |>
    mutate(w = pmax(coalesce(o_prev, 0), 10)) |> group_by(team) |> summarise(new = sum(w * coalesce(v, 0)) / sum(w), returning = mean(!is.na(v)))
  old |> inner_join(new, by = "team") |> mutate(season = s, delta = new - old, unit = label)
})
TD <- bind_rows(skill_delta(RU, "epa", Kof("RB carries", "epa"), 2003:2015, "RB"),
                skill_delta(TGf, "epa", Kof("WR/TE targets 2009-15", "epa"), 2010:2015, "WR"))
TT <- team_off |> mutate(season = season + 1) |> rename(off_prev = off) |> inner_join(team_off, by = c("season", "team")) |>
  left_join(TD |> filter(unit == "RB") |> select(season, team, d_rb = delta), by = c("season", "team")) |>
  left_join(TD |> filter(unit == "WR") |> select(season, team, d_wr = delta), by = c("season", "team"))
cli::cli_h1("3. Team offense (opp-adjusted EPA/play) ~ last season + change in skill-player quality")
fit_one <- function(d, terms, label) { m <- lm(reformulate(c("off_prev", terms), "off"), d); s <- summary(m)$coefficients
  loso <- map_dbl(unique(d$season), \(yr) { tr <- d$season != yr; a <- lm(off ~ off_prev, d[tr, ]); b <- lm(reformulate(c("off_prev", terms), "off"), d[tr, ])
    c(cor(predict(b, d[!tr, ]), d$off[!tr]) - cor(predict(a, d[!tr, ]), d$off[!tr])) })
  tibble(model = label, n = nrow(d), term = terms, coef_per_sd = s[terms, 1] * map_dbl(terms, \(t) sd(d[[t]])), t = s[terms, 3], loso_dr = mean(loso)) }
print(bind_rows(fit_one(TT |> filter(!is.na(d_rb)), "d_rb", "RB 2003-15"), fit_one(TT |> filter(!is.na(d_wr)), "d_wr", "WR/TE 2010-15"),
                fit_one(TT |> filter(!is.na(d_wr), !is.na(d_rb)), c("d_rb", "d_wr"), "both 2010-15")) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
cat(sprintf("sd of offense EPA/play %.3f; sd Δ RB %.4f, Δ WR %.4f (EPA per opportunity)\n", sd(TT$off), sd(TT$d_rb, na.rm = TRUE), sd(TT$d_wr, na.rm = TRUE)))
write_parquet(bind_rows(ps(RU, "epa", 1) |> mutate(group = "RB"), ps(TGf, "epa", 1) |> mutate(group = "WR/TE")),
              file.path(PROJ_ROOT, "data", "processed", "skill_players_dev.parquet"))
cli::cli_alert_success("Wrote skill_players_dev.parquet")
