# =============================================================================
# 98_rain.R
# Does rain hurt the passing game (and help pass defense)? (user, 2026-12-15)
# Weather text from the raw play-by-play, DEV 2001-15. An outdoor game is
#   rain / snow   the text says it is falling (rain, showers, drizzle, mist / snow, flurries)
#   maybe         only a forecast (chance, possible, likely, expected, after/before): left out
#   dry           anything else with a description
# Plays: fixed effects for each team-season's offense and defense, plus home,
# wind and cold, so wet games are compared with the same teams in dry ones.
# The effect on an offense and on the defense facing it is the same number with
# opposite sign. Games: points, home margin vs the blend, favorites.
# EPA is net of the average roof effect but not of rain, so it can be used here.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_split.R"))
suppressMessages({library(arrow); library(tidyverse)})
ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
W <- map_dfr(DEV_SEASONS, \(s) read_parquet(file.path(ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)), col_select = c("game_id", "weather")) |> as_tibble() |> distinct(game_id, .keep_all = TRUE)) |>
  mutate(sky = tolower(trimws(sub("(?i)\\s*temp:.*$", "", coalesce(weather, ""), perl = TRUE))))
fc <- "chance|possib|poossib|likely|expected|advisory|after .*(rain|shower|snow)|no rain|percent|[0-9]%|in the area|rain in area"
W <- W |> mutate(wet = case_when(sky == "" ~ NA_character_, grepl("(throughout game|rain expected during game)", sky) ~ ifelse(grepl("snow", sky), "snow", "rain"),
  grepl(fc, sky) & grepl("rain|shower|drizzl|snow|flurr|sleet|storm", sky) ~ ifelse(grepl("^(no|0%|zero|sunny, (breezy|warm)).*(rain)", sky), "dry", "maybe"),
  grepl("snow|flurr|sleet", sky) ~ "snow", grepl("rain|shower|drizzl|mist|storm|wet", sky) ~ "rain", TRUE ~ "dry"))
w <- open_dataset(file.path(ROOT, "data", "processed", "dev_plays.parquet")) |> select(game_id, season, week, posteam, defteam, home_team, epa, play_type, sack, complete_pass, interception, yards_gained, air_yards, fumble, roof, temp, wind, field_goal_result, kick_distance) |> collect() |>
  inner_join(W |> select(game_id, wet), by = "game_id") |> filter(roof %in% c("outdoors", "open"), wet %in% c("dry", "rain", "snow"), !is.na(wind), !is.na(temp)) |>
  mutate(wet = factor(wet, c("dry", "rain", "snow")), h = posteam == home_team, w10 = pmax(wind - 10, 0) / 10, c40 = pmax(40 - temp, 0) / 10, sk = coalesce(sack, 0))
cat("games:", paste(names(table(W$wet)), table(W$wet), collapse = ", "), "| used:"); print(w |> distinct(game_id, wet) |> count(wet))
w$pass <- w$play_type == "pass"; pr <- w |> filter(play_type %in% c("pass", "run"))
f <- function(y, d, lab) { m <- fixest::feols(as.formula(paste(y, "~ wet + h + w10 + c40 | posteam^season + defteam^season")), d, cluster = ~game_id, notes = FALSE)$coeftable
  tibble(what = lab, dry = mean(d[[y]][d$wet == "dry"], na.rm = TRUE), rain = m["wetrain", 1], rain_se = m["wetrain", 2], rain_t = m["wetrain", 3], snow = m["wetsnow", 1], snow_t = m["wetsnow", 3], wind15_vs_5 = m["w10", 1] * .5) }
p <- pr |> filter(pass); a <- p |> filter(sk == 0)
TAB <- bind_rows(f("epa", p, "pass EPA"), f("complete_pass", a, "completion"), f("yards_gained", p, "net yards per pass play"), f("interception", a, "interception"), f("sk", p, "sack"),
  f("fumble", p, "fumble, pass plays"), f("air_yards", a |> filter(season >= 2006), "air yards (2006+)"), f("epa", pr |> filter(!pass), "run EPA"), f("yards_gained", pr |> filter(!pass), "yards per run"),
  f("fumble", pr |> filter(!pass), "fumble, runs"), f("pass", pr |> mutate(pass = as.numeric(pass)), "pass share"))
cat("\nrain / snow vs dry outdoors, same teams; home, wind and cold held fixed\n"); print(TAB |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 160)
fg <- w |> filter(!is.na(field_goal_result), !is.na(kick_distance)) |> mutate(made = field_goal_result == "made")
cat("\nfield goals (logit, distance, wind, cold)\n"); print(round(summary(glm(made ~ splines::ns(kick_distance, 3) + w10 + c40 + wet, binomial, fg))$coefficients[c("wetrain", "wetsnow"), ], 3))
# game level
S <- as_tibble(as.data.frame(unclass(read_parquet(file.path(ROOT, "data", "external", "nflverse", "schedules", "games_all.parquet"))))) |> filter(season %in% DEV_SEASONS) |> inner_join(W |> select(game_id, wet), by = "game_id") |>
  filter(roof %in% c("outdoors", "open"), wet %in% c("dry", "rain", "snow"), !is.na(wind), !is.na(temp)) |> mutate(wet = factor(wet, c("dry", "rain", "snow")), w10 = pmax(wind - 10, 0) / 10, c40 = pmax(40 - temp, 0) / 10)
cat("\ntotal points\n"); print(round(summary(lm(total ~ wet + w10 + c40 + factor(season), S))$coefficients[2:5, ], 2)); cat("total vs closing total line\n"); print(round(summary(lm(I(total - total_line) ~ wet, S))$coefficients, 2))
# does rain change who wins? season scoring strength by type: pass-heavy quality vs the prediction
tm <- pr |> filter(!is.na(epa)) |> group_by(season, posteam, pass) |> summarise(e = mean(epa), .groups = "drop"); 
G <- read_parquet(file.path(ROOT, "data", "processed", "preseason_last_dev.parquet")) |> as.data.frame() |> as_tibble() |> select(game_id, margin, spread_line) |> inner_join(S |> select(game_id, wet, season, home_team, away_team), by = "game_id") |> mutate(rs = margin - spread_line, rain = wet != "dry")
cat("\nhome margin vs closing spread, dry / wet:", with(G, sprintf("%.2f (se %.2f) / %.2f (se %.2f)", mean(rs[!rain]), sd(rs[!rain]) / sqrt(sum(!rain)), mean(rs[rain]), sd(rs[rain]) / sqrt(sum(rain)))), "\n")
cat("slope of margin on spread, dry and the change when wet:\n"); print(round(summary(lm(margin ~ spread_line * rain, G))$coefficients, 3))
# what correcting play values for rain would do to a season rating
wg <- pr |> distinct(game_id, season, posteam, wet) |> count(season, posteam, wet) |> group_by(season, posteam) |> summarise(wet = sum(n[wet != "dry"]), .groups = "drop")
cat("\nwet outdoor games per team-season: mean", round(mean(wg$wet), 2), "max", max(wg$wet), "\n")
# size in a season rating, points per game: rain effect x pass plays in rain, offense, defense and net
ep <- -TAB$rain[TAB$what == "pass EPA"]
gm <- w |> filter(play_type == "pass") |> count(season, game_id, wet, posteam, defteam)
ng <- open_dataset(file.path(ROOT, "data", "processed", "dev_plays.parquet")) |> distinct(season, game_id, posteam) |> collect() |> filter(!is.na(posteam), posteam != "") |> count(season, team = posteam, name = "g")
sz <- ng |> left_join(gm |> filter(wet == "rain") |> group_by(season, team = posteam) |> summarise(off = sum(n), rg = n(), .groups = "drop"), by = c("season", "team")) |>
  left_join(gm |> filter(wet == "rain") |> group_by(season, team = defteam) |> summarise(def = sum(n), .groups = "drop"), by = c("season", "team")) |>
  mutate(across(c(off, def, rg), \(x) coalesce(x, 0)), o = -ep * off / g, d = ep * def / g, net = o + d)
cat("\nseason-rating effect of rain, points per game: all team-seasons", nrow(sz), "rain games each", round(mean(sz$rg), 2), "max", max(sz$rg), "\n")
print(sz |> summarise(across(c(o, d, net), list(mean = mean, sd = sd, maxabs = \(x) max(abs(x))))) |> mutate(across(everything(), \(x) round(x, 3))), width = 150)
cat("one rain game: offense", round(-ep * mean(gm$n[gm$wet == "rain"]), 2), "points in that game\n"); print(sz |> filter(rg == 1) |> summarise(o = mean(o), d = mean(d), sd_net = sd(net)))
