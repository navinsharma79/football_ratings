# =============================================================================
# ext_dvoa_wk13.R
# Point-in-time DVOA after week 13, from archived in-season pages.
#
# Sources (data/external/dvoa/raw_wk13/, candidate lists in data/external/dvoa/
# wk13_*.txt, cdx_wk13_cands_raw.txt):
#   - footballoutsiders.com/stats/teameff(.php) captured between week 13's last
#     game and week 14's last game (the page always showed the latest DVOA)
#   - FO "Week 13 DVOA Ratings" articles (content fixed at publication)
#   - FTN "Week 13 DVOA" articles (2023+)
# Paywalled captures (FO 2020-2022) and partial tables (FO 2020 article shows
# only 16 teams) are excluded.
#
# Validation: the season and the week a table is "through" are NOT taken from
# file names or capture dates. Each table's W-L column must match every team's
# nflverse record through exactly one (season, week); otherwise it is dropped.
# Within a season the earliest valid page through week 13 is kept; if none
# exists, the latest earlier week (no holdout games either way).
#
# Output: data/external/dvoa/dvoa_wk13.csv
#   season, through_week, team, total_dvoa, off_dvoa, def_dvoa, st_dvoa,
#   wei_dvoa, games, source_file
# =============================================================================

library(tidyverse)
library(rvest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
DVOA_DIR  <- file.path(PROJ_ROOT, "data", "external", "dvoa")
TARGET_WEEK <- 13L

source(file.path(PROJ_ROOT, "R", "_dvoa_parse.R"))

files  <- list.files(file.path(DVOA_DIR, "raw_wk13"), pattern = "\\.html$", full.names = TRUE)
parsed <- map(files, parse_file) |> compact()
cli::cli_alert_info("{length(files)} files, {length(parsed)} with a ratings table")

identified <- map(parsed, identify)
status <- tibble(file = map_chr(parsed, \(d) d$source_file[1]),
                 season = map_int(identified, \(d) if (is.null(d)) NA_integer_ else d$season[1]),
                 through_week = map_int(identified, \(d) if (is.null(d)) NA_integer_ else d$through_week[1]))
print(status, n = Inf)

wk13 <- identified |> compact() |> bind_rows() |>
  filter(through_week <= TARGET_WEEK) |>
  group_by(season) |>
  filter(through_week == max(through_week)) |>   # week 13 if available, else latest earlier week
  filter(source_file == min(source_file)) |>
  ungroup() |>
  mutate(games = wins + losses + ties) |>
  select(season, through_week, team, total_dvoa, off_dvoa, def_dvoa, st_dvoa, wei_dvoa, games, source_file) |>
  arrange(season, team)

bad <- wk13 |> filter(if_any(c(total_dvoa, off_dvoa, def_dvoa, st_dvoa), is.na))
if (nrow(bad)) { print(bad); cli::cli_abort("Missing DVOA values") }
resid <- with(wk13, total_dvoa - (off_dvoa - def_dvoa + st_dvoa))
cli::cli_alert_info("max |total − (off − def + st)| = {round(max(abs(resid)), 4)}")
cli::cli_alert_info("Week-13 seasons: {paste(sort(unique(wk13$season)), collapse = ' ')}")

write_csv(wk13 |> mutate(across(ends_with("dvoa"), \(x) round(x, 4))),
          file.path(DVOA_DIR, "dvoa_wk13.csv"))
cli::cli_alert_success("Wrote dvoa_wk13.csv ({nrow(wk13)} team-seasons)")
