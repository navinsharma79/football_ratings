# =============================================================================
# ext_dvoa_weekly.R
# Weekly point-in-time DVOA, DEV seasons (user, 2026-12-12: a weekly record of
# DVOA to compare xEPA with). Raw pages from R/ext_dvoa_weekly_fetch.py
# (data/external/dvoa/raw_weekly/): FO weekly DVOA articles and archived
# captures of FO's stats page, plus the week-13 pages in raw_wk13/.
#
# Validation (as ext_dvoa_wk13.R): season and week are NOT taken from file names
# or capture dates. Each table's W-L column must match every team's nflverse
# record through exactly one (season, week). Pages that fail, and seasons
# outside DEV (2001–2015), are dropped. Per (season, week) the earliest capture
# is kept (articles are fixed at publication; the stats page always showed the
# latest DVOA).
# Caveat: in early weeks FO's tables may blend in the preseason projection
# (DAVE); the TOTALDVOA column is taken as printed.
#
# Output: data/external/dvoa/dvoa_weekly.csv
#   season, through_week, team, total_dvoa, off_dvoa, def_dvoa, st_dvoa,
#   wei_dvoa, dave, games, source_file
# dave: FO's DAVE (preseason projection + DVOA), printed in early weeks before
# weighted DVOA takes its place (about week 8)
# =============================================================================

library(tidyverse)
library(rvest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
DVOA_DIR  <- file.path(PROJ_ROOT, "data", "external", "dvoa")
DEV <- 2001:2015
source(file.path(PROJ_ROOT, "R", "_dvoa_parse.R"))

files <- c(list.files(file.path(DVOA_DIR, "raw_weekly"), pattern = "\\.html$", full.names = TRUE),
           list.files(file.path(DVOA_DIR, "raw_wk13"), pattern = "\\.html$", full.names = TRUE))
parsed <- map(files, \(f) tryCatch(parse_file(f), error = \(e) NULL)) |> compact()
cli::cli_alert_info("{length(files)} files, {length(parsed)} with a ratings table")
identified <- map(parsed, \(d) identify(d, weeks = 1:17)) |> compact()
cli::cli_alert_info("{length(identified)} matched one (season, week) by W-L")

cap_ts <- function(f) str_match(f, "_(\\d{14})_")[, 2]
wk <- identified |> bind_rows() |>
  filter(season %in% DEV) |>
  mutate(ts = cap_ts(source_file)) |>
  group_by(season, through_week) |>
  filter(ts == min(ts)) |> filter(source_file == min(source_file)) |>
  ungroup() |>
  mutate(games = wins + losses + ties) |>
  select(season, through_week, team, total_dvoa, off_dvoa, def_dvoa, st_dvoa, wei_dvoa, dave, games, source_file) |>
  arrange(season, through_week, team)

bad <- wk |> filter(if_any(c(total_dvoa, off_dvoa, def_dvoa), is.na))
if (nrow(bad)) { cli::cli_alert_warning("{n_distinct(bad$source_file)} tables with missing values dropped"); wk <- wk |> anti_join(bad |> distinct(source_file), by = "source_file") }
resid <- with(wk |> filter(!is.na(st_dvoa)), total_dvoa - (off_dvoa - def_dvoa + st_dvoa))
cli::cli_alert_info("max |total − (off − def + st)| = {round(max(abs(resid)), 4)}")
cov <- wk |> distinct(season, through_week) |> group_by(season) |> summarise(weeks = paste(sort(through_week), collapse = " "), n = n())
print(cov, n = Inf, width = 200)
write_csv(wk |> mutate(across(c(ends_with("dvoa"), dave), \(x) round(x, 4))), file.path(DVOA_DIR, "dvoa_weekly.csv"))
cli::cli_alert_success("Wrote dvoa_weekly.csv ({nrow(wk)} team-weeks, {nrow(cov)} seasons)")
