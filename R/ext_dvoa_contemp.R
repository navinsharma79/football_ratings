# =============================================================================
# ext_dvoa_contemp.R
# 1. Parse FO "Final <year> DVOA Ratings" articles as published at the time
#    (same formula vintage as that season's in-season snapshots).
# 2. Infer each team's DVOA over its last 4 games from the week-13 snapshot and
#    the contemporaneous final, by play-weighting (DVOA is a per-play average):
#
#      final · n_all = wk13 · n_first + L4 · n_last   →   L4 = (final·n_all − wk13·n_first) / n_last
#
#    done separately for offense (offensive plays), defense (plays faced) and
#    special teams (ST plays), with play counts from our play-by-play over the
#    same games (through the snapshot's week vs. after it). Total L4 = off − def + st.
#
#    Approximation: final DVOA re-does opponent adjustments with full-season
#    information, which also shifts the first games' contribution; that error
#    lands in the inferred L4 value.
#
# Inputs:  data/external/dvoa/raw_final_contemp/*.html, data/external/dvoa/dvoa_wk13.csv,
#          data/processed/pbp_clean.parquet
# Outputs: data/external/dvoa/dvoa_final_contemp.csv
#          data/external/dvoa/dvoa_l4_inferred.csv
# =============================================================================

library(tidyverse)
library(rvest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
DVOA_DIR  <- file.path(PROJ_ROOT, "data", "external", "dvoa")
source(file.path(PROJ_ROOT, "R", "_dvoa_parse.R"))

# --- 1. Contemporaneous finals ----------------------------------------------
files  <- list.files(file.path(DVOA_DIR, "raw_final_contemp"), pattern = "\\.html$", full.names = TRUE)
parsed <- map(files, parse_file) |> compact()
ident  <- map(parsed, \(d) identify(d, weeks = 17:18))
status <- tibble(file = map_chr(parsed, \(d) d$source_file[1]),
                 season = map_int(ident, \(d) if (is.null(d)) NA_integer_ else d$season[1]),
                 through_week = map_int(ident, \(d) if (is.null(d)) NA_integer_ else d$through_week[1]))
print(status, n = Inf)

finals <- ident |> compact() |> bind_rows() |>
  group_by(season) |> filter(source_file == min(source_file)) |> ungroup() |>
  select(season, team, total_dvoa, off_dvoa, def_dvoa, st_dvoa, wei_dvoa, source_file)

bad <- finals |> filter(if_any(c(total_dvoa, off_dvoa, def_dvoa, st_dvoa), is.na))
if (nrow(bad)) { print(bad); cli::cli_abort("Missing DVOA values in finals") }
cli::cli_alert_info("Contemporaneous finals: {paste(sort(unique(finals$season)), collapse = ' ')}")
write_csv(finals |> mutate(across(ends_with("dvoa"), \(x) round(x, 4))),
          file.path(DVOA_DIR, "dvoa_final_contemp.csv"))

# Vintage drift: contemporaneous final vs FO's late-2020 re-run
rerun <- read_csv(file.path(DVOA_DIR, "dvoa_final.csv"), show_col_types = FALSE) |> filter(source == "fo")
drift <- finals |> inner_join(rerun, by = c("season", "team"), suffix = c("_c", "_r")) |>
  group_by(season) |>
  summarise(r_total = cor(total_dvoa_c, total_dvoa_r), mad_total = mean(abs(total_dvoa_c - total_dvoa_r)),
            .groups = "drop")
cli::cli_h2("Formula vintage drift: contemporaneous final vs late-2020 re-run")
print(drift |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)

# --- 2. Infer last-4 DVOA -----------------------------------------------------
wk13 <- read_csv(file.path(DVOA_DIR, "dvoa_wk13.csv"), show_col_types = FALSE)
pair_seasons <- intersect(wk13$season, finals$season)

plays <- arrow::open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% pair_seasons) |>
  select(season, week, posteam, defteam, phase, play_type) |>
  collect() |>
  filter(!is.na(posteam), play_type %in% c("pass", "run", "punt", "kickoff", "field_goal", "extra_point")) |>
  left_join(wk13 |> distinct(season, through_week), by = "season") |>
  mutate(part = if_else(week <= through_week, "first", "last"))

counts <- bind_rows(
  plays |> filter(phase %in% c("pass", "rush")) |> count(season, team = posteam, part, name = "n") |> mutate(unit = "off"),
  plays |> filter(phase %in% c("pass", "rush")) |> count(season, team = defteam, part, name = "n") |> mutate(unit = "def"),
  plays |> filter(phase == "special_teams") |>
    pivot_longer(c(posteam, defteam), values_to = "team") |>    # ST plays involve both units
    count(season, team, part, name = "n") |> mutate(unit = "st")
) |>
  pivot_wider(names_from = part, values_from = n, values_fill = 0)

long <- function(d, tag) d |>
  select(season, team, off = off_dvoa, def = def_dvoa, st = st_dvoa) |>
  pivot_longer(c(off, def, st), names_to = "unit", values_to = tag)

l4 <- long(wk13, "wk13") |>
  inner_join(long(finals, "final"), by = c("season", "team", "unit")) |>
  inner_join(counts, by = c("season", "team", "unit")) |>
  mutate(l4 = (final * (first + last) - wk13 * first) / last) |>
  select(season, team, unit, wk13, final, l4, n_first = first, n_last = last) |>
  pivot_wider(names_from = unit, values_from = c(wk13, final, l4, n_first, n_last)) |>
  mutate(wk13_total = wk13_off - wk13_def + wk13_st,
         final_total = final_off - final_def + final_st,
         l4_total = l4_off - l4_def + l4_st)

cli::cli_alert_info("Inferred last-4 DVOA: {nrow(l4)} team-seasons, seasons {paste(sort(unique(l4$season)), collapse = ' ')}")
cli::cli_alert_info("Median plays: off first {median(l4$n_first_off)}, last {median(l4$n_last_off)}")
write_csv(l4 |> mutate(across(where(is.double), \(x) round(x, 4))),
          file.path(DVOA_DIR, "dvoa_l4_inferred.csv"))
cli::cli_alert_success("Wrote dvoa_final_contemp.csv and dvoa_l4_inferred.csv")
