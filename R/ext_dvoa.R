# =============================================================================
# ext_dvoa.R
# Parse final regular-season DVOA tables from archived pages.
#
# Sources (raw pages in data/external/dvoa/raw/, capture lists in
# data/external/dvoa/cdx_*.txt):
#   2001-2019  Football Outsiders stats page
#              web.archive.org captures of footballoutsiders.com/stats/nfl/
#              team-efficiency/<year>, latest capture after the season ended and
#              before FO's paywall (~2020-11-20; later captures show locked cells)
#              → raw/fo_<season>_final_<timestamp>.html
#   2023-2025  FTN "Final <year> DVOA Ratings" articles
#              web.archive.org captures of ftnfantasy.com/nfl/final-<year>-dvoa-ratings
#              (ftnfantasy.com refuses scripted requests directly)
#              → raw/ftn_final_<season>_<timestamp>.html
#   Missing:   2020 (no pre-paywall capture; FO's final-2020 article is a
#              candidate), 2021-2022 (all captures paywalled)
#
# Caveats:
#   - FO 2001-2019 numbers are as of late 2020. FO re-ran historical DVOA after
#     formula changes, so older seasons may differ from what was published.
#   - Final DVOA includes each team's last 4 games, i.e. our holdout. Usable for
#     year-over-year tests, NOT for the within-season train → last-4 test.
#   - 2023-2025 are TEST seasons: stored, not evaluated until project end.
#
# Output: data/external/dvoa/dvoa_final.csv
#   season, source, team (nflverse code), total_dvoa, off_dvoa, def_dvoa,
#   st_dvoa, wei_dvoa (FO weighted DVOA: recency-weighted), wins, losses,
#   ties, capture
#   DVOA values are fractions (0.386 = 38.6%). Defense: negative = good (FO).
# =============================================================================

library(tidyverse)
library(rvest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
DVOA_DIR  <- file.path(PROJ_ROOT, "data", "external", "dvoa")

# FO / FTN → nflverse team codes
TEAM_MAP <- c(OAK = "LV", SD = "LAC", STL = "LA", LAR = "LA", LARM = "LA",
              LACH = "LAC", JAC = "JAX", LVR = "LV",
              # three-letter codes on 2003-era pages
              KAN = "KC", TAM = "TB", NWE = "NE", SFO = "SF", GNB = "GB", NOR = "NO",
              SDG = "LAC", WSH = "WAS", ARZ = "ARI", HST = "HOU", BLT = "BAL", CLV = "CLE")

pct <- function(x) as.numeric(sub("%", "", trimws(x))) / 100

#' Find the ratings table (has TEAM and TOTAL DVOA columns) and normalize headers.
ratings_table <- function(doc) {
  tabs <- html_table(html_elements(doc, "table"))
  tabs <- map(tabs, function(t) {
    # some pages put the header in the first row
    if (all(grepl("^X\\d+$", names(t)))) {
      names(t) <- as.character(unlist(t[1, ]))
      t <- t[-1, ]
    }
    names(t) <- toupper(gsub("\\s+", "", names(t)))
    if ("TEAM" %in% names(t)) t <- t[t$TEAM != "TEAM", ]   # repeated header rows (FTN)
    t
  })
  full <- keep(tabs, \(t) nrow(t) >= 31 && "TEAM" %in% names(t))
  main <- keep(full, \(t) all(c("TOTALDVOA", "W-L") %in% names(t)) &&
                         any(c("OFFENSEDVOA", "OFF.DVOA") %in% names(t)))
  if (length(main) != 1) cli::cli_abort("Expected one ratings table, found {length(main)}")
  t <- main[[1]]
  # weighted DVOA: in the main table (FTN) or the extended table (FO)
  if (!"WEI.DVOA" %in% names(t)) {
    ext <- keep(full, \(x) "WEI.DVOA" %in% names(x))
    if (length(ext) >= 1) {
      t <- t |> left_join(ext[[1]] |> select(TEAM, WEI.DVOA), by = "TEAM")
    }
  }
  t
}

col_of <- function(t, candidates) {
  hit <- intersect(candidates, names(t))
  if (length(hit) == 0) cli::cli_abort("None of {candidates} in table")
  t[[hit[1]]]
}

parse_page <- function(path) {
  m <- str_match(basename(path), "^(fo|ftn)_(?:(\\d{4})_final|final_(\\d{4}))_(\\d{14})\\.html$")
  t <- ratings_table(read_html(path))
  wl <- str_match(t[["W-L"]], "^(\\d+)-(\\d+)(?:-(\\d+))?$")
  tibble(
    season     = as.integer(coalesce(m[2 + 1], m[3 + 1])),
    source     = m[2],
    fo_team    = t[["TEAM"]],
    team       = coalesce(TEAM_MAP[t[["TEAM"]]], t[["TEAM"]]),
    total_dvoa = pct(t[["TOTALDVOA"]]),
    off_dvoa   = pct(col_of(t, c("OFFENSEDVOA", "OFF.DVOA"))),
    def_dvoa   = pct(col_of(t, c("DEFENSEDVOA", "DEF.DVOA"))),
    st_dvoa    = pct(col_of(t, c("S.T.DVOA"))),
    wei_dvoa   = if ("WEI.DVOA" %in% names(t)) pct(t[["WEI.DVOA"]]) else NA_real_,
    wins       = as.integer(wl[, 2]),
    losses     = as.integer(wl[, 3]),
    ties       = coalesce(as.integer(wl[, 4]), 0L),
    capture    = m[5]
  )
}

files <- list.files(file.path(DVOA_DIR, "raw"), pattern = "\\.html$", full.names = TRUE)
dvoa  <- map_dfr(files, parse_page) |> arrange(season, team)

# --- Validation against nflverse schedules ----------------------------------
sched <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% unique(dvoa$season), !is.na(result))
records <- bind_rows(
  sched |> transmute(season, team = home_team, r =  result),
  sched |> transmute(season, team = away_team, r = -result)
) |>
  group_by(season, team) |>
  summarise(w = sum(r > 0), l = sum(r < 0), t = sum(r == 0), .groups = "drop")

chk      <- dvoa |> full_join(records, by = c("season", "team"))
bad_team <- chk |> filter(is.na(total_dvoa) | is.na(w))
bad_wl   <- chk |> filter(!is.na(w), !is.na(wins), (wins != w | losses != l | ties != t))
bad_na   <- dvoa |> filter(if_any(c(total_dvoa, off_dvoa, def_dvoa, st_dvoa, wei_dvoa), is.na))

cli::cli_alert_info("{nrow(dvoa)} team-seasons; seasons: {paste(sort(unique(dvoa$season)), collapse = ' ')}")
if (nrow(bad_team)) { print(bad_team); cli::cli_abort("Team codes don't match schedules") }
if (nrow(bad_wl))   { print(bad_wl);   cli::cli_abort("W-L doesn't match schedules") }
if (nrow(bad_na))   { print(bad_na);   cli::cli_abort("Missing DVOA values") }

resid <- with(dvoa, total_dvoa - (off_dvoa - def_dvoa + st_dvoa))
cli::cli_alert_info("max |total − (off − def + st)| = {round(max(abs(resid)), 4)}")

write_csv(
  dvoa |> select(-fo_team) |>
    mutate(across(c(total_dvoa, off_dvoa, def_dvoa, st_dvoa, wei_dvoa), \(x) round(x, 4))),
  file.path(DVOA_DIR, "dvoa_final.csv")
)
cli::cli_alert_success("All teams and W-L records match schedules. Wrote dvoa_final.csv")
