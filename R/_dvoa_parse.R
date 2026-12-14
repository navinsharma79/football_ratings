# =============================================================================
# _dvoa_parse.R
# Shared parsing for archived DVOA pages (FO stats pages, FO and FTN articles).
# Sourced by ext_dvoa_wk13.R and ext_dvoa_contemp.R. Requires tidyverse, rvest,
# and PROJ_ROOT to be set.
#
# identify(d, weeks): the season and the week a table is "through" are taken
# from its W-L column: every team's record must match nflverse through exactly
# one (season, week) among the candidates; otherwise NULL.
# =============================================================================

TEAM_MAP <- c(OAK = "LV", SD = "LAC", STL = "LA", LAR = "LA", LARM = "LA",
              LACH = "LAC", JAC = "JAX", LVR = "LV",
              # three-letter codes on 2003-era pages
              KAN = "KC", TAM = "TB", NWE = "NE", SFO = "SF", GNB = "GB", NOR = "NO",
              SDG = "LAC", WSH = "WAS", ARZ = "ARI", HST = "HOU", BLT = "BAL", CLV = "CLE")
pct <- function(x) as.numeric(sub("%", "", trimws(x))) / 100

norm_tables <- function(doc) {
  map(html_table(html_elements(doc, "table"), fill = TRUE), function(t) {
    if (all(grepl("^X\\d+$", names(t)))) { names(t) <- as.character(unlist(t[1, ])); t <- t[-1, ] }
    names(t) <- toupper(gsub("\\s+", "", names(t)))
    names(t)[is.na(names(t)) | names(t) == ""] <- paste0("V", which(is.na(names(t)) | names(t) == ""))
    t <- t[, !duplicated(names(t))]
    if ("TEAM" %in% names(t)) t <- t[!is.na(t$TEAM) & grepl("^[A-Z]{2,4}$", t$TEAM) & t$TEAM != "TEAM", ]
    t
  })
}

first_col <- function(t, cands) { h <- intersect(cands, names(t)); if (length(h)) t[[h[1]]] else rep(NA, nrow(t)) }

parse_file <- function(path) {
  tabs <- norm_tables(read_html(path))
  main <- keep(tabs, \(t) nrow(t) >= 31 && all(c("TEAM", "TOTALDVOA", "W-L") %in% names(t)) &&
                         any(c("OFFENSEDVOA", "OFF.DVOA") %in% names(t)))
  if (length(main) == 0) return(NULL)
  t <- main[[1]]
  wei <- first_col(t, c("WEI.DVOA", "WEIGHTEDDVOA"))
  if (all(is.na(wei))) {
    ext <- keep(tabs, \(x) nrow(x) >= 31 && "TEAM" %in% names(x) &&
                           any(c("WEI.DVOA", "WEIGHTEDDVOA") %in% names(x)))
    if (length(ext)) wei <- first_col(ext[[1]], c("WEI.DVOA", "WEIGHTEDDVOA"))[match(t$TEAM, ext[[1]]$TEAM)]
  }
  wl <- str_match(t[["W-L"]], "^(\\d+)-(\\d+)(?:-(\\d+))?$")
  tibble(
    source_file = basename(path),
    team       = coalesce(TEAM_MAP[t$TEAM], t$TEAM),
    total_dvoa = pct(t$TOTALDVOA),
    off_dvoa   = pct(first_col(t, c("OFFENSEDVOA", "OFF.DVOA"))),
    def_dvoa   = pct(first_col(t, c("DEFENSEDVOA", "DEF.DVOA"))),
    st_dvoa    = pct(first_col(t, c("S.T.DVOA", "SPECIALDVOA", "SPECIALVOA"))),
    wei_dvoa   = pct(wei),
    dave       = pct(first_col(t, c("TOTALDAVE", "DAVE"))),     # FO's preseason projection blended with DVOA (early weeks)
    wins = as.integer(wl[, 2]), losses = as.integer(wl[, 3]), ties = coalesce(as.integer(wl[, 4]), 0L)
  )
}

# Records through each week, every season
sched <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", !is.na(result))
tg <- bind_rows(
  sched |> transmute(season, week, team = home_team, r =  result),
  sched |> transmute(season, week, team = away_team, r = -result)
)
records_through <- function(szn, wk) {
  tg |> filter(season == szn, week <= wk) |>
    group_by(team) |>
    summarise(w = sum(r > 0), l = sum(r < 0), t = sum(r == 0), .groups = "drop")
}

# Candidate seasons from the file name (season in the URL or capture year, and the year before)
identify <- function(d, weeks = 10:15) {
  yrs <- as.integer(str_extract_all(d$source_file[1], "20\\d{2}")[[1]])
  cands <- unique(c(yrs, yrs - 1, yrs - 2))
  cands <- cands[cands %in% unique(sched$season)]
  hits <- expand_grid(season = cands, week = weeks) |>
    filter(pmap_lgl(list(season, week), function(s, w) {
      rec <- records_through(s, w)
      j <- d |> inner_join(rec, by = "team")
      nrow(j) == nrow(rec) && nrow(rec) >= 31 && all(j$wins == j$w & j$losses == j$l & j$ties == j$t)
    }))
  # weeks past the end of a season repeat the final records: keep the earliest
  hits <- hits |> group_by(season) |> slice_min(week, n = 1) |> ungroup()
  if (nrow(hits) != 1) return(NULL)
  d |> mutate(season = hits$season, through_week = hits$week)
}
