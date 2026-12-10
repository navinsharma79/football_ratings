# =============================================================================
# ext_coaching.R
# Build season-level HC / OC / DC table from a Pro-Football-Reference scrape.
#
# Inputs:  data/external/coaching/pfr_coaches_raw.tsv  (team-page "meta" block, scraped via
#          browser because PFR sits behind Cloudflare; one row per team-season)
#          nflreadr::load_schedules()     (per-game home/away coach -> week map)
# Output:  data/external/coaching/coaching_staff.csv
#          season, team, head_coach, offensive_coordinator,
#          defensive_coordinator, notes
#
# PFR lists staff in NO particular chronological order (e.g. 2000 ARI lists
# McGinnis before Tobin), so:
#   * Week-1 HC comes from nflreadr's week-1 game; the change week comes from
#     PFR's W-L-T split (nflreadr misses some changes, e.g. 2015 MIA/TEN).
#   * When PFR lists >1 coordinator, the week-1 holder is inferred by
#     continuity: held the same job for that franchise the prior season, else
#     was promoted to interim HC that season, else the one NOT retained next
#     season. Unresolvable cases are flagged "order unverified".
#   * PFR does not give the week of coordinator changes, nor who called plays.
# =============================================================================

suppressMessages({
  library(dplyr)
})

args <- commandArgs(trailingOnly = TRUE)
PROJ_ROOT <- if (length(args) >= 1) args[1] else "."
raw_path  <- file.path(PROJ_ROOT, "data", "external", "coaching", "pfr_coaches_raw.tsv")
out_path  <- file.path(PROJ_ROOT, "data", "external", "coaching", "coaching_staff.csv")

raw <- read.delim(raw_path, quote = "", colClasses = "character",
                  na.strings = character(), stringsAsFactors = FALSE)
raw <- raw |>
  mutate(code = sub("_\\d+$", "", key),
         season = as.integer(sub("^.*_", "", key))) |>
  filter(status == "200")

# PFR franchise code -> nflverse abbreviation in use that season
team_abbr <- function(code, season) {
  fixed <- c(crd = "ARI", atl = "ATL", rav = "BAL", buf = "BUF", car = "CAR",
             chi = "CHI", cin = "CIN", cle = "CLE", dal = "DAL", den = "DEN",
             det = "DET", gnb = "GB", htx = "HOU", clt = "IND", jax = "JAX",
             kan = "KC", mia = "MIA", min = "MIN", nwe = "NE", nor = "NO",
             nyg = "NYG", nyj = "NYJ", phi = "PHI", pit = "PIT", sfo = "SF",
             sea = "SEA", tam = "TB", oti = "TEN", was = "WAS")
  if (code == "rai") return(if (season <= 2019) "OAK" else "LV")
  if (code == "sdg") return(if (season <= 2016) "SD" else "LAC")
  if (code == "ram") return(if (season <= 2015) "STL" else "LA")
  unname(fixed[code])
}

parse_people <- function(s) {
  if (is.na(s) || s == "") return(data.frame(name = character(), id = character(), rec = character()))
  parts <- strsplit(s, "|", fixed = TRUE)[[1]]
  m <- t(vapply(parts, function(p) {
    x <- strsplit(p, "~", fixed = TRUE)[[1]]
    length(x) <- 3; x[is.na(x)] <- ""; x
  }, character(3)))
  data.frame(name = m[, 1], id = m[, 2], rec = m[, 3], row.names = NULL)
}

role_ids <- function(code_, season_, col) {
  r <- raw[raw$code == code_ & raw$season == season_, ]
  if (nrow(r) == 0) return(NULL)              # season not scraped -> unknown
  parse_people(r[[col]][1])$id
}

last_name <- function(x) tolower(sub(".*\\s", "", trimws(x)))
games_in <- function(rec) sum(as.integer(strsplit(rec, "-")[[1]]))

# ---- per-game head coach / week map from nflreadr ---------------------------
# 1999 / 2021 rows in the raw file exist only for coordinator continuity checks
OUT_SEASONS <- 2000:2020
sched <- nflreadr::load_schedules(seasons = OUT_SEASONS) |>
  filter(game_type == "REG")
games <- bind_rows(
  sched |> transmute(season, week, team = home_team, coach = home_coach),
  sched |> transmute(season, week, team = away_team, coach = away_coach)
) |> arrange(season, team, week)

# ---- coordinator ordering ---------------------------------------------------
# Week-1 holder for cases the continuity rules can't resolve (PFR id)
MANUAL_FIRST <- data.frame(
  code   = c("crd",     "cle",     "rai"),
  season = c(2018L,     2018L,     2006L),
  role   = c("oc",      "oc",      "oc"),
  id     = c("McCoMi1", "HaleTo0", "WalsTo0")   # McCoy, Haley, Walsh
)

order_coords <- function(p, code_, season_, col, hc_later_ids) {
  if (nrow(p) <= 1) return(list(p = p, resolved = TRUE, how = ""))
  prev <- role_ids(code_, season_ - 1, col)
  nxt  <- role_ids(code_, season_ + 1, col)
  in_prev <- p$id %in% prev
  to_hc   <- p$id %in% hc_later_ids
  in_next <- p$id %in% nxt
  first <- NA; how <- ""
  if (sum(in_prev) == 1) {
    first <- which(in_prev); how <- "prior-season holder"
  } else if (sum(to_hc) == 1) {
    first <- which(to_hc); how <- "promoted to interim HC"
  } else if (!is.null(nxt) && sum(!in_next) == 1 && nrow(p) == 2) {
    first <- which(!in_next); how <- "not retained next season"
  }
  if (is.na(first)) {
    ov <- MANUAL_FIRST[MANUAL_FIRST$code == code_ & MANUAL_FIRST$season == season_ &
                         MANUAL_FIRST$role == col, "id"]
    if (length(ov) == 1 && ov %in% p$id) {
      first <- match(ov, p$id); how <- "manual review, not PFR"
    } else return(list(p = p, resolved = FALSE, how = ""))
  }
  list(p = rbind(p[first, ], p[-first, ]), resolved = TRUE, how = how)
}

role_hints <- function(other) {
  # pull "Other Notable Asst." entries that mention interim or OC/DC duty
  # (not special-teams / passing-game / quality-control "coordinators")
  if (is.na(other) || other == "") return(character())
  items <- trimws(strsplit(gsub(" and ", ", ", other), ",\\s*(?![^()]*\\))", perl = TRUE)[[1]])
  pat <- "Interim|\\bOC\\b|\\bDC\\b|Offensive Coordinator|Defensive Coordinator|Play[- ]?call"
  items[grepl(pat, items)]
}

# ---- build ------------------------------------------------------------------
out_idx <- which(raw$season %in% OUT_SEASONS)
rows <- vector("list", length(out_idx))
for (i in seq_along(out_idx)) {
  r <- raw[out_idx[i], ]
  abbr <- team_abbr(r$code, r$season)
  notes <- character()

  hc <- parse_people(r$hc)
  # PFR sometimes has a second, unlinked "Coach:" line (WAS 2010-13 exec
  # title, PHI 2015 personnel remark); keep linked coaches only, once each
  hc <- hc[hc$id != "", ]
  hc <- hc[!duplicated(hc$id), ]
  tg <- games[games$season == r$season & games$team == abbr, ]
  wk1 <- if (nrow(tg)) tg$coach[1] else NA_character_
  hc_first <- match(last_name(wk1), last_name(hc$name))
  if (is.na(hc_first)) {
    hc_first <- 1
    notes <- c(notes, sprintf("HC week-1 unverified (nflreadr: %s)", wk1))
  }
  hc <- rbind(hc[hc_first, ], hc[-hc_first, ])
  if (nrow(hc) > 1) {
    # games coached by the week-1 HC from PFR's W-L-T split. nflreadr's
    # per-game coach is unreliable here (misses 2015 MIA/TEN; wrong change
    # game for 2000 ARI/WAS), so it is used only when PFR gives no record.
    g <- if (hc$rec[1] != "") games_in(hc$rec[1]) else
      if (nrow(tg)) which(tg$coach != wk1)[1] - 1L else NA_integer_
    wk <- if (!is.na(g) && g >= 1 && g <= nrow(tg)) tg$week[g] else NA
    lbl <- ifelse(hc$rec == "", hc$name, sprintf("%s (%s)", hc$name, hc$rec))
    notes <- c(notes, sprintf("HC change after wk %s: %s -> %s",
                              wk, lbl[1], paste(lbl[-1], collapse = " -> ")))
    if (nrow(hc) > 2) notes <- c(notes, "3+ HCs listed; order after first unverified")
  }
  hc_later_ids <- hc$id[-1]

  out <- list()
  for (role in c("oc", "dc")) {
    lab <- toupper(role)
    p <- parse_people(r[[role]])
    if (nrow(p) == 0) {
      notes <- c(notes, sprintf("No %s listed on PFR", lab))
      out[[role]] <- ""
      next
    }
    o <- order_coords(p, r$code, r$season, role, hc_later_ids)
    p <- o$p
    out[[role]] <- p$name[1]
    if (nrow(p) > 2 && o$resolved) notes <- c(notes, sprintf("%s: 3+ listed; order after first unverified", lab))
    if (nrow(p) > 1) {
      notes <- c(notes, if (o$resolved)
        sprintf("%s change mid-season (wk not on PFR): %s -> %s [order by %s]",
                lab, p$name[1], paste(p$name[-1], collapse = " -> "), o$how)
      else
        sprintf("%s: PFR lists %s; order unverified (mid-season change or co-coordinators)",
                lab, paste(p$name, collapse = ", ")))
    }
    if (hc$id[1] %in% p$id) notes <- c(notes, sprintf("Week-1 HC also listed as %s", lab))
  }

  hints <- role_hints(r$other)
  if (length(hints)) notes <- c(notes, paste("PFR asst.:", paste(hints, collapse = "; ")))

  rows[[i]] <- data.frame(
    season = r$season, team = abbr, head_coach = hc$name[1],
    offensive_coordinator = out$oc, defensive_coordinator = out$dc,
    notes = paste(notes, collapse = "; "))
}

staff <- bind_rows(rows) |> arrange(season, team)
write.csv(staff, out_path, row.names = FALSE, na = "")
cat(sprintf("Wrote %d rows (%d-%d) to %s\n", nrow(staff), min(staff$season),
            max(staff$season), out_path))
cat(sprintf("Rows with notes: %d; unverified orders: %d\n",
            sum(staff$notes != ""), sum(grepl("unverified", staff$notes))))
