# =============================================================================
# _home_terms.R  (sourced by R/46)
# Game-level home-field terms of the weekly blend (adopted 2026-12-15, user;
# tested in R/96 and R/97). Home team's side, 0 at neutral sites unless noted:
#   ht_bye   home team off a bye minus visitor off a bye (12+ days' rest, week 2+;
#            also counts at neutral sites)
#   ht_west  visitor based in Pacific time, stadium in Eastern or Central time,
#            kickoff 1pm ET or earlier
#   ht_cold  (60F - normal temperature) / 10 at an outdoor stadium for that month;
#            normals come from the other seasons, so it is known before the game.
#            Linear: hot stadiums get a smaller home edge. Indoors 0.
#   ht_div   division game
# Not adopted: rest in days, miles, stadium edges (R/97), PIT/GB/SEA term (R/96).
# =============================================================================

HOME_TERMS <- c("ht_bye", "ht_west", "ht_cold", "ht_div")
STADIUM_TZ <- local({                                   # hours from Eastern
  z <- list(`0` = "ATL00 BAL00 BOS00 BOS99 BUF00 BUF01 CAR00 CIN00 CLE00 DET00 DET99 IND00 IND99 JAX00 MIA00 NYC00 NYC01 PHI00 PHI99 PIT00 TAM00 WAS00",
            `-1` = "BRG00 CHI98 CHI99 DAL00 DAL99 GNB00 HOU00 KAN00 MEX00 MIN00 MIN98 NAS00 NOR00 SAN00 STL00",
            `-2` = "DEN00 PHO00 PHO99", `-3` = "OAK00 SDG00 SEA00 SEA99 SFO00 SFO01", `5` = "LON00")
  unlist(lapply(names(z), \(k) { id <- strsplit(z[[k]], " ")[[1]]; setNames(rep(as.numeric(k), length(id)), id) })) })

home_terms <- function(game_ids, seasons = DEV_SEASONS) {
  S <- as_tibble(as.data.frame(unclass(read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "schedules", "games_all.parquet"))))) |>
    filter(season %in% seasons, game_type == "REG") |>
    transmute(game_id, season, week, ht = home_team, at = away_team, st = stadium_id, hm = as.numeric(location == "Home"), month = as.integer(substr(gameday, 6, 7)),
              hr = as.integer(substr(gametime, 1, 2)), out = roof %in% c("outdoors", "open"), temp, home_rest, away_rest, div_game)
  miss <- setdiff(S$st, names(STADIUM_TZ)); if (length(miss)) stop("_home_terms.R: add a time zone for stadium ", paste(miss, collapse = ", "))
  base <- S |> filter(hm == 1) |> count(season, team = ht, st) |> group_by(season, team) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup()
  base$st[base$season == 2005 & base$team == "NO"] <- "SAN00"                # Katrina season: based in San Antonio
  S$ab <- base$st[match(paste(S$season, S$at), paste(base$season, base$team))]
  ind <- S |> group_by(st, season) |> summarise(ind = mean(!out) > .5, .groups = "drop")
  S <- S |> left_join(ind, by = c("st", "season"))
  norm <- function(s, id, m) { o <- S[S$season != s & S$out & S$month == m & !is.na(S$temp), ]; x <- o$temp[o$st == id]; if (length(x) >= 3) mean(x) else mean(o$temp) }
  ky <- S |> filter(!ind, hm == 1) |> distinct(season, st, month); ky$ntemp <- pmap_dbl(list(ky$season, ky$st, ky$month), norm)
  S <- S |> left_join(ky, by = c("season", "st", "month"))
  bye <- \(r) as.numeric(S$week > 1 & r >= 12)
  X <- cbind(ht_bye = bye(S$home_rest) - bye(S$away_rest),
             ht_west = S$hm * (STADIUM_TZ[S$ab] == -3 & STADIUM_TZ[S$st] >= -1 & S$hr <= 13),
             ht_cold = coalesce((60 - S$ntemp) / 10, 0), ht_div = S$hm * S$div_game)
  m <- match(game_ids, S$game_id); stopifnot(!anyNA(m), !anyNA(X)); rownames(X) <- NULL
  X[m, , drop = FALSE]
}
