# =============================================================================
# 50_agl.R
# Prior-year injuries in the preseason model (user, 2026-12-09).
# Adjusted Games Lost (Football Outsiders): starters' and key reserves' games
# lost to injury, weighted by injury-report status and how likely a listed
# player is to play. Team totals 2007-2015 parsed from FO's annual AGL
# articles (Wayback Machine copies, gitignored data/external/agl; 2013
# appears in two articles, r 0.98, averaged).
# Questions:
#   1. How does the current model account for last year's injuries? It has
#      no injury term: last season's rating (already dragged down by
#      injuries) carries over with weight ~1, diluted by the season before,
#      and the QB term explicitly compares this year's starter with last
#      year's QB play. Test: do teams with high AGL in s−1 beat their
#      preseason forecast in s? Sanity: AGL in s itself should hurt.
#   2. Is AGL more predictive than the play-by-play missing-value measure
#      (R/49)? Both added to the two-season preseason rating, scored on the
#      seasons with AGL for s−1 (2008-2015), weekly blend = smooth fade.
# Output: data/processed/agl_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
fix_team <- \(x) recode(x, OAK = "LV", SD = "LAC", STL = "LA", JAC = "JAX")
AGL <- read_csv(file.path(PROJ_ROOT, "data", "external", "agl", "agl_team.csv"), show_col_types = FALSE) |>
  mutate(team = fix_team(team)) |> group_by(season) |> mutate(agl_z = (agl - mean(agl)) / sd(agl)) |> ungroup()
stopifnot(all(AGL$team %in% unlist(map(H$A, "teams"))))
yy <- AGL |> inner_join(AGL |> transmute(season = season - 1, team, nxt = agl), by = c("season", "team"))
cat(sprintf("AGL year to year: r %.3f (n %d)\n", cor(yy$agl, yy$nxt), nrow(yy)))

# PBP missing-value measure from R/49 (home - away, per sd)
I49 <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "preseason_injury_fade_dev.parquet")) |> select(game_id, inj_key = inj1_key, inj_all = inj1_all)
D <- G |> filter(season >= 2008) |> left_join(I49, by = "game_id")
SEAS8 <- sort(unique(D$season))
side_val <- function(tbl, v, sh) { h <- D |> select(season, team = home_team) |> left_join(tbl |> mutate(season = season + sh), by = c("season", "team"))
  a <- D |> select(season, team = away_team) |> left_join(tbl |> mutate(season = season + sh), by = c("season", "team")); coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
D$agl_prev <- side_val(AGL, "agl_z", 1)                     # AGL in s−1
D$agl_now <- side_val(AGL, "agl_z", 0)                      # AGL in s (diagnostic only: not known before the season)
stopifnot(!anyNA(D$inj_key))

# --- 1. what the current model does with last year's injuries --------------------------------------------
G0 <- G; S0 <- SEAS; G <- D; SEAS <- SEAS8                  # stageA() uses G and SEAS
B2 <- c("p_xepa", "p2_tot", "qbp")
base <- stageA(B2); D$pre_base <- base$pred
team_resid <- bind_rows(D |> transmute(season, team = home_team, r = margin - home * base$coef["home"] - pre_base),
                        D |> transmute(season, team = away_team, r = -(margin - home * base$coef["home"] - pre_base))) |>
  group_by(season, team) |> summarise(resid = mean(r), games = n(), .groups = "drop") |>
  left_join(AGL |> transmute(season = season + 1, team, agl_prev = agl_z), by = c("season", "team")) |>
  left_join(AGL |> transmute(season, team, agl_now = agl_z), by = c("season", "team")) |>
  left_join(PRI |> select(season, team, p_tot), by = c("season", "team"))
cat(sprintf("Team-season residual vs preseason forecast (points/game) and AGL, %d team-seasons:\n", nrow(team_resid)))
cat(sprintf("  r(resid, AGL last season) %+.3f   slope %+.2f pts per sd\n", cor(team_resid$resid, team_resid$agl_prev), coef(lm(resid ~ agl_prev, team_resid))[2]))
cat(sprintf("  r(resid, AGL this season) %+.3f   slope %+.2f pts per sd  (sanity: injuries this season hurt)\n", cor(team_resid$resid, team_resid$agl_now), coef(lm(resid ~ agl_now, team_resid))[2]))
cat(sprintf("  r(AGL last season, last season's rating) %+.3f\n", cor(team_resid$agl_prev, team_resid$p_tot)))
tq <- team_resid |> mutate(q = ntile(agl_prev, 4)) |> group_by(q) |> summarise(agl_prev_sd = mean(agl_prev), last_rating = mean(p_tot), resid = mean(resid), n = n())
cat("  by quartile of last season's AGL:\n"); print(tq |> mutate(across(where(is.double), \(x) round(x, 2))))

# --- 2. AGL vs the play-by-play measure as preseason terms ---------------------------------------------------
cat(sprintf("r(AGL last season, PBP key-player missing value) at game level: %.3f\n", cor(D$agl_prev, D$inj_key)))
SPECS <- list(base = B2, agl = c(B2, "agl_prev"), pbp_key = c(B2, "inj_key"), pbp_all = c(B2, "inj_all"), agl_pbp = c(B2, "agl_prev", "inj_key"))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients (points per sd), 2008-2015")
for (n in names(FA)) cat(sprintf("%-8s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
stopifnot(!any(names(SPECS) %in% setdiff(names(D), c("base"))))
for (n in names(SPECS)) { D[[paste0("pre_", n)]] <- FA[[n]]$pred; D[[n]] <- stageB_smooth(FA[[n]]$pred, D, SEAS8) }
G <- G0; SEAS <- S0
sc <- make_scorer(D, all_label = "1-17"); sc2 <- make_scorer(D |> filter(week >= 2), all_label = "2-17")
cli::cli_h1("Prior-year injuries, DEV 2008-15 (games {nrow(D)})")
print(sc$wide(map_dfr(c(paste0("pre_", names(SPECS)), names(SPECS)), sc$summ)), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")), map(setdiff(names(SPECS), "base"), \(n) sc$pair(n, "base")))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
print(bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc2$pair(paste0("pre_", n), "pre_base"))) |> filter(bucket == "2-17") |> mutate(across(where(is.double), \(x) round(x, 4))))
write_parquet(team_resid, file.path(PROJ_ROOT, "data", "processed", "agl_dev.parquet"))
cli::cli_alert_success("Wrote agl_dev.parquet")
