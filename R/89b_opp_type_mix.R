# =============================================================================
# 89b_opp_type_mix.R
# Diagnostic for R/89: where do the finer play types gain in weeks 2–4?
# With types, a team's rating = Σ its own share of each type × (league level
# of that type + its team effect). The team effects are shrunk (ridge) early
# in the season; the play-mix part (how often it throws deep, runs outside,
# passes at all) is not. So the early gain could come from the play mix as an
# unshrunk signal, not from the opponent adjustment.
#   *_nomix   same opponent adjustment, every type at the league mean level:
#             no credit for the play mix (within or across types)
# If the weeks 2–4 gain disappears, it came from the mix.
# =============================================================================

options(xepa_opp_type = FALSE)                       # compares against xEPA before play-type adjustment (adopted after this test)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
DIR <- file.path(PROJ_ROOT, "data", "processed", "opp_type")
V <- list(base = list(), t3 = list(types = TY$t3), full_100 = list(types = TY$full, lam_f = 100),
          t3_nomix = list(types = TY$t3, mix = "none"), depth_100_nomix = list(types = TY$depth, lam_f = 100, mix = "none"),
          full_100_nomix = list(types = TY$full, lam_f = 100, mix = "none"))
RES <- run_all(V, DIR, force = commandArgs(TRUE))
S1 <- score_variants(RES)
cli::cli_h1("Play mix vs opponent adjustment: Δr vs adopted xEPA")
print(S1$SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
print_levels(S1$LEV |> filter(set == "all_games"))

# play mix alone as a predictor: weekly share of passes / deep passes / outside runs (home − away), partial on xEPA
mixw <- map_dfr(SEAS, function(s) { wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2 & wks <= 8]
  map_dfr(wks, \(w) { r <- which(P$season == s & P$week < w & is_scrim)
    tibble(team = P$posteam[r], pass = pt[r] == "pass", deep = coalesce(P$pass_length[r] == "deep", FALSE), out = TY$user$fine[r] == "r_outside") |>
      group_by(team) |> summarise(pass = mean(pass), deep = mean(deep), out = mean(out)) |> mutate(season = s, week = w) }) })
Gm <- S1$G |> filter(week >= 2, week <= 8) |> left_join(mixw, by = c("season", "week", "home_team" = "team")) |>
  left_join(mixw, by = c("season", "week", "away_team" = "team"), suffix = c("_h", "_a")) |>
  mutate(d_pass = pass_h - pass_a, d_deep = deep_h - deep_a, d_out = out_h - out_a)
cli::cli_h2("Weeks 2–8: margin ~ xEPA (base) + play-mix differences (2006–15 for deep)")
print(summary(lm(margin ~ x_base + d_pass + d_deep + d_out, Gm |> filter(season >= 2006)))$coefficients |> round(3))
