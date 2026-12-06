# =============================================================================
# 15_hyp_summary.R
# Screen hypothesis results and write the catalog.
#
# A hypothesis "survives" on a base when all hold:
#   - BH-adjusted q < 0.10 for the one-sided p (Δ/bootstrap SE, normal) on view A,
#     across every hypothesis tested on that base (play + team level)
#   - Δ > 0 in both DEV halves (2001-2008, 2009-2015)
#   - Δ > 0 on the replication view B (games 1-8 → 9-12)
# Survivors are candidates only: selection over hundreds of tests on DEV still
# inflates them, so they go to a combined LOSO stack, then to one VAL check.
#
# Inputs:  data/processed/hyp_play_results.parquet, hyp_team_results.parquet,
#          analysis/hypotheses_backlog.csv
# Outputs: analysis/hypotheses.csv (full catalog), console summary
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
pd <- file.path(PROJ_ROOT, "data", "processed")

play <- read_parquet(file.path(pd, "hyp_play_results.parquet")) |> mutate(level = "play")
team_files <- c("hyp_team_results.parquet", "hyp_team2_results.parquet", "hyp_qb_results.parquet")
team <- map_dfr(team_files[file.exists(file.path(pd, team_files))], \(f)
  read_parquet(file.path(pd, f)) |> mutate(level = "team", family = sub("hyp_(.*)_results.parquet", "\\1", f),
                                           source = NA_character_, desc = coefs)) |>
  distinct(id, base, .keep_all = TRUE)
res <- bind_rows(play, team) |> filter(!is.na(rA))

res <- res |>
  group_by(base) |>
  # p from the bootstrap SE (normal approx): 1000 reps can't resolve p below 0.001,
  # which BH over ~700 tests needs
  mutate(se = (dA_hi - dA_lo) / 3.92, p_z = pnorm(-dA / se), q = p.adjust(p_z, "BH")) |>
  ungroup() |>
  mutate(survives = q < 0.10 & dA_h1 > 0 & dA_h2 > 0 & dB > 0)

cat(sprintf("\n%d tests (%d play-level ids, %d team-level ids) × bases\n",
            nrow(res), n_distinct(play$id), n_distinct(team$id %||% character())))
cat("Survivors per base:\n"); print(res |> count(base, survives))

show <- function(d) print(d |> select(id, base, n_seasons, rA, dA, dA_lo, dA_hi, q, dA_h1, dA_h2, dB) |>
                            mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
cat("\n== Survivors ==\n"); show(res |> filter(survives) |> arrange(base, desc(dA)))
cat("\n== Top 25 by Δ (plain base), any status ==\n"); show(res |> filter(base == "plain") |> slice_max(dA, n = 25))
cat("\n== Top 25 by Δ (nfelo base), any status ==\n"); show(res |> filter(base == "nfelo") |> slice_max(dA, n = 25))
cat("\n== Family best (plain base) ==\n")
print(res |> filter(base == "plain") |> group_by(family) |>
        summarise(n = n(), best = id[which.max(dA)], best_dA = max(dA), share_pos = mean(dA > 0), n_surv = sum(survives)) |>
        arrange(desc(best_dA)) |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)

wide <- res |>
  select(id, level, family, source, desc, base, n_seasons, rA, dA, dA_lo, dA_hi, q, dA_h1, dA_h2, dB, survives) |>
  pivot_wider(names_from = base, values_from = c(rA, dA, dA_lo, dA_hi, q, dA_h1, dA_h2, dB, survives)) |>
  mutate(status = case_when(survives_plain | survives_nfelo ~ "survives screen",
                            TRUE ~ "tested: no robust gain"))
backlog <- read_csv(file.path(PROJ_ROOT, "analysis", "hypotheses_backlog.csv"), show_col_types = FALSE) |>
  mutate(level = "backlog")
catalog <- bind_rows(wide |> mutate(across(where(is.double), \(x) round(x, 4))), backlog)
write_csv(catalog, file.path(PROJ_ROOT, "analysis", "hypotheses.csv"), na = "")
cat(sprintf("\nWrote analysis/hypotheses.csv: %d entries (%d tested ids, %d backlog)\n",
            nrow(catalog), nrow(wide), nrow(backlog)))
