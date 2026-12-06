# =============================================================================
# 11_dvoa_compare.R
# DVOA vs our ratings on the within-season task (train = all but the last 4
# games, predict last-4 point margin per game), DEV seasons only.
#
# DVOA input is the point-in-time week-13 snapshot (ext_dvoa_wk13.R): no
# holdout games in it. Seasons with a snapshot inside DEV: 2003-2006, 2008,
# 2010, 2012 (2006 is through week 12). VAL/TEST snapshots are never scored here.
#
# Stage 2 (bottom line): r(rating, holdout margin per game), within season,
# averaged over seasons; paired stratified bootstrap of differences.
# Stage 1 (self-prediction): r(week-13 DVOA, inferred last-4 DVOA); for EPA
# the analogous number is in 06_validation.
# Sanity rows (leak by construction, not competitors): contemporaneous final
# DVOA and inferred last-4 DVOA vs holdout margin.
#
# Output: data/processed/dvoa_compare_dev.parquet
# =============================================================================

suppressMessages({ library(tidyverse); library(cli) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
set.seed(20261206)
N_BOOT <- 2000L
DVOA_DIR <- file.path(PROJ_ROOT, "data", "external", "dvoa")

ours <- readRDS(file.path(PROJ_ROOT, "data", "processed", "wepa_refit_dev.rds"))$pred_tbl
wk13 <- read_csv(file.path(DVOA_DIR, "dvoa_wk13.csv"), show_col_types = FALSE) |>
  filter(season %in% DEV_SEASONS)
l4   <- read_csv(file.path(DVOA_DIR, "dvoa_l4_inferred.csv"), show_col_types = FALSE) |>
  filter(season %in% DEV_SEASONS)
fin  <- read_csv(file.path(DVOA_DIR, "dvoa_final_contemp.csv"), show_col_types = FALSE) |>
  filter(season %in% DEV_SEASONS)

d <- ours |>
  inner_join(wk13 |> select(season, team, dvoa_wk13 = total_dvoa, wdvoa_wk13 = wei_dvoa,
                            off_wk13 = off_dvoa, def_wk13 = def_dvoa, st_wk13 = st_dvoa),
             by = c("season", "team")) |>
  left_join(l4 |> select(season, team, l4_total), by = c("season", "team")) |>
  left_join(fin |> select(season, team, final_contemp = total_dvoa), by = c("season", "team")) |>
  mutate(dvoa_off_def = off_wk13 - def_wk13)            # DVOA without special teams

n_missing <- ours |> filter(season %in% unique(wk13$season)) |> anti_join(d, by = c("season", "team")) |> nrow()
if (n_missing) cli::cli_abort("{n_missing} team-seasons failed to join")
seasons <- sort(unique(d$season))
cli::cli_alert_info("DEV seasons with a week-13 snapshot: {paste(seasons, collapse = ' ')} ({nrow(d)} team-seasons)")

VARIANTS <- c("plain_adj", "nfelo_adj", "refit_def4", "dvoa_wk13", "wdvoa_wk13", "dvoa_off_def")
SANITY   <- c("final_contemp", "l4_total")

idx  <- split(seq_len(nrow(d)), d$season)
r_of <- function(ix, cols, y = "ho_margin") {
  m <- vapply(ix, \(i) cor(as.matrix(d[i, cols]), d[[y]][i])[, 1], numeric(length(cols)))
  if (is.matrix(m)) setNames(rowMeans(m), cols) else setNames(mean(m), cols)
}
point <- r_of(idx, VARIANTS)
boot  <- t(replicate(N_BOOT, r_of(map(idx, \(i) sample(i, replace = TRUE)), VARIANTS)))

summ <- tibble(variant = VARIANTS, r = point) |>
  mutate(ci_lo = apply(boot, 2, quantile, .025), ci_hi = apply(boot, 2, quantile, .975),
         d_vs_dvoa = point - point["dvoa_wk13"],
         d_lo = apply(boot - boot[, "dvoa_wk13"], 2, quantile, .025),
         d_hi = apply(boot - boot[, "dvoa_wk13"], 2, quantile, .975),
         p_gt_dvoa = colMeans(boot > boot[, "dvoa_wk13"]))
cli::cli_h2("Stage 2: rating → last-4 margin per game (DEV, week-13 snapshot seasons)")
print(summ |> mutate(across(where(is.double), \(x) round(x, 3))))

per_season <- map_dfr(seasons, \(s) { i <- which(d$season == s)
  tibble(season = s, n = length(i), !!!setNames(as.list(r_of(list(i), VARIANTS)), VARIANTS)) })
cli::cli_h2("Per season")
print(per_season |> mutate(across(where(is.double), \(x) round(x, 3))))

cli::cli_h2("Stage 1 and sanity checks")
s1 <- r_of(idx, "dvoa_wk13", y = "l4_total")
cli::cli_alert_info("r(week-13 DVOA, inferred last-4 DVOA) = {round(s1, 3)}")
cli::cli_alert_info("leaky: r(contemporaneous final, last-4 margin) = {round(r_of(idx, 'final_contemp'), 3)}; r(inferred last-4 DVOA, last-4 margin) = {round(r_of(idx, 'l4_total'), 3)}")

arrow::write_parquet(summ |> mutate(stage = "margin") |>
                       bind_rows(tibble(variant = "dvoa_wk13_self", r = s1, stage = "self")),
                     file.path(PROJ_ROOT, "data", "processed", "dvoa_compare_dev.parquet"))
cli::cli_alert_success("Wrote dvoa_compare_dev.parquet")
