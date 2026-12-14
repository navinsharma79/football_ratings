# =============================================================================
# 93_mix_pieces.R
# Which play-mix piece drove the fine play types' weeks 2–4 gain in R/89?
# (user asked 2026-12-12, after R/92 found deep-pass share alone does nothing)
#
# With fine types, a team's rating includes Σ its share of each fine type ×
# that type's league level. Levels are not shrunk, so the mix enters at full
# weight in week 2 while the team effects are ridge-shrunk. R/89b: without mix
# credit the fine split loses everywhere. Here the mix credit is switched on
# one piece at a time.
#
# Part 1: cached R/89 variants vs t3 (now the adopted xEPA), split by era.
#   2003–05 has no pass depth/location: passes are one fine type there, so any
#   gain in those seasons comes from the run split (inside/outside).
# Part 2: weekly-only variants on the depth split (short / deep / unknown
#   passes; inside / outside / unknown runs; lam_f 100), adopted t3 weights:
#   dq_all      all within-type mix credit (≈ R/89 depth_100 without refit)
#   dq_none     fine deviations only, no within-type mix credit
#   dq_px       only "pass with no recorded depth" vs other passes
#   dq_pdeep    only deep vs other passes
#   dq_pass     all pass fine levels; runs pooled
#   dq_run      all run fine levels; passes pooled
#   dq_off/def  all mix credit on one side only (plays called / plays faced)
# Scored on xEPA alone vs t3, weeks 2–17 by bucket, all seasons and by era.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
stopifnot(identical(TYPES_BASE_NAME, "t3"))
DIR89 <- file.path(PROJ_ROOT, "data", "processed", "opp_type"); DIR <- file.path(PROJ_ROOT, "data", "processed", "mix_pieces")

# fine-type shares and levels (DEV pooled) for context
dep <- TY$depth$fine
cli::cli_h2("Depth split: share of plays and mean EPA by fine type, 2001–05 vs 2006–15")
print(tibble(era = if_else(P$season <= 2005, "2001-05", "2006-15"), fine = dep, epa = P$epa, s = is_scrim) |> filter(s) |>
        group_by(era, fine) |> summarise(n = n(), epa = mean(epa, na.rm = TRUE), .groups = "drop_last") |>
        mutate(share = n / sum(n)) |> ungroup() |> mutate(across(c(epa, share), \(x) round(x, 3))), n = Inf)

KD <- list(types = TY$depth, lam_f = 100, refit = FALSE)
V <- list(dq_all = KD, dq_none = c(KD, keep = "<none>"), dq_px = c(KD, keep = "p_x"), dq_pdeep = c(KD, keep = "p_deep"),
          dq_pass = c(KD, list(keep = c("p_short", "p_deep", "p_x"))), dq_run = c(KD, list(keep = c("r_inside", "r_outside", "r_x"))),
          dq_off = c(KD, side = "off"), dq_def = c(KD, side = "def"))

# check: with keep/side left out, the columns are R/89 depth_100's (its own weights reproduce its weekly ratings)
local({ d1 <- readRDS(file.path(DIR89, "depth_100.rds")); s <- 2010; w <- 5; S <- week_S(s, w)
  M <- xepa_cols_v(S, "2010", list(types = TY$depth, lam_f = 100), RIDGE, w); b <- d1$b[["2010"]]
  ref <- d1$TW |> filter(season == s, week == w); x <- as.vector(M[, names(b), drop = FALSE] %*% b)
  stopifnot(max(abs(x - ref$x[match(S$teams, ref$team)])) < 1e-9); cli::cli_alert_success("depth_100 reproduced (2010 week 5)") })

RES <- c(map(c("t3", "depth_100", "user_300", "full_100") |> set_names(), \(nm) readRDS(file.path(DIR89, paste0(nm, ".rds")))),
         run_all(V, DIR, force = commandArgs(TRUE)))

Gx <- add_weekly(G, RES)
sc <- make_scorer(Gx, all_label = "1-17")
ERA <- list(all = \(d) TRUE, `2003-05` = \(d) d$season[1] <= 2005, `2006-15` = \(d) d$season[1] >= 2006)
TAB <- map_dfr(setdiff(names(RES), "t3"), \(nm) imap_dfr(ERA, \(k, era) sc$pair(paste0("x_", nm), "x_t3", k) |>
  select(bucket, d, lo, hi, p) |> mutate(era = era, variant = nm)))
wide <- TAB |> filter(bucket %in% c("2-4", "5-8", "9-12", "13-17", "1-17")) |> mutate(d = round(d, 4)) |>
  select(variant, era, bucket, d) |> pivot_wider(names_from = bucket, values_from = d)
cli::cli_h1("xEPA alone vs t3 (adopted): Δr by bucket and era")
print(wide |> arrange(era, factor(variant, names(RES))), n = Inf, width = 200)
cli::cli_h2("Weeks 2–4, all seasons, with 95% intervals")
print(TAB |> filter(bucket == "2-4", era == "all") |> mutate(across(where(is.double), \(x) round(x, 4))) |> select(variant, d, lo, hi, p), n = Inf)
write_parquet(TAB, file.path(PROJ_ROOT, "data", "processed", "mix_pieces_dev.parquet"))
cli::cli_alert_success("Wrote mix_pieces_dev.parquet")
