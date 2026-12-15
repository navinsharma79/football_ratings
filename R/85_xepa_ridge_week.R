# =============================================================================
# 85_xepa_ridge_week.R
# Ridge size by week for in-season xEPA (user, 2026-12-12; after R/83–84: xEPA
# trails weekly DVOA by ~0.03 in weeks 5–8, not explained by opponent
# adjustment or ST weighting).
# The weekly xEPA solve shrinks every team's offense and defense effect toward
# average with a ridge of RIDGE = 60 plays (about one game), fixed since R/35.
# With few games a team's coefficients are noisy, and the right amount of
# shrinkage may change with sample size; because the ridge acts per team, it
# also changes how teams with byes or fewer plays compare.
# Grid R ∈ {15, 30, 60, 120, 240, 480} plays. Variants:
#   r1   one ridge for all weeks, by LOSO (inner over the other seasons)
#   rb   ridge per week bucket (2–4, 5–8, 9–12, 13–17), by LOSO
# Scored: xEPA alone (weeks 2–17), the adopted blend refit with each variant,
# and on the weekly-DVOA games (R/83). DEV 2003–15, rest games out. xEPA only.
# Output: data/processed/xepa_ridge_week_dev.parquet (team-week ratings by ridge)
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
OUTF <- file.path(PROJ_ROOT, "data", "processed", "xepa_ridge_week_dev.parquet")
RG <- c(15, 30, 60, 120, 240, 480)
if (!file.exists(OUTF)) {
  TW <- map_dfr(sort(unique(G$season)), function(s) {
    sc <- as.character(s); b <- BETA[[sc]]
    wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
    out <- map_dfr(wks, function(w) { S <- week_S(s, w)
      map_dfr(RG, function(R) { M <- xepa_cols(S, sc, solver = \(S2, v, ww) fe_season(S2, v, ww, ridge = R))
        tibble(season = s, week = w, team = S$teams, R = R, x = as.vector(M[, names(b)] %*% b)) }) })
    cli::cli_alert_info("{s} done"); out })
  write_parquet(TW, OUTF)
}
TW <- read_parquet(OUTF)
k <- \(s, w, t) paste(s, w, t)
Gw <- G$week >= 2
XR <- map(RG, function(R) { d <- TW |> filter(R == !!R); v <- setNames(d$x, k(d$season, d$week, d$team))
  ifelse(Gw, v[k(G$season, G$week, G$home_team)] - v[k(G$season, G$week, G$away_team)], 0) }) |> set_names(RG)
d_chk <- max(abs((XR[["60"]] - G$xepa)[Gw])); cat(sprintf("max |ridge-60 − adopted weekly xEPA| = %.2e\n", d_chk)); stopifnot(d_chk < 1e-8)

cellr <- function(x, keep) { d <- G[keep & Gw, ]; xx <- x[keep & Gw]
  tibble(season = d$season, bucket = as.character(d$bucket), x = xx, m = d$margin) |> group_by(season, bucket) |>
    summarise(r = cor(x, m), .groups = "drop") }
CR <- imap_dfr(XR, \(x, R) cellr(x, TRUE) |> mutate(R = as.numeric(R)))
cli::cli_h2("xEPA alone: r by ridge and week bucket (mean over seasons)")
print(CR |> group_by(R, bucket) |> summarise(r = round(mean(r), 4), .groups = "drop") |> pivot_wider(names_from = bucket, values_from = r) |>
        select(R, `2-4`, `5-8`, `9-12`, `13-17`) |> mutate(all = round((`2-4` + `5-8` + `9-12` + `13-17`) / 4, 4)))
G$x_r1 <- 0; G$x_rb <- 0; p1 <- c(); pb <- list()
for (s in SEAS) { tr <- CR |> filter(season != s)
  R1 <- tr |> group_by(R) |> summarise(r = mean(r)) |> slice_max(r, n = 1, with_ties = FALSE) |> pull(R); p1 <- c(p1, R1)
  Rb <- tr |> group_by(bucket, R) |> summarise(r = mean(r), .groups = "drop") |> group_by(bucket) |> slice_max(r, n = 1, with_ties = FALSE)
  pb[[as.character(s)]] <- setNames(Rb$R, Rb$bucket)
  te <- G$season == s; G$x_r1[te] <- XR[[as.character(R1)]][te]
  for (bk in Rb$bucket) { i <- te & as.character(G$bucket) == bk; G$x_rb[i] <- XR[[as.character(Rb$R[Rb$bucket == bk])]][i] } }
cat("One ridge, picked per held-out season:", paste(p1, collapse = " "), "\n")
cli::cli_h2("Ridge per bucket, picked per held-out season")
print(bind_rows(pb, .id = "season"), n = Inf)

A <- stageA(c("p_xepa", "p2_tot", "qbp")); pre <- A$pred
blend_with <- function(xcol) {
  X_of <- function(K) { h <- K / (K + G$n); cbind(pre = pre, pre_h = pre * h, xepa = G[[xcol]], xepa_h = G[[xcol]] * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
  pred <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & G$season != i; b <- G$season == i; cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) })
    X <- X_of(FADE_KS[which.max(inner)]); cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; kk <- colnames(X) != "home"
    pred[!tr] <- X[!tr, kk] %*% cf[kk] }
  pred }
G$blend <- blend_with("xepa"); stopifnot(max(abs(G$blend - stageB_smooth(pre))) < 1e-9)
G$blend_r1 <- blend_with("x_r1"); G$blend_rb <- blend_with("x_rb")
for (R in c(15, 240)) { G[[paste0("x_", R)]] <- XR[[as.character(R)]]; G[[paste0("blend_", R)]] <- blend_with(paste0("x_", R)) }
sc <- make_scorer(G, all_label = "1-17")
XM <- c("xepa", "x_r1", "x_rb", "x_15", "x_240"); BM <- c("blend", "blend_r1", "blend_rb", "blend_15", "blend_240")
cli::cli_h2("DEV 2003–15, rest games out (x_ = in-season xEPA alone, weeks 2+)")
print(sc$wide(bind_rows(map_dfr(XM, sc$summ), map_dfr(BM, sc$summ), sc$summ("spread_line"))), width = 200)
print(bind_rows(map(XM[-1], \(m) sc$pair(m, "xepa")), map(BM[-1], \(m) sc$pair(m, "blend"))) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("2009–15 vs nfelo")
print(sc$wide(bind_rows(map_dfr(BM, \(m) sc$summ(m, nf_seasons, m)), sc$summ("nfelo_live", nf_seasons, "nfelo"))), width = 200)

dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
dvk <- setNames(dv$total_dvoa, k(dv$season, dv$through_week, dv$team))
D <- G |> mutate(dvoa = dvk[k(season, week - 1, home_team)] - dvk[k(season, week - 1, away_team)], wepa = wepa_adj) |> filter(!is.na(dvoa))
sd2 <- make_scorer(D, all_label = "2-17")
for (lab in c("2009–15", "2003–15")) { keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Weekly-DVOA games, {lab}")
  print(sd2$wide(map_dfr(c("dvoa", "wepa", XM), \(m) sd2$summ(m, keep, m))), width = 200)
  print(bind_rows(map(XM, \(m) sd2$pair(m, "dvoa", keep))) |> filter(bucket %in% c("5-8", "2-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200) }
