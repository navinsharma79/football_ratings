# =============================================================================
# 37_weekly_prior.R
# Step 2 of the early-season plan (user, 2026-12-07): a preseason prior that
# fades as games come in, and week 1 scored (DEV only; nothing from VAL/TEST/
# 2026+).
#
# Prior for team t in season s (known before week 1):
#   prior  = t's full-season rating in s−1, same base (plain / wepa_adj /
#            xepa / srs). For xepa the s−1 columns are combined with the
#            LOSO weights that exclude season s.
#   qbp    = (preseason value of this game's starter − t's QB baseline in
#            s−1) × league dropbacks per team-game. Preseason value = the QB
#            year-over-year prior for s (18_qb_model.R) or the rookie prior;
#            s−1 baseline = mean value over t's s−1 dropbacks (opp-adjusted
#            EPA shrunk to the s−1 prior with K = 400).
# Prediction, per week bucket (1, 2–4, 5–8, 9–12, 13–17), LOSO over seasons:
#   margin ~ ΔR_w + Δprior + Δqbp + Δqbv + Δqbc + home
# R_w, qbv, qbc as in 36_weekly_qb.R (0 in week 1). The fitted weights on
# prior vs R_w are the fade. 2001 has no prior season in DEV, so everything
# here is scored on 2002–2015 (the no-prior model refit on the same seasons).
# Roster turnover and draft capital are not in yet.
# Output: data/processed/weekly_prior_dev.parquet
# =============================================================================

options(weekly_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "35_weekly_harness.R"))
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_qb_prior_swap.R"))
KQB <- 400
BASES_W <- c("plain", "wepa_adj", "xepa", "srs")
SEAS <- H_SEASONS[H_SEASONS >= 2002]

G2 <- read_parquet(file.path(PROJ_ROOT, "data", "processed", paste0("weekly_qb_dev", QB_TAG, ".parquet"))) |> filter(season %in% SEAS)
wk <- P |> distinct(game_id, week)
dbw <- dbx |> filter(season %in% H_SEASONS) |> inner_join(wk, by = "game_id") |>
  left_join(P |> distinct(game_id, posteam, defteam), by = c("game_id", "team" = "posteam"))
prior_of <- function(qb, s) {
  p <- priors$prior[match(paste(qb, s), paste(priors$qb, priors$season))]
  ifelse(is.na(p) & !is.na(qb), rookie_prior(qb, rep(s, length(qb))), p)
}

# --- end-of-season ratings and QB baselines for s − 1 ---------------------------------------------------
PRI <- map_dfr(SEAS, function(s) {
  R <- week_ratings(s - 1, 99, bs = s)
  d <- dbw |> filter(season == s - 1) |> mutate(e = epa - coalesce(R$def_plain[defteam], 0))
  qv <- d |> group_by(qb) |> summarise(cs = sum(e), cn = n(), .groups = "drop") |>
    mutate(value = (cs + KQB * prior_of(qb, s - 1)) / (cn + KQB))
  base <- d |> left_join(qv |> select(qb, value), by = "qb") |> group_by(team) |> summarise(qb_base = mean(value))
  out <- tibble(season = s, team = R$teams, lg_dbpg = nrow(d) / n_distinct(paste(d$game_id, d$team)))
  for (b in BASES_W) out[[paste0("p_", b)]] <- R[[b]]
  out |> left_join(base, by = "team")
})

# --- game rows: week 1 + weeks 2–17 ------------------------------------------------------------------
w1 <- gsched |> filter(season %in% SEAS, week == 1) |> left_join(spread, by = "game_id") |> left_join(nf, by = "game_id") |>
  mutate(qbv = 0, qbc = 0, plain = 0, wepa_adj = 0, xepa = 0, srs = 0)
G <- bind_rows(w1, G2 |> select(any_of(names(w1)))) |>
  mutate(bucket = factor(cut(week, c(0, 1, 4, 8, 12, 17), labels = c("1", "2-4", "5-8", "9-12", "13-17"))))
side <- function(team, game_id, season) {
  x <- tibble(season, team) |> left_join(PRI, by = c("season", "team"))
  st <- starters$qb[match(paste(game_id, team), paste(starters$game_id, starters$team))]
  x$qbp <- coalesce((prior_of(st, season) - x$qb_base) * x$lg_dbpg, 0)
  x |> mutate(across(starts_with("p_"), \(v) coalesce(v, 0)))      # expansion team (HOU 2002): average
}
h <- side(G$home_team, G$game_id, G$season); a <- side(G$away_team, G$game_id, G$season)
for (b in BASES_W) G[[paste0("p_", b)]] <- h[[paste0("p_", b)]] - a[[paste0("p_", b)]]
G$qbp <- h$qbp - a$qbp
stopifnot(!anyNA(G[c("qbp", paste0("p_", BASES_W), BASES_W)]), !anyNA(G$spread_line))
cli::cli_alert_info("Games {nrow(G)} (week 1: {sum(G$week == 1)}); sd(qbp) {round(sd(G$qbp), 2)} points")

# --- stage 2: LOSO per bucket ----------------------------------------------------------------------
fit_loso <- function(X) {
  pred <- numeric(nrow(G)); co <- list()
  for (bk in levels(G$bucket)) {
    Xb <- if (bk == "1") setdiff(X, c(BASES_W, "qbv", "qbc")) else X
    for (s in SEAS) {
      tr <- which(G$bucket == bk & G$season != s); te <- which(G$bucket == bk & G$season == s)
      if (!length(Xb)) { pred[te] <- 0; next }
      cf <- lm.fit(cbind(as.matrix(G[tr, Xb]), home = G$home[tr]), G$margin[tr])$coefficients
      pred[te] <- as.matrix(G[te, Xb, drop = FALSE]) %*% cf[Xb]
    }
    i <- G$bucket == bk
    if (length(Xb)) co[[bk]] <- round(lm.fit(cbind(as.matrix(G[i, Xb]), home = G$home[i]), G$margin[i])$coefficients, 3)
  }
  list(pred = pred, coef = co)
}
SPECS <- c(map(set_names(BASES_W), \(b) c(b, "qbv", "qbc")) |> set_names(paste0(BASES_W, "_qb")),
           map(set_names(BASES_W), \(b) c(b, "qbv", "qbc", paste0("p_", b), "qbp")) |> set_names(paste0(BASES_W, "_full")),
           list(xepa_prior_noqbp = c("xepa", "qbv", "qbc", "p_xepa")))
F <- map(SPECS, fit_loso)
for (n in names(F)) G[[n]] <- F[[n]]$pred
cli::cli_h2("Stage-2 coefficients, xepa_full (all 2002-15, per bucket)")
print(bind_rows(map(F$xepa_full$coef, \(x) as_tibble(as.list(x))), .id = "bucket"))
cat("Prior's share of the rating signal (sd of prior term / sd of prior + in-season terms), xepa_full:\n")
for (bk in levels(G$bucket)) { i <- G$bucket == bk; cf <- F$xepa_full$coef[[bk]]
  pt <- G$p_xepa[i] * cf["p_xepa"]; it <- if (bk == "1") 0 else G$xepa[i] * cf["xepa"]
  cat(sprintf("  %-5s %.2f\n", bk, sd(pt) / (sd(pt) + sd(it)))) }

sc <- make_scorer(G, all_label = "1-17")
M <- c("xepa_qb", "xepa_full", "wepa_adj_full", "plain_full", "srs_full", "spread_line")
tab <- bind_rows(map_dfr(M, sc$summ), sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"),
                 sc$summ("xepa_full", nf_seasons, "xepa_full (2009-15)"), sc$summ("spread_line", nf_seasons, "spread_line (2009-15)"))
pairs <- bind_rows(sc$pair("xepa_full", "xepa_qb"), sc$pair("xepa_full", "xepa_prior_noqbp"), sc$pair("xepa_full", "wepa_adj_full"),
                   sc$pair("xepa_full", "srs_full"), sc$pair("xepa_full", "spread_line"),
                   sc$pair("xepa_full", "nfelo_live", nf_seasons) |> mutate(b = "nfelo_live (2009-15)"))
cli::cli_h1("Weekly harness + QB + preseason prior, DEV 2002-15 (games {nrow(G)}, weeks 1-17)")
print(sc$wide(tab), width = 200)
cli::cli_h2("Pairwise (Δr = a − b)")
print(pairs |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
write_parquet(G, file.path(PROJ_ROOT, "data", "processed", paste0("weekly_prior_dev", QB_TAG, ".parquet")))
cli::cli_alert_success("Wrote weekly_prior_dev.parquet")
