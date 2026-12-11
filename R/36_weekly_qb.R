# =============================================================================
# 36_weekly_qb.R
# Step 1 of the early-season plan (user, 2026-12-07): the per-game QB model in
# the week-by-week harness (DEV only; nothing from VAL/TEST/2026+).
#
# For a game in week w of season s, from that season's weeks < w only:
#   e        = dropback EPA − opponent's plain defensive FE (fit on weeks < w)
#   value(q) = (Σe of q's dropbacks + K·prior_q) / (n_q + K)
#              prior_q: QB year-over-year prior (18_qb_model.R, LOSO coefs);
#              unseen QBs get the draft-based rookie prior
#   baseline = mean of value(q) over the team's dropbacks (the QB mix the team
#              rating already reflects)
#   qbv      = (value(starter) − baseline) × league dropbacks per team-game
#   qbc      = starter ≠ the team's most-used QB so far
# K = 400 (the nested pick in 23_qb_game_model.R). Starter = QB on the team's
# first dropback of the game (known at kickoff in practice).
# Stage 2, per week bucket, LOSO over seasons: margin ~ ΔR + Δqbv + Δqbc + home,
# for each base (plain, wepa_adj, xepa).
# Output: data/processed/weekly_qb_dev.parquet
# =============================================================================

options(weekly_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "35_weekly_harness.R"))
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_qb_prior_swap.R"))
KQB <- 400
BASES_W <- c("plain", "wepa_adj", "xepa")

wk <- P |> distinct(game_id, week)
dbw <- dbx |> filter(season %in% H_SEASONS) |> inner_join(wk, by = "game_id") |>
  left_join(P |> distinct(game_id, posteam, defteam), by = c("game_id", "team" = "posteam"))
stopifnot(!anyNA(dbw$defteam))
prior_of <- function(qb, s) {
  p <- priors$prior[match(paste(qb, s), paste(priors$qb, priors$season))]
  ifelse(is.na(p) & !is.na(qb), rookie_prior(qb, rep(s, length(qb))), p)
}

rows <- list()
for (s in H_SEASONS) {
  wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
  for (w in wks) {
    R <- week_ratings(s, w); g <- gsched |> filter(season == s, week == w)
    d <- dbw |> filter(season == s, week < w) |> mutate(e = epa - coalesce(R$def_plain[defteam], 0))
    qv <- d |> group_by(qb) |> summarise(cs = sum(e), cn = n(), .groups = "drop") |>
      mutate(value = (cs + KQB * prior_of(qb, s)) / (cn + KQB))
    tm <- d |> left_join(qv |> select(qb, value), by = "qb") |> group_by(team) |>
      summarise(baseline = mean(value), primary = names(which.max(table(qb))), .groups = "drop")
    lg_dbpg <- nrow(d) / n_distinct(paste(d$game_id, d$team))
    side <- function(team) {
      st <- starters$qb[match(paste(g$game_id, team), paste(starters$game_id, starters$team))]
      v <- qv$value[match(st, qv$qb)]
      v <- ifelse(is.na(v) & !is.na(st), (KQB * prior_of(st, s)) / KQB, v)          # starter with no dropbacks yet
      b <- tm$baseline[match(team, tm$team)]; pr <- tm$primary[match(team, tm$team)]
      list(qbv = coalesce((v - b) * lg_dbpg, 0), qbc = as.numeric(is.na(st) | is.na(pr) | st != pr))
    }
    h <- side(g$home_team); a <- side(g$away_team)
    hi <- match(g$home_team, R$teams); ai <- match(g$away_team, R$teams)
    out <- g |> mutate(qbv = h$qbv - a$qbv, qbc = h$qbc - a$qbc)
    for (b in c(BASES_W, "srs")) out[[b]] <- R[[b]][hi] - R[[b]][ai]
    rows[[paste(s, w)]] <- out
  }
  cli::cli_alert_info("{s} done")
}
nf_s <- nf; sp_s <- spread
G <- bind_rows(rows) |> left_join(sp_s, by = "game_id") |> left_join(nf_s, by = "game_id") |> mutate(bucket = BUCKET(week))
stopifnot(!anyNA(G[c(BASES_W, "qbv", "qbc", "spread_line")]))
cli::cli_alert_info("QB changes: {round(mean(G$qbc != 0), 3)} of games have a starter differing from a team's most-used QB; sd(qbv) {round(sd(G$qbv), 2)} points")

# --- stage 2: LOSO per bucket ----------------------------------------------------------------------
fit_qb <- function(base) {
  X <- c(base, "qbv", "qbc"); pred <- numeric(nrow(G)); co <- list()
  for (bk in levels(G$bucket)) for (s in H_SEASONS) {
    tr <- which(G$bucket == bk & G$season != s); te <- which(G$bucket == bk & G$season == s)
    cf <- lm.fit(cbind(as.matrix(G[tr, X]), home = G$home[tr]), G$margin[tr])$coefficients
    pred[te] <- as.matrix(G[te, X]) %*% cf[X]
  }
  for (bk in levels(G$bucket)) { i <- G$bucket == bk
    co[[bk]] <- round(lm.fit(cbind(as.matrix(G[i, X]), home = G$home[i]), G$margin[i])$coefficients, 3) }
  list(pred = pred, coef = co)
}
F <- map(set_names(BASES_W), fit_qb)
for (b in BASES_W) G[[paste0(b, "_qb")]] <- F[[b]]$pred
cli::cli_h2("Stage-2 coefficients (all DEV, per bucket): rating, qbv, qbc, home")
walk(BASES_W, \(b) { cat(b, "\n"); print(do.call(rbind, F[[b]]$coef)) })

sc <- make_scorer(G)
tab <- bind_rows(map_dfr(c("xepa", "wepa_adj_qb", "xepa_qb", "plain_qb", "spread_line"), sc$summ),
                 sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"), sc$summ("xepa_qb", nf_seasons, "xepa_qb (2009-15)"),
                 sc$summ("spread_line", nf_seasons, "spread_line (2009-15)"))
pairs <- bind_rows(sc$pair("xepa_qb", "xepa"), sc$pair("xepa_qb", "wepa_adj_qb"), sc$pair("xepa_qb", "plain_qb"),
                   sc$pair("xepa_qb", "spread_line"), sc$pair("xepa_qb", "nfelo_live", nf_seasons) |> mutate(b = "nfelo_live (2009-15)"))
cli::cli_h1("Weekly harness + QB model, DEV (games {nrow(G)})")
print(sc$wide(tab), width = 200)
cli::cli_h2("Pairwise (Δr = a − b)")
print(pairs |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
write_parquet(G, file.path(PROJ_ROOT, "data", "processed", paste0("weekly_qb_dev", QB_TAG, ".parquet")))
cli::cli_alert_success("Wrote weekly_qb_dev.parquet")
