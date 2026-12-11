# =============================================================================
# 70_qb_prior_lowhist.R
# QB model, step 4 (user, 2026-12-11): a separate prior for QBs with little
# NFL history. Test only; nothing adopted.
#
# Why: R/69 showed the V3 prior (R/67) projects regular starters better
# (week 1 +0.020) but rates backups closer to average than they play when they
# start, costing −0.011 in starter-change games in weeks 5–8. V3 is fit on
# QB-seasons with ≥ 50 dropbacks weighted by dropbacks (dominated by starters),
# on all of a QB's dropbacks. A backup's few career dropbacks come from garbage
# time and spot duty; what the prior is used for is how he plays when he starts.
#
# Low-history model: QB-seasons whose career dropbacks before s (in the data,
# from 2001) are below L. Target = his opponent-adjusted EPA/db in the games
# he started that season (starter = the team's first dropback), weighted by
# those dropbacks; rows with ≥ 20. Same features as V3 (decayed opp-adjusted
# history × reliability, reliability, CPOE, age, age², log draft pick, rookie);
# decay/KREL picked by inner LOSO, coefficients LOSO.
# QBs at or above L keep V3. L ∈ {500, 1500}.
# Data starts 2001, so career is truncated early (a veteran backup in 2002–03
# can count as low-history); his history features are truncated the same way.
# Diagnostic: residuals in starts by low-history QBs, for the R/18, V3 and
# low-history priors (all LOSO).
# Outputs: data/processed/qb_prior_lh{L}_all_dev.parquet (prior level, every
#          QB-season), qb_prior_lowhist_dev.parquet (start rows, predictions)
# =============================================================================

options(qb_prior_v2_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "67_qb_prior_v2.R"))
LS <- c(500, 1500)

st <- db |> arrange(game_id, play_id) |> group_by(game_id, team) |> slice(1) |> ungroup() |> select(game_id, team, starter = qb)
starts <- db |> inner_join(st, by = c("game_id", "team")) |> filter(qb == starter) |>
  group_by(qb, season) |> summarise(n_st = n(), y_st = mean(adj), g_st = n_distinct(game_id), .groups = "drop")
career <- qs |> arrange(qb, season) |> group_by(qb) |> mutate(car = cumsum(n) - n) |> ungroup() |> select(qb, season, car)
X <- SPECS$V2
dsg <- function(decay, krel) design(decay, krel, min_n = 1) |> left_join(career, by = c("qb", "season")) |> left_join(starts, by = c("qb", "season"))
GRID <- expand_grid(decay = DECAYS, krel = KRELS); DG <- map2(GRID$decay, GRID$krel, dsg)
wfit_w <- function(d) lm.wfit(cbind(1, as.matrix(d[, X])), d$y_st, d$n_st)$coefficients
wmse_w <- function(d, cf) sum(d$n_st * (d$y_st - wpred(d, X, cf))^2) / sum(d$n_st)

low_prior <- function(L) {                             # LOSO low-history prior for every QB-season with car < L
  A <- DG[[1]] |> select(qb, season, car); pa <- rep(NA_real_, nrow(A)); pick <- character(0)
  for (s in SEAS) {
    inner <- map_dbl(DG, function(d) { f <- d |> filter(season != s, car < L, coalesce(n_st, 0L) >= 20)
      mean(map_dbl(setdiff(SEAS, s), \(i) wmse_w(f[f$season == i, ], wfit_w(f[f$season != i, ])))) })
    j <- which.min(inner); d <- DG[[j]]
    cf <- wfit_w(d |> filter(season != s, car < L, coalesce(n_st, 0L) >= 20))
    ia <- d$season == s & d$car < L; pa[A$season == s & A$car < L] <- wpred(d[ia, ], X, cf)
    pick <- c(pick, paste(GRID$decay[j], GRID$krel[j], sep = "/"))
  }
  list(p = A |> mutate(p = pa), pick = table(pick))
}

V3 <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "qb_prior_v3_all_dev.parquet")) |> rename(v3 = prior)
R18 <- readRDS(file.path(PROJ_ROOT, "data", "processed", "qb_model_dev.rds"))$priors |> rename(r18 = prior)
base <- DG[[1]] |> select(qb, season, car, n_st, y_st, x_rookie) |> left_join(lgs |> select(season, lg), by = "season") |>
  left_join(V3, by = c("qb", "season")) |> left_join(R18, by = c("qb", "season"))
out <- list()
for (L in LS) {
  lp <- low_prior(L)
  cat(sprintf("L = %d: decay/KREL picks %s\n", L, paste(names(lp$pick), lp$pick, sep = "×", collapse = " ")))
  base[[paste0("lh", L)]] <- lp$p$p + base$lg                      # level, like the other priors
  prior <- ifelse(base$car < L, base[[paste0("lh", L)]], base$v3)
  write_parquet(base |> transmute(qb, season, prior = prior), file.path(PROJ_ROOT, "data", "processed", sprintf("qb_prior_lh%d_all_dev.parquet", L)))
  dfull <- DG[[which(GRID$decay == 0.55 & GRID$krel == 500)]] |> filter(car < L, coalesce(n_st, 0L) >= 20)
  cat(sprintf("  coefficients (all seasons, 0.55/500): %s\n", paste(names(wfit_w(dfull)), round(wfit_w(dfull), 4), collapse = " ")))
}

# --- diagnostic: start rows by low-history QBs ----------------------------------------------------------------------
cli::cli_h2("Starts by low-history QBs (≥ 20 start dropbacks): prior − actual, opp-adjusted EPA/db, LOSO")
for (L in LS) {
  r <- base |> filter(car < L, coalesce(n_st, 0L) >= 20, !is.na(r18)) |>
    mutate(across(c(r18, v3, starts_with("lh")), \(x) x - lg))
  cat(sprintf("\nL = %d: %d QB-seasons (%d rookies), %d start dropbacks; actual mean %.4f\n", L, nrow(r), sum(r$x_rookie), sum(r$n_st),
              weighted.mean(r$y_st, r$n_st)))
  print(map_dfr(c("r18", "v3", paste0("lh", L)), \(p) tibble(prior = p, bias = weighted.mean(r[[p]] - r$y_st, r$n_st),
    mse_x1000 = 1000 * sum(r$n_st * (r$y_st - r[[p]])^2) / sum(r$n_st),
    r = cov.wt(cbind(r[[p]], r$y_st), wt = r$n_st, cor = TRUE)$cor[1, 2])) |> mutate(across(where(is.double), \(x) round(x, 4))))
}
write_parquet(base, file.path(PROJ_ROOT, "data", "processed", "qb_prior_lowhist_dev.parquet"))
