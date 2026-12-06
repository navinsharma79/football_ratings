# =============================================================================
# 18_qb_model.R
# Multi-season QB value model with an aging curve and a draft-based rookie
# prior, used as the shrinkage prior inside the in-season QB adjustment.
#
# 1. QB-season table (DEV): dropbacks, EPA/dropback, CPOE, age (Dec 1),
#    years since first season seen, draft pick (nflverse players).
# 2. Year-over-year model: EPA/db in season s ~ decayed prior EPA/db
#    (reliability-weighted), prior CPOE, age, age², log draft pick, rookie flag.
#    WLS weighted by dropbacks. Coefficients are fit leave-one-season-out: the
#    prior for season s never uses season s outcomes.
# 3. In-season value = (EPA in train dropbacks + k·prior) / (train dropbacks + k),
#    QB delta = (value of target-game starters − dropback-weighted value in
#    train) × dropbacks per game; k chosen per held-out season (nested).
#
# College stats for the rookie prior are not included (no keyless public source
# for 2001-2015 college PBP); draft pick carries the rookie prior.
#
# options(hyp_qb_lib = TRUE) before sourcing: model and helpers only.
# Outputs: data/processed/qb_model_dev.rds (season table, coefficients, priors),
#          data/processed/hyp_qb_results.parquet
# =============================================================================

options(hyp_team_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "14_hyp_team.R"))
ratings_named <- function(rl) map(rl, \(x) setNames(x$rating, x$teams))

pl <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |>
  transmute(qb = gsis_id, birth = as.Date(birth_date), draft_pick, draft_year, rookie_season)

# QB dropbacks from pbp_clean for all seasons up to the last evaluated season
# (history for priors; never beyond the split being evaluated, so never TEST)
dbx <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
  filter(game_type == "REG", season <= !!max(H_SEASONS), qb_dropback == 1) |>
  select(season, game_id, play_id, team = posteam, passer_player_id, rusher_player_id, epa, cpoe) |>
  collect() |>
  filter(!is.na(epa), !is.na(team)) |>
  mutate(qb = coalesce(passer_player_id, rusher_player_id)) |> filter(!is.na(qb)) |>
  select(season, game_id, play_id, team, qb, epa, cpoe)

qs <- dbx |> group_by(qb, season) |>
  summarise(n = n(), s_epa = sum(epa), cpoe = mean(cpoe, na.rm = TRUE), n_cp = sum(!is.na(cpoe)), .groups = "drop") |>
  left_join(pl, by = "qb") |>
  mutate(age = as.numeric(as.Date(sprintf("%d-12-01", season)) - birth) / 365.25,
         pick = coalesce(as.numeric(draft_pick), 260), lpick = log(pick))

DECAY <- 0.75; KREL <- 300
prior_feats <- function(qs) {
  qs |> select(qb, cur = season) |>
    inner_join(qs |> select(qb, season, n, s_epa, cpoe, n_cp), by = "qb", relationship = "many-to-many") |>
    filter(season < cur) |>
    mutate(w = DECAY^(cur - season - 1)) |>
    group_by(qb, season = cur) |>
    summarise(pn = sum(w * n), pe = sum(w * s_epa) / sum(w * n),
              pcp = ifelse(sum(w * n_cp) > 0, sum(w * coalesce(cpoe, 0) * n_cp) / sum(w * n_cp), NA),
              yrs = n(), .groups = "drop")
}
lg <- dbx |> group_by(season) |> summarise(lg = mean(epa))
qm <- qs |> left_join(prior_feats(qs), by = c("qb", "season")) |> left_join(lg, by = "season") |>
  mutate(rel = coalesce(pn, 0) / (coalesce(pn, 0) + KREL),
         x_pe = rel * (coalesce(pe, 0) - lg),           # reliability-weighted prior, vs league
         x_rel = rel,
         x_cp = coalesce(pcp, 0) / 100 * rel,
         age_c = coalesce(age, 28) - 28, x_age = age_c, x_age2 = age_c^2,
         x_lpick = lpick, x_rookie = as.numeric(is.na(pn)),
         y = s_epa / n - lg)
XCOLS <- c("x_pe", "x_rel", "x_cp", "x_age", "x_age2", "x_lpick", "x_rookie")

fit_qb <- function(d) lm(reformulate(XCOLS, "y"), data = d, weights = n)
fit_rows <- qm |> filter(season >= 2002, season %in% DEV_SEASONS, n >= 50)   # always DEV
coefs_all <- coef(fit_qb(fit_rows))
cli::cli_h2("QB year-over-year model (all DEV, for reporting)")
print(round(coefs_all, 4))
yoy <- fit_rows |> mutate(pred = predict(fit_qb(fit_rows), fit_rows))
cli::cli_alert_info("Weighted r(pred, EPA/db): {round(cov.wt(cbind(yoy$pred, yoy$y), wt = yoy$n, cor = TRUE)$cor[1, 2], 3)}; prior-EPA-only r: {round(with(yoy |> filter(!is.na(pe)), cov.wt(cbind(pe, y), wt = n, cor = TRUE)$cor[1, 2]), 3)}")
age_curve <- tibble(age = 22:40) |> mutate(effect = coefs_all["x_age"] * (age - 28) + coefs_all["x_age2"] * (age - 28)^2)
cli::cli_alert_info("Aging curve (EPA/db vs age 28): {paste(age_curve$age[seq(1, 19, 3)], round(age_curve$effect[seq(1, 19, 3)], 3), sep = ':', collapse = '  ')}")

# LOSO priors: for season s, coefficients from QB-seasons not in s
# (VAL: coefficients from all DEV QB-seasons, frozen)
priors <- map_dfr(H_SEASONS, function(s) {
  m <- fit_qb(fit_rows |> filter(season != s))
  qm |> filter(season == s) |> transmute(qb, season, prior = predict(m, pick(everything())) + lg)
})
# unseen QBs in target games (no dropbacks yet this season): rookie-style prior from draft
rookie_prior <- function(qb, season) {
  d <- tibble(qb = qb, season = season) |> left_join(pl, by = "qb") |>
    left_join(lg, by = "season") |>
    mutate(age = as.numeric(as.Date(sprintf("%d-12-01", season)) - birth) / 365.25,
           x_pe = 0, x_rel = 0, x_cp = 0, age_c = coalesce(age, 26) - 28, x_age = age_c, x_age2 = age_c^2,
           x_lpick = log(coalesce(as.numeric(draft_pick), 260)), x_rookie = 1)
  as.vector(as.matrix(cbind(1, d[, XCOLS])) %*% coefs_all) + d$lg
}

qb_features_model <- function(v, k) {
  tg <- train_games(v)
  cur <- dbx |> filter(game_id %in% tg) |> group_by(season, qb) |> summarise(cs = sum(epa), cn = n(), .groups = "drop")
  val <- cur |> full_join(priors, by = c("qb", "season")) |>
    mutate(across(c(cs, cn), \(x) coalesce(x, 0)), value = (cs + k * prior) / (cn + k))
  tr <- dbx |> filter(game_id %in% tg) |>
    left_join(val |> select(season, qb, value), by = c("season", "qb")) |>
    group_by(season, team) |> summarise(train_val = mean(value, na.rm = TRUE), dbpg = n() / n_distinct(game_id), .groups = "drop")
  VIEW[[v]]$tgt |> left_join(starters, by = c("season", "game_id", "team")) |>
    left_join(val |> select(season, qb, value), by = c("season", "qb")) |>
    mutate(value = ifelse(is.na(value), rookie_prior(qb, season), value)) |>
    group_by(season, team) |> summarise(tgt_val = mean(value, na.rm = TRUE), .groups = "drop") |>
    inner_join(tr, by = c("season", "team")) |>
    transmute(season, team, qb_delta_m = (tgt_val - train_val) * dbpg)
}

if (!isTRUE(getOption("hyp_qb_lib"))) {
K_GRID <- c(200, 800, 1600, 3200, 6400, 1e6)   # 1e6 ≈ prior only
res <- list()
for (bn in names(BASES)) {
  rb <- list(A = ratings_named(rate(H, BASES[[bn]], "A")), B = ratings_named(rate(H, BASES[[bn]], "B")))
  f1 <- list(A = team_features("A", rb$A), B = team_features("B", rb$B))
  nested <- function(view, extra) {
    preds <- map(K_GRID, function(k) {
      f <- qb_features_model(view, k) |> left_join(f1[[view]] |> select(season, team, qb_change, opp_target), by = c("season", "team"))
      loso_combine(rb[[view]], f, c("qb_delta_m", extra), view)
    })
    rmat <- map(preds, \(p) map2_dbl(p, H[[view]][names(p)], \(x, S) cor(x[S$ok], S$y[S$ok]))) |> do.call(what = rbind)
    ss <- names(rb[[view]])
    pick <- map_int(ss, \(s) which.max(rowMeans(rmat[, setdiff(ss, s), drop = FALSE])))
    list(r = map2(ss, pick, \(s, i) preds[[i]][[s]]) |> set_names(ss), k = K_GRID[as.integer(names(which.max(table(pick))))])
  }
  for (spec in list(c(), "qb_change", "opp_target", c("qb_change", "opp_target"))) {
    nA <- nested("A", spec); nB <- nested("B", spec)
    id <- paste(c("qb_model", spec), collapse = "+")
    res[[paste(id, bn)]] <- compare(H, nA$r, nB$r, map(rb$A, unname), map(rb$B, unname)) |>
      mutate(id = id, base = bn, coefs = paste0("modal k=", nA$k), .before = 1)
  }
  # reference: qb_change + opp_target without the model
  cA <- loso_combine(rb$A, f1$A, c("qb_change", "opp_target"), "A"); cB <- loso_combine(rb$B, f1$B, c("qb_change", "opp_target"), "B")
  res[[paste("qb_change+opp_target", bn)]] <- compare(H, cA, cB, map(rb$A, unname), map(rb$B, unname)) |>
    mutate(id = "qb_change+opp_target", base = bn, coefs = "", .before = 1)
}
res <- bind_rows(res)
print(res |> select(id, base, rA, dA, dA_lo, dA_hi, dA_h1, dA_h2, dB, coefs) |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 220)
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "hyp_qb_results.parquet"))
saveRDS(list(qs = qm, coefs = coefs_all, age_curve = age_curve, priors = priors),
        file.path(PROJ_ROOT, "data", "processed", "qb_model_dev.rds"))
cli::cli_alert_success("Wrote hyp_qb_results.parquet and qb_model_dev.rds")
}
