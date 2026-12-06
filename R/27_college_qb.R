# =============================================================================
# 27_college_qb.R
# Do college passing stats improve the rookie QB prior beyond draft position?
#
# Data: CFBD season passing stats (api.collegefootballdata.com, key in
# CFBD_API_KEY; raw pulls in data/external/cfbd/, gitignored). Coverage is
# effectively 2008+ (2004: 1 passer, 2006: 74, 2008: 293, 2010+: full FBS), so
# DEV draft classes 2009-2015 only.
#
# Matching: NFL QBs (nflverse players, draft/rookie year 2009-2015) to CFBD
# passers by normalized name, last college season < rookie season, college
# name used to break ties.
# College features (last college season, and career-weighted): attempts,
# adjusted yards/attempt ((yds + 20·TD − 45·INT)/att), completion %, TD%, INT%.
#
# Test (stage 1): rookie-season NFL EPA/dropback minus the draft-based prior
# (18_qb_model.R, LOSO), regressed on college features, weighted by dropbacks,
# leave-one-season-out. Second-season residuals reported too.
# Output: data/processed/college_qb_dev.parquet
# =============================================================================

options(hyp_team_lib = TRUE, hyp_qb_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "18_qb_model.R"))
stopifnot(H_SPLIT == "DEV")

norm <- function(x) x |> tolower() |> str_replace_all("[^a-z ]", "") |> str_remove_all("\\b(jr|sr|ii|iii|iv)\\b") |> str_squish()
cf <- list.files(file.path(PROJ_ROOT, "data", "external", "cfbd"), "^passing_\\d{4}\\.rds$", full.names = TRUE) |>
  map_dfr(readRDS) |> as_tibble() |>
  mutate(stat = as.numeric(stat)) |>
  select(season, playerId, player, team, conference, statType, stat) |>
  distinct(season, playerId, team, statType, .keep_all = TRUE) |>
  pivot_wider(names_from = statType, values_from = stat) |>
  filter(!is.na(ATT), ATT > 0) |>
  mutate(nm = norm(player))
cli::cli_alert_info("CFBD passer-seasons: {nrow(cf)} ({paste(range(cf$season), collapse = '-')})")

nflqb <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |>
  filter(position == "QB") |>
  transmute(qb = gsis_id, name = display_name, college_name, rookie = coalesce(rookie_season, draft_year),
            draft_pick, nm = norm(display_name)) |>
  filter(rookie >= 2009, rookie <= max(DEV_SEASONS))
cand <- nflqb |> inner_join(cf, by = "nm", relationship = "many-to-many") |> filter(season < rookie) |>
  mutate(col_match = str_detect(norm(team), fixed(norm(coalesce(college_name, "")))) | str_detect(norm(coalesce(college_name, "")), fixed(norm(team))))
# one CFBD player per NFL QB: prefer college-name match, then most attempts
pickid <- cand |> group_by(qb, playerId) |> summarise(cm = any(col_match), att = sum(ATT), .groups = "drop") |>
  group_by(qb) |> arrange(desc(cm), desc(att)) |> slice(1) |> ungroup()
col <- cand |> semi_join(pickid, by = c("qb", "playerId")) |>
  group_by(qb) |> arrange(season) |>
  summarise(last_season = last(season), rookie = first(rookie), n_col = n(),
            att_last = last(ATT), aya_last = (last(YDS) + 20 * last(TD) - 45 * last(INT)) / last(ATT),
            cmp_last = last(COMPLETIONS) / last(ATT), td_last = last(TD) / last(ATT), int_last = last(INT) / last(ATT),
            aya_car = (sum(YDS) + 20 * sum(TD) - 45 * sum(INT)) / sum(ATT), att_car = sum(ATT),
            gap = first(rookie) - last(season), .groups = "drop")
cli::cli_alert_info("NFL QBs with rookie year 2009-{max(DEV_SEASONS)}: {nrow(nflqb)}; matched to CFBD: {nrow(col)} (college-name match {sum(pickid$cm)}); last college season ≠ rookie−1: {sum(col$gap != 1)}")

# rookie and second-season NFL outcomes vs the draft-based prior
yr <- qm |> select(qb, season, n, y, lg) |> inner_join(priors, by = c("qb", "season")) |>
  mutate(resid = y - (prior - lg)) |>
  inner_join(nflqb |> select(qb, rookie, draft_pick, name), by = "qb") |>
  mutate(nfl_year = season - rookie + 1, draft_pick = coalesce(as.numeric(draft_pick), 260)) |> filter(nfl_year %in% 1:2, n >= 50) |>
  left_join(col, by = c("qb", "rookie"))
cli::cli_alert_info("Rookie/2nd-year QB-seasons with ≥50 dropbacks: {nrow(yr)}; with college stats: {sum(!is.na(yr$aya_last))}")
print(yr |> filter(nfl_year == 1) |> count(rookie, has_college = !is.na(aya_last)) |> pivot_wider(names_from = has_college, values_from = n, values_fill = 0))

FEATS <- list(aya_last = "aya_last", cmp_last = "cmp_last", aya_car = "aya_car",
              aya_cmp = c("aya_last", "cmp_last"), aya_cmp_int = c("aya_last", "cmp_last", "int_last"))
res <- map_dfr(1:2, function(yrn) {
  d <- yr |> filter(nfl_year == yrn, !is.na(aya_last)) |> mutate(across(c(aya_last, cmp_last, aya_car, int_last), \(x) (x - mean(x)) / sd(x)))
  map_dfr(names(FEATS), function(fn) {
    f <- reformulate(FEATS[[fn]], "resid")
    pr <- map_dbl(seq_len(nrow(d)), \(i) { tr <- d[d$season != d$season[i], ]; predict(lm(f, tr, weights = n), d[i, ]) })   # LOSO
    full <- summary(lm(f, d, weights = n))$coefficients
    w <- d$n
    tibble(nfl_year = yrn, feats = fn, n_qb = nrow(d), dropbacks = sum(w),
           r_loso = cov.wt(cbind(pr, d$resid), wt = w, cor = TRUE)$cor[1, 2],
           rmse_prior = sqrt(weighted.mean(d$resid^2, w)), rmse_with = sqrt(weighted.mean((d$resid - pr)^2, w)),
           coef = paste(rownames(full)[-1], round(full[-1, 1], 4), sep = "=", collapse = " "),
           t = paste(round(full[-1, 3], 2), collapse = " "))
  })
})
cli::cli_h2("Residual of NFL EPA/db vs draft-based prior, explained by college stats (LOSO by season)")
print(res |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 220)
cat("\nRaw correlations, rookie year (weighted): resid ~ ",
    paste(c("aya_last", "cmp_last", "aya_car", "int_last", "draft_pick"), map_dbl(c("aya_last", "cmp_last", "aya_car", "int_last", "draft_pick"), \(v) {
      d <- yr |> filter(nfl_year == 1, !is.na(aya_last)); round(cov.wt(cbind(d[[v]], d$resid), wt = d$n, cor = TRUE)$cor[1, 2], 3) }), sep = "=", collapse = " "), "\n")
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "college_qb_dev.parquet"))
write_parquet(col, file.path(PROJ_ROOT, "data", "processed", "college_qb_features_dev.parquet"))
cli::cli_alert_success("Wrote college_qb_dev.parquet, college_qb_features_dev.parquet")
