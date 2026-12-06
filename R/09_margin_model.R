# =============================================================================
# 09_margin_model.R
# Step 3: convert components to a single point-margin rating with fitted weights.
#
# Target: holdout point margin per game (each team's last HOLDOUT_GAMES games).
# Features (train games only, all in EPA per game units):
#   Offense, 6 cells (opponent-adjusted, two-way FE on masked EPA):
#     pass/rush × field early (1st-2nd) / field late (3rd-4th) / red zone
#   Defense, same 6 cells on "regular" plays, plus two wEPA-style parts:
#     d_int  — interception plays
#     d_3rd  — 3rd-down plays where the offense gained EPA (non-INT)
#   Special teams (raw, per game): own FG, opponent FG, all other ST plays
# EPA splits exactly into these parts, and FE are linear in the outcome, so
# part FEs sum to the side's total FE. Fitting a coefficient per part is the
# same as fitting a multiplier per part.
#
# Model: margin ~ b_off·off_tot + b_def·def_tot + b_st·st_tot + Σ δ_k·part_k
#   totals unpenalized; part deviations δ_k ridge-penalized (λ), i.e. each
#   part's multiplier is pulled toward its side's. Season-centered, no intercept.
#
# Evaluation on DEV: leave-one-season-out (fit 14 seasons, predict the 15th),
# within-season r averaged over seasons; λ and the model are chosen on DEV only.
# Paired stratified bootstrap of CV predictions gives CIs on deltas.
# VAL (2016-2020) runs only with RUN_VAL=1: the DEV-chosen model refit on all
# DEV, scored once against the benchmarks.
#
# Inputs:  data/processed/pbp_clean.parquet, data/raw/schedules.parquet
# Outputs: data/processed/margin_model_dev.parquet (CV scores)
# =============================================================================

library(tidyverse)
library(arrow)
library(fixest)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
setwd(PROJ_ROOT)
PROC_DIR <- file.path(PROJ_ROOT, "data", "processed")

source(file.path(PROJ_ROOT, "R", "_split.R"))
source(file.path(PROJ_ROOT, "R", "_wepa.R"))

RUN_VAL     <- Sys.getenv("RUN_VAL") == "1"
N_BOOT      <- 2000L
RZ_YARDLINE <- 20L
LAMBDAS     <- 10^seq(0, 5, by = 0.5)

LOAD_SEASONS <- if (RUN_VAL) c(DEV_SEASONS, VAL_SEASONS) else DEV_SEASONS

# =============================================================================
# Load
# =============================================================================

cli::cli_h1("Loading seasons {min(LOAD_SEASONS)}-{max(LOAD_SEASONS)}")

pbp <- arrow::open_dataset(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% LOAD_SEASONS) |>
  select(all_of(unique(c(WEPA_PBP_COLS, "game_date", "posteam_type", "phase", "epa_valid")))) |>
  collect() |>
  filter(!is.na(epa), !is.na(posteam), !is.na(defteam)) |>
  mutate(is_home = as.integer(posteam_type == "home"))

schedules <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% LOAD_SEASONS)

split_labels   <- label_games(schedules, pbp |> distinct(game_id, game_date))
team_games     <- split_labels$team_games
train_game_ids <- split_labels$train_game_ids

train <- pbp |> filter(game_id %in% train_game_ids)

# =============================================================================
# Features
# =============================================================================

cli::cli_h1("Building features")

OFF_CELLS <- c("pass_fe", "pass_fl", "pass_rz", "rush_fe", "rush_fl", "rush_rz")
DEF_PARTS <- c(paste0("d_", OFF_CELLS), "d_int", "d_3rd")
ST_PARTS  <- c("st_fg_own", "st_fg_opp", "st_other")

scrim <- train |>
  filter(epa_valid, phase %in% c("pass", "rush"), !is.na(down), !is.na(yardline_100)) |>
  mutate(
    cell = paste0(phase, "_",
                  case_when(yardline_100 <= RZ_YARDLINE ~ "rz",
                            down <= 2                   ~ "fe",
                            TRUE                        ~ "fl")),
    is_int = coalesce(interception, 0) == 1,
    is_3rd = !is_int & down == 3 & epa > 0,
    dpart  = case_when(is_int ~ "d_int", is_3rd ~ "d_3rd", TRUE ~ paste0("d_", cell))
  )

for (c in OFF_CELLS) scrim[[paste0("y_", c)]] <- scrim$epa * (scrim$cell == c)
for (p in DEF_PARTS) scrim[[paste0("y_", p)]] <- scrim$epa * (scrim$dpart == p)

n_train_games <- team_games |>
  filter(game_id %in% train_game_ids) |>
  count(season, team, name = "n_g")

scrim_features <- map_dfr(sort(unique(scrim$season)), function(szn) {
  d   <- scrim |> filter(season == szn)
  ppg <- nrow(d) / (2 * n_distinct(d$game_id))   # scrimmage plays per team-game
  lhs <- paste0("y_", c(OFF_CELLS, DEF_PARTS))
  mod <- feols(.[lhs] ~ is_home | posteam + defteam, data = d, warn = FALSE, notes = FALSE)

  cols <- map(seq_along(lhs), function(k) {
    fe <- fixef(mod[[k]], notes = FALSE)
    nm <- sub("^y_", "", lhs[k])
    if (nm %in% OFF_CELLS) {
      v <- fe$posteam - mean(fe$posteam)
    } else {
      v <- -(fe$defteam - mean(fe$defteam))
    }
    tibble(team = names(v), !!nm := unname(v) * ppg)
  })
  reduce(cols, full_join, by = "team") |> mutate(season = szn)
})

st <- train |> filter(phase == "special_teams")
st_features <- bind_rows(
  st |> transmute(season, team = posteam, part = if_else(play_type == "field_goal", "st_fg_own", "st_other"), v =  epa),
  st |> transmute(season, team = defteam, part = if_else(play_type == "field_goal", "st_fg_opp", "st_other"), v = -epa)
) |>
  group_by(season, team, part) |>
  summarise(v = sum(v), .groups = "drop") |>
  pivot_wider(names_from = part, values_from = v, values_fill = 0) |>
  left_join(n_train_games, by = c("season", "team")) |>
  mutate(across(all_of(ST_PARTS), \(x) x / n_g)) |>
  select(-n_g)

margins <- team_games |>
  group_by(season, team) |>
  summarise(
    train_margin = mean(margin[game_id %in% train_game_ids]),
    ho_margin    = mean(margin[is_holdout]),
    .groups = "drop"
  )

pbp_w <- add_wepa_factors(pbp)
wepa  <- wepa_team_net(pbp_w, train_game_ids, team_games)

# Hybrid: wEPA play weights (fixed, nfelo all-time) + our opponent adjustment.
# All plays with EPA (incl. special teams), as in wEPA. Also the same with
# unweighted EPA, to isolate the effect of the weights.
train_w <- pbp_w |>
  filter(game_id %in% train_game_ids) |>
  mutate(
    w_off = pmin(pmax(epa * Reduce(`*`, pick(all_of(paste0("f_", WEPA_OFF_FEATURES)))), -WEPA_CAP), WEPA_CAP),
    w_def = pmin(pmax(epa * Reduce(`*`, pick(all_of(paste0("g_", WEPA_DEF_FEATURES)))), -WEPA_CAP), WEPA_CAP)
  )

hybrid <- map_dfr(sort(unique(train_w$season)), function(szn) {
  d   <- train_w |> filter(season == szn)
  ppg <- nrow(d) / (2 * n_distinct(d$game_id))
  mod <- feols(c(w_off, w_def, epa) ~ is_home | posteam + defteam, data = d,
               warn = FALSE, notes = FALSE)
  fe_off <- function(k) { v <- fixef(mod[[k]], notes = FALSE)$posteam; v - mean(v) }
  fe_def <- function(k) { v <- fixef(mod[[k]], notes = FALSE)$defteam; -(v - mean(v)) }
  o_w <- fe_off(1); d_w <- fe_def(2); o_e <- fe_off(3); d_e <- fe_def(3)
  tibble(season = szn, team = names(o_w),
         wepa_off_adj = unname(o_w) * ppg, wepa_def_adj = unname(d_w[names(o_w)]) * ppg,
         all_off_adj  = unname(o_e) * ppg, all_def_adj  = unname(d_e[names(o_w)]) * ppg)
})

feat <- scrim_features |>
  inner_join(st_features, by = c("season", "team")) |>
  inner_join(margins,     by = c("season", "team")) |>
  inner_join(wepa,        by = c("season", "team")) |>
  inner_join(hybrid,      by = c("season", "team")) |>
  mutate(
    off_tot = rowSums(pick(all_of(OFF_CELLS))),
    def_tot = rowSums(pick(all_of(DEF_PARTS))),
    st_tot  = rowSums(pick(all_of(ST_PARTS))),
    epa_unweighted  = off_tot + def_tot,
    all_epa_adj     = all_off_adj + all_def_adj,
    wepa_adj        = wepa_off_adj + wepa_def_adj
  ) |>
  filter(!is.na(ho_margin))

dev <- feat |> filter(season %in% DEV_SEASONS)
cli::cli_alert_info("DEV: {nrow(dev)} team-seasons; features: {length(OFF_CELLS)} off, {length(DEF_PARTS)} def, {length(ST_PARTS)} ST")

# =============================================================================
# Ridge with unpenalized totals
# =============================================================================

MODELS <- list(
  F1_off_def      = list(free = c("off_tot", "def_tot"),                 pen = character()),
  F2_plus_st      = list(free = c("off_tot", "def_tot", "st_tot"),       pen = character()),
  F3_cells        = list(free = c("off_tot", "def_tot", "st_tot"),       pen = c(OFF_CELLS, paste0("d_", OFF_CELLS))),
  F4_cells_parts  = list(free = c("off_tot", "def_tot", "st_tot"),       pen = c(OFF_CELLS, DEF_PARTS, ST_PARTS)),
  F5_plus_margin  = list(free = c("off_tot", "def_tot", "st_tot", "train_margin"),
                         pen  = c(OFF_CELLS, DEF_PARTS, ST_PARTS)),
  H1_all_epa_adj  = list(free = c("all_off_adj", "all_def_adj"),         pen = character()),
  H2_wepa_adj     = list(free = c("wepa_off_adj", "wepa_def_adj"),       pen = character())
)

center_by_season <- function(m, season) {
  for (s in unique(season)) {
    i <- season == s
    m[i, ] <- sweep(m[i, , drop = FALSE], 2, colMeans(m[i, , drop = FALSE]))
  }
  m
}

fit_ridge <- function(d, spec, lambda) {
  cols <- c(spec$free, spec$pen)
  X <- center_by_season(as.matrix(d[, cols]), d$season)
  y <- center_by_season(matrix(d$ho_margin), d$season)[, 1]
  P <- diag(c(rep(0, length(spec$free)), rep(1, length(spec$pen))), length(cols))
  b <- solve(crossprod(X) + lambda * P, crossprod(X, y))[, 1]
  setNames(b, cols)
}

predict_ridge <- function(b, d) as.matrix(d[, names(b)]) %*% b |> as.vector()

season_r <- function(pred, d) {
  map_dbl(split(seq_len(nrow(d)), d$season), \(i) cor(pred[i], d$ho_margin[i])) |> mean()
}

loso_pred <- function(d, spec, lambda) {
  pred <- numeric(nrow(d))
  for (s in unique(d$season)) {
    tr <- d$season != s
    b  <- fit_ridge(d[tr, ], spec, lambda)
    pred[!tr] <- predict_ridge(b, d[!tr, ])
  }
  pred
}

# =============================================================================
# DEV: leave-one-season-out
# =============================================================================

cli::cli_h1("DEV leave-one-season-out ({min(DEV_SEASONS)}-{max(DEV_SEASONS)})")

cv <- imap_dfr(MODELS, function(spec, nm) {
  lams <- if (length(spec$pen) == 0) 0 else LAMBDAS
  map_dfr(lams, function(l) tibble(model = nm, lambda = l, r = season_r(loso_pred(dev, spec, l), dev)))
})

cli::cli_h2("LOSO r by λ (penalized models)")
cv |>
  filter(lambda > 0) |>
  mutate(r = round(r, 4), lambda = format(lambda, scientific = TRUE, digits = 2)) |>
  pivot_wider(names_from = model, values_from = r) |>
  print(n = Inf)

best <- cv |> group_by(model) |> slice_max(r, n = 1, with_ties = FALSE) |> ungroup()

# CV predictions for each model at its best λ, plus unfitted benchmarks
preds <- tibble(season = dev$season, team = dev$team, ho_margin = dev$ho_margin,
                train_margin = dev$train_margin, wepa = dev$wepa,
                epa_unweighted = dev$epa_unweighted, all_epa_adj = dev$all_epa_adj,
                wepa_adj = dev$wepa_adj)
for (k in seq_len(nrow(best))) {
  preds[[best$model[k]]] <- loso_pred(dev, MODELS[[best$model[k]]], best$lambda[k])
}

# Paired bootstrap: deltas vs wEPA and vs unweighted opp-adj EPA
score_cols <- c("train_margin", "epa_unweighted", "all_epa_adj", "wepa", "wepa_adj", names(MODELS))
Xp  <- as.matrix(preds[, score_cols])
idx <- split(seq_len(nrow(preds)), preds$season)
r_of <- function(ix) colMeans(t(vapply(ix, \(i) cor(Xp[i, ], preds$ho_margin[i])[, 1], numeric(ncol(Xp)))))

point <- r_of(idx)
set.seed(2026)
bs <- vapply(seq_len(N_BOOT), \(b) r_of(lapply(idx, \(i) sample(i, length(i), replace = TRUE))),
             numeric(ncol(Xp)))
rownames(bs) <- score_cols

ci <- function(ref) {
  d <- sweep(bs, 2, bs[ref, ])
  tibble(variant = score_cols,
         !!paste0("d_vs_", ref) := sprintf("%+.4f [%+.3f,%+.3f]", point - point[[ref]],
                                           apply(d, 1, quantile, 0.025), apply(d, 1, quantile, 0.975)))
}

dev_scores <- tibble(variant = score_cols, r = point) |>
  left_join(best |> select(variant = model, lambda), by = "variant") |>
  left_join(ci("wepa"), by = "variant") |>
  left_join(ci("epa_unweighted"), by = "variant")

arrow::write_parquet(dev_scores, file.path(PROC_DIR, "margin_model_dev.parquet"))

cli::cli_h2("DEV out-of-sample r with holdout margin (LOSO for fitted models)")
dev_scores |> mutate(r = round(r, 4)) |> print(n = Inf, width = Inf)

# =============================================================================
# Coefficients: chosen model refit on all DEV
# =============================================================================

chosen <- best |> filter(model != "F5_plus_margin") |> slice_max(r, n = 1)
cli::cli_alert_info("Chosen on DEV (EPA-only models): {chosen$model} at λ = {signif(chosen$lambda, 2)}")

show_coefs <- function(model, lambda) {
  spec <- MODELS[[model]]
  b <- fit_ridge(dev, spec, lambda)
  group_of <- function(p) case_when(p %in% OFF_CELLS ~ "off_tot", p %in% DEF_PARTS ~ "def_tot",
                                    p %in% ST_PARTS ~ "st_tot", TRUE ~ NA_character_)
  tibble(term = names(b), coef = b) |>
    mutate(
      group = if_else(term %in% spec$free, term, group_of(term)),
      eff   = if_else(term %in% spec$free, coef, coef + b[group]),
      mult_vs_group = if_else(term %in% spec$free, NA_real_, eff / b[group])
    ) |>
    mutate(across(where(is.double), \(x) round(x, 3))) |>
    print(n = Inf)
}

cli::cli_h2("{chosen$model}: points per game per EPA per game (eff), and multiplier vs side")
show_coefs(chosen$model, chosen$lambda)

if (chosen$model != "F2_plus_st") {
  cli::cli_h2("F2_plus_st coefficients (reference)")
  show_coefs("F2_plus_st", 0)
}

# =============================================================================
# VAL: one look (RUN_VAL=1)
# =============================================================================

if (!RUN_VAL) {
  cli::cli_alert_info("VAL ({min(VAL_SEASONS)}-{max(VAL_SEASONS)}) skipped. Set RUN_VAL=1 for the single check.")
} else {
  cli::cli_h1("VAL check ({min(VAL_SEASONS)}-{max(VAL_SEASONS)}): DEV-fit {chosen$model} vs benchmarks")
  cli::cli_alert_warning("VAL is a one-way door: do not iterate on these numbers.")

  val <- feat |> filter(season %in% VAL_SEASONS)
  b   <- fit_ridge(dev, MODELS[[chosen$model]], chosen$lambda)
  b2  <- fit_ridge(dev, MODELS[["F2_plus_st"]], 0)

  vp <- tibble(season = val$season, ho_margin = val$ho_margin,
               train_margin = val$train_margin, epa_unweighted = val$epa_unweighted,
               wepa = val$wepa, F2_plus_st = predict_ridge(b2, val),
               chosen = predict_ridge(b, val))
  vcols <- c("train_margin", "epa_unweighted", "wepa", "F2_plus_st", "chosen")
  Xv  <- as.matrix(vp[, vcols])
  vix <- split(seq_len(nrow(vp)), vp$season)
  vr  <- function(ix) colMeans(t(vapply(ix, \(i) cor(Xv[i, ], vp$ho_margin[i])[, 1], numeric(ncol(Xv)))))
  vpoint <- vr(vix)
  set.seed(2026)
  vbs <- vapply(seq_len(N_BOOT), \(k) vr(lapply(vix, \(i) sample(i, length(i), replace = TRUE))),
                numeric(ncol(Xv)))
  rownames(vbs) <- vcols
  dv <- sweep(vbs, 2, vbs["wepa", ])
  tibble(variant = vcols, r = round(vpoint, 4),
         d_vs_wepa = sprintf("%+.4f [%+.3f,%+.3f]", vpoint - vpoint[["wepa"]],
                             apply(dv, 1, quantile, 0.025), apply(dv, 1, quantile, 0.975))) |>
    print()
}
