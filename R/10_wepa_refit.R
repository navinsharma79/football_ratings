# =============================================================================
# 10_wepa_refit.R
# Honest test of nfelo's wEPA play weights inside our opponent-adjusted model.
#
# The published all-time weights were tuned on 1999-2019, which overlaps DEV
# and most of VAL. Here they are refit leave-one-season-out on DEV only:
# for each held-out season, optimize the weights on the other 14 seasons,
# then score the held-out season.
#
# Model (same as 09's "wepa_adj"):
#   per play: w_off = epa × Π(1 + x_k · I_k),  w_def = epa × Π(1 + x_k · I_k)
#             capped at ±10; all plays with EPA, train games only
#   two-way opponent adjustment per season (posteam + defteam FE, home term)
#   team rating = off FE(w_off) − def FE(w_def), × plays per team-game
#   objective  = mean within-season r with holdout margin/game
# The FE are a fixed linear map of the play values within a season, so
# M_s = (D'D)^-1 D' is built once per season and each objective call is a
# matrix-vector product. Checked against fixest at startup.
#
# Specs:
#   full15 — all 15 nfelo weights, bounds (-1, 2) as in the source
#   def4   — only the four defensive weights that helped singly in 08:
#            d_adj, d_third_pos, d_fg, d_int
# Two starts per fit (zeros = plain EPA, and nfelo all-time); keep the one with
# the better training objective.
#
# Inputs:  data/processed/pbp_clean.parquet, data/raw/schedules.parquet
# Outputs: data/processed/wepa_refit_dev.rds (fold weights, predictions, scores)
# =============================================================================

library(tidyverse)
library(arrow)
library(fixest)
library(parallel)
library(cli)

PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
setwd(PROJ_ROOT)
PROC_DIR <- file.path(PROJ_ROOT, "data", "processed")

source(file.path(PROJ_ROOT, "R", "_split.R"))
source(file.path(PROJ_ROOT, "R", "_wepa.R"))

N_CORES <- as.integer(Sys.getenv("N_CORES", "2"))
N_BOOT  <- 2000L

WNAMES <- c("qb_rush", "n2d_rush", "inc_depth", "nonsack_fum", "int", "goalline", "wp_scale",
            "d_qb_rush", "d_n2d_rush", "d_inc_depth", "d_sack_fum", "d_int", "d_fg",
            "d_third_pos", "d_adj")
X_NFELO <- unlist(WEPA_W[WNAMES])

SPECS <- list(
  full15 = WNAMES,
  def4   = c("d_adj", "d_third_pos", "d_fg", "d_int")
)

# =============================================================================
# Load DEV, train games, per-play indicators
# =============================================================================

cli::cli_h1("Loading DEV {min(DEV_SEASONS)}-{max(DEV_SEASONS)}")

pbp <- arrow::open_dataset(file.path(PROC_DIR, "pbp_clean.parquet")) |>
  filter(game_type == "REG", season %in% DEV_SEASONS) |>
  select(all_of(unique(c(WEPA_PBP_COLS, "game_date", "posteam_type")))) |>
  collect() |>
  filter(!is.na(epa), !is.na(posteam), !is.na(defteam))

schedules <- arrow::read_parquet(file.path(PROJ_ROOT, "data", "raw", "schedules.parquet")) |>
  filter(game_type == "REG", season %in% DEV_SEASONS)

split_labels   <- label_games(schedules, pbp |> distinct(game_id, game_date))
team_games     <- split_labels$team_games
train_game_ids <- split_labels$train_game_ids

# Indicator / intensity columns, matching add_wepa_factors() in _wepa.R
plays <- pbp |>
  filter(game_id %in% train_game_ids) |>
  mutate(
    .scr   = coalesce(qb_scramble, 0) == 1,
    .flost = coalesce(fumble_lost, 0) == 1,
    .sack  = coalesce(sack, 0) == 1,
    .int   = coalesce(interception, 0) == 1,
    .inc   = coalesce(incomplete_pass, 0) == 1 & !.int,
    .run   = coalesce(rush_attempt, 0) == 1 & coalesce(qb_dropback, 0) != 1,
    I_scr  = as.numeric(.scr & !.flost),
    I_n2d  = as.numeric(coalesce(down, 0) == 2 & .run &
                        coalesce(yardline_100, 0) > 20 & coalesce(yardline_100, 100) < 85 &
                        !.scr & !.flost & epa < 0),
    I_incd = if_else(.inc, coalesce(2 * (1 / (1 + exp(-0.1 * air_yards + 0.75)) - 0.5), 0), 0),
    I_nsf  = as.numeric(!.sack & .flost),
    I_int  = as.numeric(.int),
    I_gl   = as.numeric(coalesce(yardline_100, 99) < 3 & coalesce(down, 4) < 4),
    I_wpb  = -coalesce(if_else(wp <= 0.5,
                               1 / (1 + exp(-10 * (2 * wp - 0.5))) - 0.5,
                               1 / (1 + exp(-10 * (2 * (1 - wp) - 0.5))) - 0.5), 0),
    I_sf   = as.numeric(.sack & .flost),
    I_fg   = as.numeric(play_type == "field_goal"),
    I_3rd  = as.numeric(coalesce(down, 0) == 3 & epa > 0),
    I_all  = 1,
    is_home = as.integer(posteam_type == "home")
  ) |>
  select(season, game_id, posteam, defteam, is_home, epa, starts_with("I_"))

# Which indicator each weight multiplies (wp_scale: 1 - x·wpb = 1 + x·(-wpb))
IND <- c(qb_rush = "I_scr", n2d_rush = "I_n2d", inc_depth = "I_incd", nonsack_fum = "I_nsf",
         int = "I_int", goalline = "I_gl", wp_scale = "I_wpb",
         d_qb_rush = "I_scr", d_n2d_rush = "I_n2d", d_inc_depth = "I_incd", d_sack_fum = "I_sf",
         d_int = "I_int", d_fg = "I_fg", d_third_pos = "I_3rd", d_adj = "I_all")
OFF_W <- WNAMES[!startsWith(WNAMES, "d_")]
DEF_W <- WNAMES[startsWith(WNAMES, "d_")]

# =============================================================================
# Per-season linear FE operators
# =============================================================================

cli::cli_h1("Building per-season FE operators")

margins <- team_games |>
  group_by(season, team) |>
  summarise(ho_margin = mean(margin[is_holdout]), .groups = "drop")

seasons <- sort(unique(plays$season))

SEAS <- map(seasons, function(szn) {
  d     <- plays |> filter(season == szn)
  teams <- sort(unique(c(d$posteam, d$defteam)))
  pos   <- factor(d$posteam, levels = teams)
  def   <- factor(d$defteam, levels = teams)
  D <- cbind(is_home = d$is_home,
             model.matrix(~ pos - 1),
             model.matrix(~ def - 1)[, -1, drop = FALSE])
  M <- solve(crossprod(D), t(D))
  nt <- length(teams)
  pos_rows <- 2:(nt + 1)
  def_rows <- (nt + 2):(2 * nt)
  ho <- margins |> filter(season == szn)
  list(
    season = szn, teams = teams,
    M_pos = M[pos_rows, , drop = FALSE],
    M_def = M[def_rows, , drop = FALSE],
    ppg   = nrow(d) / (2 * n_distinct(d$game_id)),
    rows  = which(plays$season == szn),
    y     = ho$ho_margin[match(teams, ho$team)]
  )
})
names(SEAS) <- seasons

epa_v <- plays$epa
IM    <- as.matrix(plays[, unique(IND)])

full_x <- function(x_sub, spec) {
  x <- setNames(rep(0, length(WNAMES)), WNAMES)
  x[spec] <- x_sub
  x
}

play_values <- function(x) {
  f_off <- rep(1, length(epa_v)); f_def <- rep(1, length(epa_v))
  for (w in OFF_W) if (x[[w]] != 0) f_off <- f_off * (1 + x[[w]] * IM[, IND[[w]]])
  for (w in DEF_W) if (x[[w]] != 0) f_def <- f_def * (1 + x[[w]] * IM[, IND[[w]]])
  list(off = pmin(pmax(epa_v * f_off, -WEPA_CAP), WEPA_CAP),
       def = pmin(pmax(epa_v * f_def, -WEPA_CAP), WEPA_CAP))
}

team_rating <- function(S, v) {
  o  <- as.vector(S$M_pos %*% v$off[S$rows])
  dd <- c(0, as.vector(S$M_def %*% v$def[S$rows]))
  (o - mean(o) - (dd - mean(dd))) * S$ppg
}

ratings_for <- function(x, szns) {
  v <- play_values(x)
  map(SEAS[as.character(szns)], \(S) team_rating(S, v))
}

mean_r <- function(x, szns) {
  rs <- ratings_for(x, szns)
  mean(map2_dbl(rs, SEAS[as.character(szns)], \(r, S) cor(r, S$y, use = "complete.obs")))
}

# Check against fixest for one season
chk <- local({
  S <- SEAS[[1]]
  d <- plays[S$rows, ]
  m <- feols(epa ~ is_home | posteam + defteam, data = d, warn = FALSE, notes = FALSE)
  fe <- fixef(m, notes = FALSE)
  ref <- ((fe$posteam - mean(fe$posteam)) - (fe$defteam - mean(fe$defteam)))[S$teams] * S$ppg
  max(abs(ref - team_rating(S, list(off = epa_v, def = epa_v))))
})
cli::cli_alert_info("Max |operator − fixest| on {seasons[1]}: {signif(chk, 3)}")
stopifnot(chk < 1e-3)   # fixest FE are iterative (tol ~1e-5); operator is exact

r_zero  <- mean_r(full_x(numeric(0), character(0)), seasons)
r_nfelo <- mean_r(X_NFELO, seasons)
cli::cli_alert_info("All DEV seasons, unfitted: plain EPA adj r = {round(r_zero, 4)}, nfelo weights adj r = {round(r_nfelo, 4)}")

# =============================================================================
# Leave-one-season-out refits
# =============================================================================

fit_fold <- function(held, spec) {
  tr <- setdiff(seasons, held)
  obj <- function(xs) -mean_r(full_x(xs, spec), tr)
  starts <- list(zero = rep(0, length(spec)), nfelo = unname(X_NFELO[spec]))
  fits <- map(starts, \(s) optim(s, obj, method = "L-BFGS-B", lower = -1, upper = 2,
                                 control = list(maxit = 200)))
  best <- fits[[which.min(map_dbl(fits, "value"))]]
  x <- full_x(best$par, spec)
  list(held = held, spec_name = paste(spec, collapse = ","), x = x,
       train_r = -best$value, start_values = map_dbl(fits, \(f) -f$value),
       held_ratings = ratings_for(x, held)[[1]])
}

results <- list()
for (nm in names(SPECS)) {
  cli::cli_h1("Refitting {nm} ({length(SPECS[[nm]])} weights), {length(seasons)} folds on {N_CORES} cores")
  t0 <- Sys.time()
  results[[nm]] <- mclapply(seasons, fit_fold, spec = SPECS[[nm]], mc.cores = N_CORES)
  cli::cli_alert_success("{nm} done in {round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min")
}

# =============================================================================
# Score held-out seasons
# =============================================================================

cli::cli_h1("Leave-one-season-out scores (DEV)")

pred_tbl <- map_dfr(seasons, function(szn) {
  S <- SEAS[[as.character(szn)]]
  tibble(season = szn, team = S$teams, ho_margin = S$y,
         plain_adj = ratings_for(full_x(numeric(0), character(0)), szn)[[1]],
         nfelo_adj = ratings_for(X_NFELO, szn)[[1]],
         refit_full15 = keep(results$full15, \(f) f$held == szn)[[1]]$held_ratings,
         refit_def4   = keep(results$def4,   \(f) f$held == szn)[[1]]$held_ratings)
}) |> filter(!is.na(ho_margin))

cols <- c("plain_adj", "nfelo_adj", "refit_full15", "refit_def4")
Xp  <- as.matrix(pred_tbl[, cols])
idx <- split(seq_len(nrow(pred_tbl)), pred_tbl$season)
r_of <- function(ix) colMeans(t(vapply(ix, \(i) cor(Xp[i, ], pred_tbl$ho_margin[i])[, 1], numeric(ncol(Xp)))))
point <- r_of(idx)
set.seed(2026)
bs <- vapply(seq_len(N_BOOT), \(b) r_of(lapply(idx, \(i) sample(i, length(i), replace = TRUE))),
             numeric(ncol(Xp)))
rownames(bs) <- cols
d_plain <- sweep(bs, 2, bs["plain_adj", ])
scores <- tibble(
  variant = cols, r = round(point, 4),
  d_vs_plain = sprintf("%+.4f [%+.3f,%+.3f]", point - point[["plain_adj"]],
                       apply(d_plain, 1, quantile, 0.025), apply(d_plain, 1, quantile, 0.975)),
  p_gt_plain = round(rowMeans(d_plain > 0), 3)
)
print(scores)

cli::cli_h2("Refit weights across folds (nfelo all-time for reference)")
weights_tbl <- imap_dfr(results, \(fs, nm) map_dfr(fs, \(f) tibble(spec = nm, held = f$held, weight = WNAMES, x = f$x)))
weights_tbl |>
  filter(map2_lgl(spec, weight, \(s, w) w %in% SPECS[[s]])) |>
  group_by(spec, weight) |>
  summarise(median = median(x), min = min(x), max = max(x), .groups = "drop") |>
  mutate(nfelo = X_NFELO[weight], mult_median = 1 + median, mult_nfelo = 1 + nfelo) |>
  mutate(across(where(is.double), \(v) round(v, 2))) |>
  arrange(spec, match(weight, WNAMES)) |>
  print(n = Inf)

saveRDS(list(results = results, pred_tbl = pred_tbl, scores = scores, weights = weights_tbl,
             r_zero = r_zero, r_nfelo = r_nfelo),
        file.path(PROC_DIR, "wepa_refit_dev.rds"))
cli::cli_alert_success("Wrote wepa_refit_dev.rds")
