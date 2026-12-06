# =============================================================================
# 23_qb_game_model.R
# Per-game QB model for the game predictor (DEV, game-level metric).
#
# For each target game, the team's starter (first dropback QB) gets a value:
#   value = (EPA_cur + k·prior) / (n_cur + k)
#   prior  = year-over-year model (18_qb_model.R: decayed prior EPA/db, CPOE,
#            aging curve, draft pick; LOSO coefficients), rookie prior from draft
#   cur    = this season's dropbacks known before kickoff: train games, plus
#            (hist) the QB's earlier target games
#   oppadj = each current-season dropback's EPA minus the opponent's defensive
#            FE (plain EPA, train games)
# Game terms (home − away):
#   qbv = (starter value − team's dropback-weighted train value) × dropbacks/game
#         (team's own dbpg, or the league's)
#   qbc = starter ≠ train-period primary; optional flags: first career start,
#         rookie start.
#
# Stage 1: r(starter value, starter's EPA/db in that game), weighted by
#          dropbacks: the QB model's own target, far less noisy than margin.
# Stage 2: margin ~ ΔR + QB terms + home, LOSO; each variant scored, then a
#          nested pick (variant chosen on the other 14 seasons per held-out
#          season) compared with the base and with the current qb_game spec
#          (k 1600, no hist, no oppadj, team dbpg, qbc).
# options(qb_game_lib = TRUE) before sourcing: helpers only.
# Output: data/processed/qb_game_model_dev.parquet
# =============================================================================

options(game_metric_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "21_game_metric.R"))

# dropbacks with defense, game order --------------------------------------------------------
gdate <- H$P |> distinct(game_id, game_date)
dbd <- dbx |> filter(season %in% H_SEASONS) |>
  left_join(open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
              filter(game_type == "REG", season %in% !!H_SEASONS) |> select(game_id, play_id, defteam) |> collect(),
            by = c("game_id", "play_id")) |>
  left_join(gdate, by = "game_id")
# opponent adjustment from the plain-EPA train fit (view-specific)
def_fe <- map(c(A = "A", B = "B"), \(v) imap_dfr(rate(H, BASES$plain, v), \(x, s) tibble(season = as.integer(s), defteam = x$teams, dfe = x$def)))

# career starts (all data seasons ≤ the split's last season) for the first-start flag
starts_all <- dbx |> arrange(game_id, play_id) |> group_by(season, game_id, team) |> slice(1) |> ungroup() |>
  select(season, game_id, qb) |> left_join(dbd |> distinct(game_id, game_date), by = "game_id")
first_start_of <- function(tg) {              # tg: season, game_id, qb (target games)
  prior_starts <- tg |> distinct(qb, game_id) |> left_join(gdate, by = "game_id") |>
    left_join(starts_all |> select(qb, d0 = game_date), by = "qb", relationship = "many-to-many") |>
    group_by(qb, game_id) |> summarise(n_before = sum(!is.na(d0) & d0 < game_date), .groups = "drop")
  tg |> left_join(prior_starts, by = c("qb", "game_id")) |> left_join(pl |> select(qb, rookie_season, draft_year), by = "qb") |>
    mutate(debut_yr = coalesce(rookie_season, draft_year),
           first_start = as.numeric(coalesce(n_before, 0) == 0 & coalesce(debut_yr, 9999) >= min(DEV_SEASONS)),
           rookie_start = as.numeric(coalesce(debut_yr, -1) == season)) |>
    select(-n_before, -rookie_season, -draft_year, -debut_yr)
}

qb_game_feats2 <- function(v, k, hist, oppadj, dbpg_lg) {
  tg <- train_games(v)
  d <- dbd |> left_join(def_fe[[v]], by = c("season", "defteam")) |>
    mutate(e = if (oppadj) epa - coalesce(dfe, 0) else epa)
  dtr <- d |> filter(game_id %in% tg)
  cur <- dtr |> group_by(season, qb) |> summarise(cs = sum(e), cn = n(), .groups = "drop")
  val_tr <- cur |> full_join(priors, by = c("qb", "season")) |>
    mutate(across(c(cs, cn), \(x) coalesce(x, 0)), value = (cs + k * prior) / (cn + k))
  tr <- dtr |> left_join(val_tr |> select(season, qb, value), by = c("season", "qb")) |>
    group_by(season, team) |>
    summarise(train_val = mean(value, na.rm = TRUE), dbpg = n() / n_distinct(game_id),
              primary = names(which.max(table(qb))), .groups = "drop")
  lg_dbpg <- dtr |> group_by(season) |> summarise(lg_dbpg = n() / n_distinct(paste(game_id, team)))
  g <- VIEW[[v]]$tgt |> left_join(starters, by = c("season", "game_id", "team")) |> left_join(gdate, by = "game_id")
  if (hist) {   # starter's dropbacks in this season's non-train games before this one
    h <- g |> filter(!is.na(qb)) |> distinct(season, game_id, qb, game_date) |>
      left_join(d |> filter(!game_id %in% tg) |> select(season, qb, gd = game_date, e), by = c("season", "qb"),
                relationship = "many-to-many") |>
      group_by(season, game_id, qb) |> summarise(hs = sum(e[!is.na(gd) & gd < game_date]),
                                                hn = sum(!is.na(gd) & gd < game_date), .groups = "drop")
    g <- g |> left_join(h, by = c("season", "game_id", "qb"))
  } else g <- g |> mutate(hs = 0, hn = 0)
  g |> left_join(cur, by = c("season", "qb")) |> left_join(priors, by = c("qb", "season")) |>
    mutate(prior = ifelse(is.na(prior) & !is.na(qb), rookie_prior(qb, season), prior),
           across(c(cs, cn, hs, hn), \(x) coalesce(x, 0)),
           value = (cs + hs + k * prior) / (cn + hn + k)) |>
    inner_join(tr, by = c("season", "team")) |> left_join(lg_dbpg, by = "season") |>
    first_start_of() |>
    transmute(season, game_id, team, qb, value,
              qbv = coalesce((value - train_val) * (if (dbpg_lg) lg_dbpg else dbpg), 0),
              qbc = as.numeric(is.na(qb) | qb != primary), first_start, rookie_start)
}

if (!isTRUE(getOption("qb_game_lib"))) {
# --- variants --------------------------------------------------------------------------------
GRID <- expand_grid(k = c(100, 200, 400, 800, 1600, 3200, 6400), hist = c(FALSE, TRUE), oppadj = c(FALSE, TRUE),
                    dbpg_lg = c(FALSE, TRUE), flags = c("qbc", "qbc+first", "qbc+first+rookie")) |>
  mutate(id = sprintf("k%d_h%d_o%d_l%d_%s", k, hist, oppadj, dbpg_lg, flags))
FLAGS <- list(qbc = "qbc", `qbc+first` = c("qbc", "first_start"), `qbc+first+rookie` = c("qbc", "first_start", "rookie_start"))
CURRENT <- "k1600_h0_o0_l0_qbc"

feat_cache <- list()
feats_of <- function(v, k, hist, oppadj, dbpg_lg) {
  key <- paste(v, k, hist, oppadj, dbpg_lg)
  if (is.null(feat_cache[[key]])) feat_cache[[key]] <<- qb_game_feats2(v, k, hist, oppadj, dbpg_lg)
  feat_cache[[key]]
}

# stage 1: QB value vs the starter's own EPA/db in the target game (view A, no flags/dbpg dependence)
actual <- dbd |> group_by(season, game_id, team, qb) |> summarise(ae = mean(epa), an = n(), .groups = "drop")
lgm <- dbd |> group_by(season) |> summarise(lgm = mean(epa))
stage1 <- GRID |> distinct(k, hist, oppadj) |> pmap_dfr(function(k, hist, oppadj) {
  f <- feats_of("A", k, hist, oppadj, FALSE) |> inner_join(actual, by = c("season", "game_id", "team", "qb")) |>
    left_join(lgm, by = "season") |> filter(an >= 10)
  bys <- f |> group_by(season) |> summarise(r = cov.wt(cbind(value, ae), wt = an, cor = TRUE)$cor[1, 2])
  tibble(k, hist, oppadj, n = nrow(f), r_value_vs_game_epa = mean(bys$r),
         bias = weighted.mean(f$value - f$ae, f$an))
})
cli::cli_h2("Stage 1: starter value vs his EPA/db in that game (view A, ≥10 dropbacks)")
print(stage1 |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf)

# stage 2: margin, per base
res <- list(); nested_out <- list()
for (bn in names(BASES)) {
  rb <- map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, BASES[[bn]], v)))
  preds <- map(c(A = "A", B = "B"), function(v) pmap(GRID, function(k, hist, oppadj, dbpg_lg, flags, id) {
    cols <- c("qbv", FLAGS[[flags]])
    loso_games(game_rows(rb[[v]], v, gfeat = feats_of(v, k, hist, oppadj, dbpg_lg), gcols = cols), cols)
  }) |> set_names(GRID$id))
  rmat <- map(preds$A, \(p) score(H, p, "A")$r) |> do.call(what = rbind)
  ss <- names(rb$A)
  pick <- map_chr(ss, \(s) GRID$id[which.max(rowMeans(rmat[, setdiff(ss, s), drop = FALSE]))]) |> set_names(ss)
  nest <- map(c(A = "A", B = "B"), \(v) map(ss, \(s) preds[[v]][[pick[[s]]]][[s]]) |> set_names(ss) |> map(game_pred))
  base <- map(rb, \(r) map(r, unname))
  res[[bn]] <- bind_rows(
    compare(H, nest$A, nest$B, base$A, base$B) |> mutate(what = "nested QB model vs base"),
    compare(H, nest$A, nest$B, preds$A[[CURRENT]], preds$B[[CURRENT]]) |> mutate(what = "nested QB model vs current qb_game"),
    compare(H, preds$A[[CURRENT]], preds$B[[CURRENT]], base$A, base$B) |> mutate(what = "current qb_game vs base")) |>
    mutate(base = bn, modal_pick = names(which.max(table(pick))), pick_share = max(table(pick)) / length(pick), .before = 1)
  nested_out[[bn]] <- list(pick = pick, A = nest$A)
  top <- tibble(id = GRID$id, rA = rowMeans(rmat)) |> arrange(desc(rA))
  cli::cli_h2("{bn}: top variants by mean r (A; in-sample over variants, see nested for honest Δ)")
  print(head(top, 10) |> mutate(rA = round(rA, 4)))
  cat("current", CURRENT, round(top$rA[top$id == CURRENT], 4), " | marginal means:\n")
  marg <- GRID |> mutate(rA = rowMeans(rmat))
  for (f in c("k", "hist", "oppadj", "dbpg_lg", "flags")) print(marg |> group_by(.data[[f]]) |> summarise(rA = round(mean(rA), 4)) |> t())
}
res <- bind_rows(res)
cli::cli_h1("Per-game QB model, DEV game-level")
print(res |> select(base, what, modal_pick, pick_share, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |>
        mutate(across(where(is.double), \(x) round(x, 3))), width = 220)
cal <- map_dfr(names(nested_out), \(bn) calibrate(H, nested_out[[bn]]$A, "A") |> summarise(base = bn, rmse = mean(rmse), mae = mean(mae)))
print(cal |> mutate(across(where(is.double), \(x) round(x, 3))))
write_parquet(res |> left_join(cal, by = "base"), file.path(PROJ_ROOT, "data", "processed", "qb_game_model_dev.parquet"))
write_parquet(stage1, file.path(PROJ_ROOT, "data", "processed", "qb_game_model_stage1_dev.parquet"))
cli::cli_alert_success("Wrote qb_game_model_dev.parquet, qb_game_model_stage1_dev.parquet")
}
