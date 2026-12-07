# =============================================================================
# 28_baseline_table.R
# Baseline table for xEPA (DEV, game level, view A): how well each rating
# predicts the target games (each team's last 4) on three future targets:
#   margin  home point margin
#   epa     game net EPA/play over every play: home offense − away offense.
#           Over all plays (kickoffs, punts, PATs, penalties) EPA telescopes to
#           the score: per game r(Σ net EPA, margin) = 0.999, r(net EPA/play,
#           margin) = 0.991. So this target is nearly margin.
#   sepa    the same on scrimmage plays only (pass, run): the EPA target that
#           is not an identity with points
#   nepa    the same with nfelo-weighted values (offense v_off, defense v_def)
# The "predicts itself" cells are past scrimmage EPA → sepa, past EPA
# → epa, past nfelo EPA → nepa, past margin → margin. xEPA's bar: beat past EPA on epa and past margin on
# margin; the project's bar: beat nfelo and DVOA on margin.
#
# Ratings (from the train games unless noted):
#   plain, nfelo     opponent-adjusted EPA/play over every play (harness FE
#                    solve; the current bases, special teams pooled)
#   plain_scrim      the same on pass/run plays only
#   nfelo_wepa_raw   nfelo wEPA exactly as nfelo defines it (no opponent adjustment;
#                    per-game net sum, averaged over train games). nfelo publishes no
#                    wEPA values (only Elo outputs) and the wepa_v2 repo is gone, so
#                    this replication (08_wepa.R) is the benchmark for xEPA.
#   margin_raw       mean point margin
#   margin_adj       opponent-adjusted margin (SRS: margin = hfa + R_h − R_a)
#   ours_best        nfelo EPA + tuned per-game QB model (k 400, hist, oppadj,
#                    league dbpg, qbc), LOSO
#   spread           closing spread (market reference, knows everything)
#   nfelo_frozen     nfelo's published Elo at the team's first holdout game
#                    (= after its last train game), 2009–2015
#   nfelo_live       nfelo's published pregame Elo difference with its own
#                    modifiers (nfelo_dif_base: HFA, bye, QB, …; no market
#                    blend), updated through the holdout window, 2009–2015
#   nfelo_live_elo   the updated Elo difference alone (no QB/rest modifiers)
#   dvoa_wk13        week-13 total DVOA, 7 DEV seasons (2003–06, 2008, 2010, 2012)
# Externals are compared with ours on their own seasons (they overlap in two).
# Note: nfelo's model was tuned on 1999–2019, so DEV is in-sample for it.
# Output: data/processed/baseline_table_dev.parquet
# =============================================================================

options(qb_game_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")

# --- future targets per game -----------------------------------------------------------------
SCRIM <- P$play_type %in% c("pass", "run")
gx <- tibble(game_id = P$game_id, home = P$posteam == P$home_team, e = P$epa, sc = SCRIM,
             vo = BASES$nfelo$v_off, vd = BASES$nfelo$v_def) |>
  group_by(game_id) |>
  summarise(epa = mean(e[home]) - mean(e[!home]),
            sepa = mean(e[home & sc]) - mean(e[!home & sc]),
            nepa = (mean(vo[home]) - mean(vd[!home])) - (mean(vo[!home]) - mean(vd[home])), .groups = "drop")
spread_tbl <- H$P |> distinct(game_id, spread_line)
target_of <- function(S, t) switch(t, margin = S$g$margin, line = spread_tbl$spread_line[match(S$g$game_id, spread_tbl$game_id)],
                                   gx[[t]][match(S$g$game_id, gx$game_id)])
TARGETS <- c("margin", "line", "epa", "sepa", "nepa")

# --- ratings ------------------------------------------------------------------------------------
pred <- list()
rb <- map(BASES, \(b) ratings_named(rate(H, b, "A")))
pred$plain <- rb$plain; pred$nfelo <- rb$nfelo
# nfelo wEPA as nfelo defines it (08_wepa.R replication): per-game net Σ off value − Σ def value,
# averaged over the train games, no opponent adjustment
pred$nfelo_wepa_raw <- map(H$A, \(S) {
  i <- which(P$season == S$season & P$inA)
  o <- tapply(BASES$nfelo$v_off[i], factor(P$posteam[i], S$teams), sum)
  d <- tapply(BASES$nfelo$v_def[i], factor(P$defteam[i], S$teams), sum)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct)
  setNames(as.vector((o - d) / ng), S$teams)
})
pred$plain_scrim <- ratings_named(rate(H, list(v_off = P$epa, v_def = P$epa, w_off = as.numeric(SCRIM), w_def = as.numeric(SCRIM)), "A"))

trg <- sched |> filter(game_id %in% train_games("A"))
pred$margin_raw <- map(H$A, \(S) {
  d <- trg |> filter(season == S$season)
  m <- bind_rows(tibble(team = d$home_team, m = d$result), tibble(team = d$away_team, m = -d$result)) |>
    group_by(team) |> summarise(m = mean(m))
  setNames(m$m[match(S$teams, m$team)], S$teams)
})
pred$margin_adj <- map(H$A, \(S) {
  d <- trg |> filter(season == S$season); tm <- S$teams
  X <- matrix(0, nrow(d), length(tm)); X[cbind(seq_len(nrow(d)), match(d$home_team, tm))] <- 1
  X[cbind(seq_len(nrow(d)), match(d$away_team, tm))] <- -1
  cf <- lm.fit(cbind(home = as.numeric(d$location != "Neutral"), X[, -1]), d$result)$coefficients
  r <- c(0, cf[-1]); setNames(r - mean(r), tm)
})
qf <- qb_game_feats2("A", 400, TRUE, TRUE, TRUE)
pred$ours_best <- loso_games(game_rows(rb$nfelo, "A", gfeat = qf, gcols = c("qbv", "qbc")), c("qbv", "qbc"))
pred$ours_best <- map(pred$ours_best, game_pred)
spread <- H$P |> distinct(game_id, spread_line)
pred$spread <- map(H$A, \(S) game_pred(spread$spread_line[match(S$g$game_id, spread$game_id)]))

# nfelo published (team abbreviations: LAR→STL, LAC→SD before 2016)
nf <- read_csv(file.path(PROJ_ROOT, "data", "external", "nfelo", "nfelo_games.csv"), show_col_types = FALSE) |>
  mutate(season = as.integer(substr(game_id, 1, 4))) |> filter(season %in% H_SEASONS) |>
  mutate(game_id = str_replace_all(game_id, c("_LAR(?=_|$)" = "_STL", "_LAC(?=_|$)" = "_SD")))
nf_seasons <- as.character(sort(unique(nf$season)))
pred$nfelo_live <- map(H$A[nf_seasons], \(S) game_pred(nf$nfelo_dif_base[match(S$g$game_id, nf$game_id)]))
pred$nfelo_live_elo <- map(H$A[nf_seasons], \(S) { i <- match(S$g$game_id, nf$game_id)      # updated Elo, no per-game modifiers
  game_pred(nf$starting_nfelo_home[i] - nf$starting_nfelo_away[i]) })
nf_team <- bind_rows(nf |> transmute(game_id, team = str_split_i(game_id, "_", 4), elo = starting_nfelo_home),
                     nf |> transmute(game_id, team = str_split_i(game_id, "_", 3), elo = starting_nfelo_away)) |>
  mutate(team = recode(team, STL = "LA", SD = "LAC", OAK = "LV"))          # harness team codes
first_hold <- TG |> filter(is_holdout) |> group_by(season, team) |> slice_min(game_num, n = 1) |> ungroup() |>
  select(season, team, game_id) |> left_join(nf_team, by = c("game_id", "team"))
pred$nfelo_frozen <- map(H$A[nf_seasons], \(S) { d <- first_hold |> filter(season == S$season)
  setNames(d$elo[match(S$teams, d$team)], S$teams) })

dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_wk13.csv"), show_col_types = FALSE) |>
  filter(season %in% H_SEASONS)
dv_seasons <- as.character(sort(unique(dv$season)))
pred$dvoa_wk13 <- map(H$A[dv_seasons], \(S) { d <- dv |> filter(season == S$season)
  setNames(d$total_dvoa[match(S$teams, d$team)], S$teams) })

walk2(pred, names(pred), \(p, n) if (anyNA(unlist(p))) stop("NA in ", n))

# --- scoring --------------------------------------------------------------------------------------
as_game <- function(x, S) if (is_game_pred(x)) as.vector(x) else game_diff(x, S)
sc <- function(p, t, ss = names(p)) {
  V <- H$A[ss]
  x <- map2(p[ss], V, as_game); y <- map(V, target_of, t = t)
  list(r = map2_dbl(x, y, cor), boot = pmap(list(x, y, V), \(x, y, S) boot_cor_xy(x, y, S$gboot)) |> do.call(what = cbind))
}
tab <- map_dfr(names(pred), \(n) map_dfr(TARGETS, \(t) tibble(rating = n, target = t, n_seasons = length(pred[[n]]),
                                                                r = mean(sc(pred[[n]], t)$r)))) |>
  pivot_wider(names_from = target, values_from = r, names_prefix = "r_")
cal <- map_dfr(names(pred), \(n) calibrate(H, pred[[n]], "A") |> summarise(rating = n, rmse = mean(rmse), mae = mean(mae)))
tab <- tab |> left_join(cal, by = "rating")

# pairwise, on the reference's seasons: Δr (rating − reference), 95% CI, P(Δ ≤ 0)
pair <- function(n, ref, t = "margin") {
  ss <- intersect(names(pred[[n]]), names(pred[[ref]]))
  a <- sc(pred[[n]], t, ss); b <- sc(pred[[ref]], t, ss); bd <- rowMeans(a$boot) - rowMeans(b$boot)
  tibble(rating = n, vs = ref, target = t, seasons = paste(range(as.integer(ss)), collapse = "-"), n_seasons = length(ss),
         r = mean(a$r), r_ref = mean(b$r), d = mean(a$r) - mean(b$r),
         lo = quantile(bd, .025), hi = quantile(bd, .975), p = mean(bd <= 0))
}
pairs <- bind_rows(
  map_dfr(c("plain", "nfelo", "margin_adj", "ours_best", "spread"), \(n) pair(n, "nfelo_live")),
  map_dfr(c("plain", "nfelo", "margin_adj", "ours_best", "spread"), \(n) pair(n, "nfelo_frozen")),
  map_dfr(c("plain", "nfelo", "margin_adj", "ours_best", "spread"), \(n) pair(n, "dvoa_wk13")),
  pair("nfelo_live_elo", "nfelo_frozen"), pair("nfelo_live", "nfelo_live_elo"), pair("ours_best", "nfelo_live_elo"),
  pair("nfelo", "nfelo_wepa_raw"), pair("nfelo_wepa_raw", "margin_raw"), pair("nfelo_wepa_raw", "margin_adj"),
  pair("nfelo", "plain", "epa"), pair("plain_scrim", "plain", "sepa"), pair("plain_scrim", "plain"),
  pair("plain_scrim", "margin_adj"), pair("margin_adj", "margin_raw"), pair("nfelo", "margin_adj"),
  pair("plain", "margin_adj"))

# --- matrix: predicts itself / future margin / holdout lines -----------------------------------
# itself = the same metric realized in each holdout game (home − away): all-plays EPA, scrimmage
# EPA, nfelo-weighted EPA, margin. DVOA has no per-game values: its "itself" is team level,
# r(week-13 DVOA, inferred last-4 DVOA) within season (dvoa_l4_inferred.csv).
SELF <- c(plain = "epa", plain_scrim = "sepa", nfelo = "nepa", nfelo_wepa_raw = "nepa", margin_raw = "margin", margin_adj = "margin")
l4 <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_l4_inferred.csv"), show_col_types = FALSE)
dvoa_self <- map_dbl(dv_seasons, \(s) { a <- dv |> filter(season == as.integer(s)) |> inner_join(l4 |> select(season, team, l4_total), by = c("season", "team"))
  cor(a$total_dvoa, a$l4_total) }) |> mean()
mat <- tab |> transmute(rating, n_seasons,
  itself = case_when(rating %in% names(SELF) ~ map2_dbl(rating, SELF[rating], \(n, t) if (is.na(t)) NA_real_ else mean(sc(pred[[n]], t)$r)),
                     rating == "dvoa_wk13" ~ dvoa_self, TRUE ~ NA_real_),
  future_margin = r_margin, holdout_line = r_line)
mat$holdout_line[mat$rating == "spread"] <- NA_real_                   # identity
cli::cli_h2("Matrix: r of each rating (fit before the holdout) with …")
cat("itself: the same metric in the holdout games (DVOA: team level, inferred last-4 DVOA); NA = no such metric\n")
print(mat |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
write_parquet(mat, file.path(PROJ_ROOT, "data", "processed", "baseline_matrix_dev.parquet"))

cli::cli_h1("Baseline table, DEV view A ({sum(map_int(H$A, \\(S) nrow(S$g)))} target games over 15 seasons)")
cat("r = mean within-season r with each future target; externals on their own seasons (n_seasons).\n")
print(tab |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
cli::cli_h2("Pairwise on shared seasons (Δr = rating − vs)")
print(pairs |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
write_parquet(tab, file.path(PROJ_ROOT, "data", "processed", "baseline_table_dev.parquet"))
write_parquet(pairs, file.path(PROJ_ROOT, "data", "processed", "baseline_pairs_dev.parquet"))
cli::cli_alert_success("Wrote baseline_table_dev.parquet, baseline_pairs_dev.parquet")
