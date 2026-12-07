# =============================================================================
# 35_weekly_harness.R
# Week-by-week harness (DEV only): every game in week w of season s is
# predicted from ratings fit on that season's games before week w. This is
# the setup nfelo and the market run in, and the base for rolling updates,
# the early-season predictor and (later) live tests. No VAL/TEST/2026+ data.
#
# Ratings per (season, week), all through the opponent-adjustment solve with
# a ridge of RIDGE plays per team toward average (identifies early weeks;
# about one game of plays):
#   plain     plain EPA
#   wepa_adj  nfelo wEPA values + our opponent adjustment
#   xepa      xEPA v3 + third-down option (c) (current xEPA): fixed luck
#             pieces, INT model, 3rd-down regression, fitted columns with
#             weights from the LOSO fit that excluded season s (33_third_down.R)
#   srs       opponent-adjusted margin (same ridge, in games)
# Benchmarks on the same games: closing spread (spread_line); nfelo's live
# pregame rating nfelo_dif_base (2009–2015).
# Week 1 is not predicted (no current-season data; the early-season
# predictor will supply a prior).
# Score: r(prediction, home margin) within season and week bucket (2–4,
# 5–8, 9–12, 13–17), averaged over seasons; paired bootstrap over games.
# options(weekly_lib = TRUE) before sourcing: definitions and scorer only.
# Output: data/processed/weekly_preds_dev.parquet, weekly_scores_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "33_third_down.R"))
stopifnot(H_SPLIT == "DEV")
RIDGE <- 60

# xEPA weights per season (LOSO fits from 33: option (c), no 3rd-down split)
BETA <- map(fitd$c$fits, "b")
gsched <- sched |> transmute(season, week, game_id, home_team, away_team, margin = result, home = as.numeric(location != "Neutral"))

week_S <- function(s, w) {
  rows <- which(P$season == s & P$week < w)
  teams <- H$A[[as.character(s)]]$teams; nt <- length(teams); n <- length(rows)
  pos <- factor(P$posteam[rows], teams); def <- factor(P$defteam[rows], teams)
  D <- sparseMatrix(i = rep(seq_len(n), 3), j = c(rep(1L, n), 1L + as.integer(pos), 1L + nt + as.integer(def)),
                    x = c(P$is_home[rows], rep(1, 2 * n)), dims = c(n, 1 + 2 * nt))
  list(rows = rows, nt = nt, D = D[, -(2 + nt)], teams = teams)
}
fe <- function(S, v, w = NULL) fe_season(S, v, w, ridge = RIDGE)

srs <- function(s, w, teams) {
  d <- gsched |> filter(season == s, week < w); nt <- length(teams)
  X <- matrix(0, nrow(d), nt); X[cbind(seq_len(nrow(d)), match(d$home_team, teams))] <- 1; X[cbind(seq_len(nrow(d)), match(d$away_team, teams))] <- -1
  Z <- cbind(d$home, X); A <- crossprod(Z) + diag(c(0, rep(RIDGE / 65, nt)))     # ridge in games (~65 plays per game)
  r <- solve(A, crossprod(Z, d$margin))[-1]; setNames(r - mean(r), teams)
}

week_ratings <- function(s, w, bs = s) {        # bs: season whose LOSO xEPA weights to use
  S <- week_S(s, w); sc <- as.character(s)
  pl <- fe(S, P$epa); plain <- pl$off - pl$def
  wo <- fe(S, BASES$nfelo$v_off)$off; wd <- fe(S, BASES$nfelo$v_def)$def
  vo <- bv$vo; vd <- int_model_vd(bv$vd, vo, S$rows, sc, idelta)
  a <- third_adj(S$rows, sc); vo <- vo + a$off; vd <- vd + a$def
  of <- \(v) fe(S, v, bv$w)$off; df <- \(v) -fe(S, v, bv$w)$def
  M <- cbind(OFF = of(vo), DEF = df(vd), offR = of(vo * in_R), defR = df(vd * in_R),
             sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc), wp = of(vo * wpb) + df(vd * wpb))
  b <- BETA[[as.character(bs)]]
  list(teams = S$teams, plain = setNames(plain, S$teams), def_plain = setNames(pl$def, S$teams), wepa_adj = setNames(wo - wd, S$teams),
       xepa = setNames(as.vector(M[, names(b)] %*% b), S$teams), srs = srs(s, w, S$teams))
}

nf <- read_csv(file.path(PROJ_ROOT, "data", "external", "nfelo", "nfelo_games.csv"), show_col_types = FALSE) |>
  mutate(season = as.integer(substr(game_id, 1, 4))) |> filter(season %in% H_SEASONS) |>
  mutate(game_id = str_replace_all(game_id, c("_LAR(?=_|$)" = "_STL", "_LAC(?=_|$)" = "_SD"))) |> select(game_id, nfelo_live = nfelo_dif_base)
spread <- H$P |> distinct(game_id, spread_line)

# --- scorer: r within season × week bucket, averaged; paired bootstrap over games ------------------------
make_scorer <- function(dat, all_label = "2-17") {
  set.seed(42)
  cells <- dat |> group_by(season, bucket) |> group_split()
  BOOT <- map(cells, \(d) matrix(sample(nrow(d), 1000 * nrow(d), replace = TRUE), 1000))
  cell_r <- function(m, keep) map2(cells, BOOT, \(d, B) {
    if (!keep(d) || anyNA(d[[m]]) || sd(d[[m]]) == 0) return(NULL)        # constant (e.g. week 1 with no prior): no prediction
    list(season = d$season[1], bucket = as.character(d$bucket[1]), r = cor(d[[m]], d$margin), boot = boot_cor_xy(d[[m]], d$margin, B))
  }) |> compact()
  summ <- function(m, keep = \(d) TRUE, label = m) {
    cr <- cell_r(m, keep)
    tb <- tibble(bucket = map_chr(cr, "bucket"), season = map_int(cr, "season"), r = map_dbl(cr, "r"))
    bind_rows(tb |> group_by(bucket) |> summarise(r = mean(r), n_seasons = n(), .groups = "drop"),
              tibble(bucket = all_label, r = mean(tb$r), n_seasons = n_distinct(tb$season))) |> mutate(method = label)
  }
  pair <- function(a, b, keep = \(d) TRUE) {
    A <- cell_r(a, keep); B <- cell_r(b, keep)
    key <- \(x) paste(map_int(x, "season"), map_chr(x, "bucket")); k <- intersect(key(A), key(B))
    A <- A[match(k, key(A))]; B <- B[match(k, key(B))]; bk <- map_chr(A, "bucket")
    map_dfr(c(unique(bk), all_label), function(u) {
      j <- if (u == all_label) seq_along(A) else which(bk == u)
      dbo <- rowMeans(sapply(A[j], `[[`, "boot")) - rowMeans(sapply(B[j], `[[`, "boot"))
      tibble(a, b, bucket = u, d = mean(map_dbl(A[j], "r")) - mean(map_dbl(B[j], "r")), lo = quantile(dbo, .025), hi = quantile(dbo, .975), p = mean(dbo <= 0))
    })
  }
  wide <- function(tab) tab |> select(method, bucket, r) |> mutate(r = round(r, 3)) |>
    pivot_wider(names_from = bucket, values_from = r) |> select(method, any_of(c("1", "2-4", "5-8", "9-12", "13-17", "2-17", "1-17")))
  list(summ = summ, pair = pair, wide = wide)
}
nf_seasons <- \(d) d$season[1] >= 2009
BUCKET <- \(w) cut(w, c(1, 4, 8, 12, 17), labels = c("2-4", "5-8", "9-12", "13-17"))

if (!isTRUE(getOption("weekly_lib"))) {
preds <- map_dfr(H_SEASONS, function(s) {
  wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
  out <- map_dfr(wks, function(w) {
    R <- week_ratings(s, w); g <- gsched |> filter(season == s, week == w)
    hi <- match(g$home_team, R$teams); ai <- match(g$away_team, R$teams)
    g |> mutate(plain = R$plain[hi] - R$plain[ai], wepa_adj = R$wepa_adj[hi] - R$wepa_adj[ai],
                xepa = R$xepa[hi] - R$xepa[ai], srs = R$srs[hi] - R$srs[ai])
  })
  cli::cli_alert_info("{s}: {nrow(out)} games")
  out
}) |> left_join(spread, by = "game_id") |> left_join(nf, by = "game_id") |>
  mutate(bucket = BUCKET(week))
stopifnot(!anyNA(preds$spread_line), !anyNA(preds[c("plain", "wepa_adj", "xepa", "srs")]))

sc <- make_scorer(preds); summ <- sc$summ; pair <- sc$pair
METHODS <- c("plain", "srs", "wepa_adj", "xepa", "spread_line")
tab <- bind_rows(map_dfr(METHODS, summ), summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"),
                 summ("xepa", nf_seasons, "xepa (2009-15)"), summ("spread_line", nf_seasons, "spread_line (2009-15)"))
pairs <- bind_rows(pair("xepa", "plain"), pair("xepa", "srs"), pair("xepa", "wepa_adj"), pair("xepa", "spread_line"),
                   pair("xepa", "nfelo_live", nf_seasons) |> mutate(b = "nfelo_live (2009-15)"),
                   pair("wepa_adj", "nfelo_live", nf_seasons) |> mutate(b = "nfelo_live (2009-15)", a = "wepa_adj"))

cli::cli_h1("Week-by-week harness, DEV (games {nrow(preds)}; weeks 2-17)")
print(sc$wide(tab), width = 200)
cli::cli_h2("Pairwise (Δr = a − b, paired bootstrap over games)")
print(pairs |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
write_parquet(preds, file.path(PROJ_ROOT, "data", "processed", "weekly_preds_dev.parquet"))
write_parquet(bind_rows(tab, pairs |> rename(method = a)), file.path(PROJ_ROOT, "data", "processed", "weekly_scores_dev.parquet"))
cli::cli_alert_success("Wrote weekly_preds_dev.parquet, weekly_scores_dev.parquet")
}
