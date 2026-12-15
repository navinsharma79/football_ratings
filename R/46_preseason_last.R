# =============================================================================
# 46_preseason_last.R
# Preseason model, piece 1 (user plan, 2026-12-09): a better "last season".
# The current prior (37_weekly_prior.R) is t's full-season xEPA rating in
# s−1, one coefficient per week bucket (+ the QB preseason term qbp).
# Theory:
#   side   offense carries over more than defense (year-to-year r 0.43 vs
#          0.28), so last season's offense and defense get separate weights
#          (each regresses to the mean at its own rate)
#   two    one season is a noisy sample of a team; the season before adds
#          information about what persists (s−2 rating, own weight)
#   late   the second half of s−1 is closer in time to s (rookies developed,
#          injuries, coaching changes already in place): weeks 9+ of s−1 as
#          its own term next to the full season
#   all    side + two + late
# No market inputs (user, 2026-12-09). Ratings: xEPA (canonical, weekly
# harness FE with ridge 60), weights BETA[[s]] (LOSO, never fitted on s).
# Two stages (a first try fitted the prior terms per week bucket: week 1 has
# ~200 games, so the weights were unstable):
#   A  preseason rating: margin ~ preseason terms + home on ALL games of the
#      other seasons (LOSO), i.e. the best pre-week-1 prediction of season s
#   B  weekly blend as in 37, with the preseason rating as one term:
#      margin ~ xepa + qbv + qbc + pre + home per week bucket, LOSO
# Scored on 2003-15 (s−2 needs 2001).
# Output: data/processed/preseason_last_dev.parquet
# Rest games (adopted 2026-12-11, R/61–65): games in which a team rested its
# starters (rest_filter_dev.parquet) are left out of G (fitting and scoring),
# and their plays are left out of the s−1 / s−2 ratings. G$p_xepa is then the
# s−1 rating recomputed here (identical to the stored one without the filter).
# options(preseason_rest_filter = FALSE) before sourcing reproduces the
# earlier results (all games).
# QB terms (adopted 2026-12-11, R/74): qbv and qbp come from the QB model on
# QB xEPA per dropback (qb_model_x_games_dev.parquet) in place of the R/36 /
# R/37 values; qbc is unchanged. options(preseason_qb_model = "old") before
# sourcing reproduces the earlier QB terms. A QB prior swap (_qb_prior_swap.R,
# R/69 tests) keeps that test's own terms; an output tag alone (R/78) does not.
# Home-field terms (adopted 2026-12-15, R/96-97): bye, West Coast early kickoff,
# cold and division (_home_terms.R) sit on top of the smooth blend, ridge-shrunk.
# options(home_terms = FALSE) before sourcing reproduces the blend without them.
# Library use: options(preseason_lib = TRUE) gives G (with p_off, p_def,
# p_tot, p2_tot, pl_tot, n), PRI, stageA(), stageB(), stageB_smooth() (the adopted
# blend) without running the tests.
# =============================================================================

options(weekly_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "35_weekly_harness.R"))
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_qb_prior_swap.R"))

G <- read_parquet(file.path(PROJ_ROOT, "data", "processed", paste0("weekly_prior_dev", QB_TAG, ".parquet"))) |> filter(season >= 2003)
SEAS <- sort(unique(G$season))
QB_MODEL <- getOption("preseason_qb_model", "x")
if (QB_MODEL == "x" && is.null(getOption("qb_prior_file"))) {             # adopted QB model (R/74)
  .gx <- read_parquet(file.path(PROJ_ROOT, "data", "processed", paste0("qb_model_x_games_dev", getOption("qb_model_x_tag", ""), ".parquet")))
  .m <- match(G$game_id, .gx$game_id); stopifnot(!anyNA(.m))
  G$qbv <- .gx$qbv_x[.m]; G$qbp <- .gx$qbp_x[.m]; rm(.gx, .m)
  cli::cli_alert_info("QB terms: R/74 model (QB xEPA per dropback)")
}
REST_FILTER <- getOption("preseason_rest_filter", TRUE)
REST_GAMES <- if (isTRUE(REST_FILTER)) read_parquet(file.path(PROJ_ROOT, "data", "processed", "rest_filter_dev.parquet")) |>
  filter(rest) |> distinct(game_id) |> pull(game_id) else character(0)

range_S <- function(s, lo, hi) {                       # plays of season s in weeks [lo, hi)
  rows <- which(P$season == s & P$week >= lo & P$week < hi & !(P$game_id %in% REST_GAMES))
  teams <- H$A[[as.character(s)]]$teams; nt <- length(teams); n <- length(rows)
  pos <- factor(P$posteam[rows], teams); def <- factor(P$defteam[rows], teams)
  D <- sparseMatrix(i = rep(seq_len(n), 3), j = c(rep(1L, n), 1L + as.integer(pos), 1L + nt + as.integer(def)),
                    x = c(P$is_home[rows], rep(1, 2 * n)), dims = c(n, 1 + 2 * nt))
  list(rows = rows, nt = nt, D = D[, -(2 + nt)], teams = teams)
}
parts <- function(s, lo, hi, bs) {                     # offense part, defense part, total of t's xEPA rating
  S <- range_S(s, lo, hi); M <- xepa_cols(S, as.character(s), solver = fe); b <- BETA[[as.character(bs)]]
  off <- b["OFF"] * M[, "OFF"]; tot <- as.vector(M[, names(b)] %*% b)
  tibble(team = S$teams, off = as.vector(off), def = tot - as.vector(off), tot = tot)
}
PRI <- map_dfr(SEAS, function(s) {
  f1 <- parts(s - 1, 1, 99, s); f2 <- parts(s - 2, 1, 99, s); l1 <- parts(s - 1, 9, 99, s)
  f1 |> rename(p_off = off, p_def = def, p_tot = tot) |>
    left_join(f2 |> select(team, p2_tot = tot), by = "team") |> left_join(l1 |> select(team, pl_tot = tot), by = "team") |> mutate(season = s)
})
cat(sprintf("Check: p_tot vs stored p_xepa prior (home - away), r = %.4f\n",
  { h <- G |> select(season, home_team) |> left_join(PRI, by = c("season", "home_team" = "team")); a <- G |> select(season, away_team) |> left_join(PRI, by = c("season", "away_team" = "team"))
    cor(coalesce(h$p_tot, 0) - coalesce(a$p_tot, 0), G$p_xepa) }))
cat("Year-to-year r (team ratings): ")
yy <- PRI |> left_join(PRI |> transmute(season = season - 1, team, nxt = p_tot, nxt_off = p_off, nxt_def = p_def), by = c("season", "team")) |> filter(!is.na(nxt))
cat(sprintf("total %.3f, offense %.3f, defense %.3f; s-2 to s %.3f; late half to next season %.3f\n",
  cor(yy$p_tot, yy$nxt), cor(yy$p_off, yy$nxt_off), cor(yy$p_def, yy$nxt_def), cor(yy$p2_tot, yy$nxt, use = "complete"), cor(yy$pl_tot, yy$nxt)))

dif <- function(v) { h <- G |> select(season, team = home_team) |> left_join(PRI, by = c("season", "team")); a <- G |> select(season, team = away_team) |> left_join(PRI, by = c("season", "team"))
  coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }        # expansion team without history: average
for (v in c("p_off", "p_def", "p_tot", "p2_tot", "pl_tot")) G[[v]] <- dif(v)
if (isTRUE(REST_FILTER)) G$p_xepa <- G$p_tot           # s−1 rating without rest-game plays

INS <- c("xepa", "qbv", "qbc")
lm_cf <- function(i, X) lm.fit(cbind(as.matrix(G[i, X, drop = FALSE]), home = G$home[i]), G$margin[i])$coefficients
stageA <- function(X) {                                 # preseason rating (home - away), LOSO over seasons
  pred <- numeric(nrow(G))
  for (s in SEAS) { te <- which(G$season == s); cf <- lm_cf(which(G$season != s), X); pred[te] <- as.matrix(G[te, X, drop = FALSE]) %*% cf[X] }
  list(pred = pred, coef = round(lm_cf(seq_len(nrow(G)), X), 3))
}
stageB <- function(pre) {                               # weekly blend: in-season terms + the preseason rating, per bucket
  G$pre <- pre; pred <- numeric(nrow(G))
  for (bk in levels(G$bucket)) { Xb <- if (bk == "1") "pre" else c(INS, "pre")
    for (s in SEAS) { te <- which(G$bucket == bk & G$season == s); cf <- lm.fit(cbind(as.matrix(G[which(G$bucket == bk & G$season != s), Xb]), home = G$home[G$bucket == bk & G$season != s]), G$margin[G$bucket == bk & G$season != s])$coefficients
      pred[te] <- as.matrix(G[te, Xb, drop = FALSE]) %*% cf[Xb] } }
  pred
}
# adopted blend (user, 2026-12-09; tested in R/49): one model over weeks 1-17,
#   margin ~ pre + pre·h(n) + xepa + xepa·h(n) + qbv + qbc + home, h = K/(K + n),
#   n = games played before this one, K by inner LOSO over the other seasons
gp_ <- bind_rows(G |> transmute(game_id, season, week, team = home_team), G |> transmute(game_id, season, week, team = away_team)) |>
  group_by(season, team) |> arrange(week, .by_group = TRUE) |> mutate(n = row_number() - 1) |> ungroup()
G$n <- (gp_$n[match(paste(G$game_id, G$home_team), paste(gp_$game_id, gp_$team))] + gp_$n[match(paste(G$game_id, G$away_team), paste(gp_$game_id, gp_$team))]) / 2
if (isTRUE(REST_FILTER)) {                             # after n: games played still counts rest games
  cli::cli_alert_info("Rest filter on: {sum(G$game_id %in% REST_GAMES)} rest games left out of G")
  G <- G |> filter(!(game_id %in% REST_GAMES))
}
FADE_KS <- c(1, 2, 4, 8, 16)
HOME_TERMS_ON <- isTRUE(getOption("home_terms", TRUE))
source(file.path(PROJ_ROOT, "R", "_home_terms.R"))
G <- bind_cols(G, as_tibble(home_terms(G$game_id)))
TERM_LAM <- c(0, 30, 100, 300, 1000, 3000, 1e4, 1e5)    # ridge on the terms (scaled to sd 1), by inner LOSO squared error
# terms: columns of D added at the game level; K is picked on the blend without them (as tested in R/96-97).
# The prediction leaves out the home constant (same for every game within a season, apart from neutral sites).
stageB_smooth <- function(pre, D = G, seas = SEAS, terms = if (HOME_TERMS_ON) HOME_TERMS else character(0), coefs = FALSE) {
  X_of <- function(K) { h <- K / (K + D$n); cbind(pre = pre, pre_h = pre * h, xepa = D$xepa, xepa_h = D$xepa * h, qbv = D$qbv, qbc = D$qbc, home = D$home) }
  np <- length(terms); sdt <- if (np) map_dbl(terms, \(v) sd(D[[v]])) else numeric(0)
  XT <- if (np) sapply(seq_len(np), \(j) as.numeric(D[[terms[j]]]) / sdt[j]) else NULL; if (np) colnames(XT) <- terms
  pred <- numeric(nrow(D)); CF <- list()
  for (s in seas) { tr <- D$season != s; te <- D$season == s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(seas, s), function(i) {
      a <- tr & D$season != i; b <- D$season == i; cf <- lm.fit(X[a, ], D$margin[a])$coefficients; cor(X[b, ] %*% cf, D$margin[b]) })) })
    K <- FADE_KS[which.max(inner)]; X <- X_of(K); lam <- 0
    if (!np) cf <- lm.fit(X[tr, ], D$margin[tr])$coefficients else {
      X <- cbind(X, XT); pen <- c(rep(0, ncol(X) - np), rep(1, np))
      XX <- map(split(which(tr), D$season[tr]), \(i) list(A = crossprod(X[i, ]), b = crossprod(X[i, ], D$margin[i])))
      A <- reduce(map(XX, "A"), `+`); b <- reduce(map(XX, "b"), `+`); fit <- \(A, b, l) as.vector(solve(A + diag(pen * l), b))
      mse <- map_dbl(TERM_LAM, \(l) mean(map_dbl(setdiff(seas, s), \(i) { q <- XX[[as.character(i)]]; v <- D$season == i
        mean((D$margin[v] - X[v, ] %*% fit(A - q$A, b - q$b, l))^2) })))
      lam <- TERM_LAM[which.min(mse)]; cf <- setNames(fit(A, b, lam), colnames(X)) }
    k <- colnames(X) != "home"; pred[te] <- X[te, k] %*% cf[k]
    cp <- cf; if (np) cp[terms] <- cf[terms] / sdt; CF[[as.character(s)]] <- c(K = K, lam = lam, cp) }
  if (coefs) list(pred = pred, coef = do.call(rbind, CF)) else pred
}

if (!isTRUE(getOption("preseason_lib"))) {
SPECS <- list(base = c("p_xepa", "qbp"), side = c("p_off", "p_def", "qbp"), two = c("p_xepa", "p2_tot", "qbp"),
              late = c("p_xepa", "pl_tot", "qbp"), all = c("p_off", "p_def", "p2_tot", "pl_tot", "qbp"))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A (preseason rating) coefficients, all seasons")
print(bind_rows(map(FA, \(f) as_tibble(as.list(f$coef))), .id = "spec"))
for (n in names(SPECS)) { G[[paste0("pre_", n)]] <- FA[[n]]$pred; G[[n]] <- stageB(FA[[n]]$pred) }
G$old_blend <- G$xepa_full                              # 37's per-bucket prior fit, for reference

sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(map_dfr(c(paste0("pre_", names(SPECS)), names(SPECS), "old_blend", "spread_line"), sc$summ),
                 sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"), sc$summ("base", nf_seasons, "base (2009-15)"))
cli::cli_h1("Preseason piece 1: last season, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(tab), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")),
                   map(setdiff(names(SPECS), "base"), \(n) sc$pair(n, "base")), sc$pair("base", "old_blend"))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(G, file.path(PROJ_ROOT, "data", "processed", paste0("preseason_last_dev", QB_TAG, ".parquet")))
cli::cli_alert_success("Wrote preseason_last_dev.parquet")
}
