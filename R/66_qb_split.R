# =============================================================================
# 66_qb_split.R
# QB / non-QB split of the team rating (user, walkthrough doc, 2026-12-11;
# backlog item 7). Test only; nothing adopted.
#
# Theory: a QB's level is known from several seasons of his own play (the
# QB model prior), and updates at its own speed as he plays; the rest of the
# team (supporting cast, defense) carries over and updates differently. Today
# the QB is inside two team terms that share one fade (the preseason rating,
# with qbp; xEPA, with qbv/qbc patching starter changes). The split gives the
# QB his own term.
#
# Terms (home − away), weeks 1–17, DEV 2003–15, rest games out (R/46):
#   QBst_K   today's starter's QB value × league dropbacks per team-game.
#            Value = (Σe + K·prior) / (n + K) over his dropbacks this season
#            before the game; e = dropback EPA − opponent's plain defensive
#            FE, centered on the league; prior = QB year-over-year model
#            (R/18, vs league). Week 1: the prior. K from {100, …, 1600}.
#   xNQ_K    this season's xEPA minus its QB part: β_OFF × FE_off(c), c = each
#            dropback's passer value (same K) — the team's offense net of
#            its QBs, plus defense
#   preNQ    preseason rating without the QB: stage A fit of margin on
#            p_nq (s−1 xEPA minus its QB part, QB values at season end,
#            K 400) + p2_nq (same, s−2) + QBpre (the game's starter's prior)
#            + home; preNQ = the p_nq and p2_nq part only
#   Model    margin ~ preNQ + preNQ·h + xNQ + xNQ·h + QBst [+ QBst·h] + qbc + home,
#            h = Kt/(Kt + n); Kt and K picked together by inner LOSO
# Reference: the adopted smooth fade on the same games (K grid {1..16}, and
# with 32 added). In-season ratings are as in the adopted model (plays before
# week w, rest games not removed in-season).
# Output: data/processed/qb_split_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
KQ <- c(100, 200, 400, 800, 1600); KT <- c(1, 2, 4, 8, 16, 32)

prior_of <- function(qb, s) {
  p <- priors$prior[match(paste(qb, s), paste(priors$qb, priors$season))]
  ifelse(is.na(p) & !is.na(qb), rookie_prior(qb, rep(s, length(qb))), p)
}
P_qb <- dbx$qb[match(paste(P$game_id, as.numeric(P$play_id)), paste(dbx$game_id, as.numeric(dbx$play_id)))]
wkP <- P |> distinct(game_id, week)
dbw <- dbx |> inner_join(wkP, by = "game_id") |> left_join(P |> distinct(game_id, posteam, defteam), by = c("game_id", "team" = "posteam"))
cat(sprintf("Dropbacks matched to a P row: %.4f\n", mean(paste(dbx$game_id, as.numeric(dbx$play_id)) %in% paste(P$game_id, as.numeric(P$play_id)))))
st_of <- function(gid, team) starters$qb[match(paste(gid, team), paste(starters$game_id, starters$team))]

# QB values from a set of dropbacks d (with e), shrunk to the season-s prior
qb_vals <- function(d, s, K) d |> group_by(qb) |> summarise(cs = sum(e), cn = n(), .groups = "drop") |>
  mutate(value = (cs + K * prior_of(qb, s)) / (cn + K))
with_e <- function(d, defp) d |> mutate(e = epa - coalesce(defp[defteam], 0)) |> mutate(e = e - mean(e))
qb_part <- function(S, qv, b) {                       # β_OFF × FE_off(c), c = passer value on dropbacks
  c <- numeric(nrow(P)); r <- S$rows; v <- qv$value[match(P_qb[r], qv$qb)]
  c[r] <- coalesce(v, 0); as.vector(b["OFF"] * fe(S, c, bv$w)$off)
}

# --- preseason pieces: s−1 and s−2 without their QB part -------------------------------------------------------------
pre_parts <- function(s0, bs) {                       # season s0's full-season rating minus its QB part (weights of season bs)
  S <- range_S(s0, 1, 99); b <- BETA[[as.character(bs)]]
  M <- xepa_cols(S, as.character(s0), fe_fun = \(v, w) fe(S, v, w)); tot <- as.vector(M[, names(b)] %*% b)
  defp <- setNames(fe(S, P$epa)$def, S$teams)
  d <- dbw |> filter(season == s0, !(game_id %in% REST_GAMES)) |> with_e(defp)
  qv <- qb_vals(d, s0, 400)
  tibble(team = S$teams, tot = tot, qpart = qb_part(S, qv, b), lg_dbpg = nrow(d) / n_distinct(paste(d$game_id, d$team)))
}
PRE <- map_dfr(SEAS, function(s) {
  a <- pre_parts(s - 1, s); b2 <- pre_parts(s - 2, s)
  a |> transmute(season = s, team, p_tot_chk = tot, p_nq = tot - qpart, p_q = qpart, lg_prev = lg_dbpg) |>
    left_join(b2 |> transmute(team, p2_nq = tot - qpart), by = "team")
})
pd <- function(v) { h <- G |> select(season, team = home_team) |> left_join(PRE, by = c("season", "team"))
  a <- G |> select(season, team = away_team) |> left_join(PRE, by = c("season", "team")); coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
for (v in c("p_tot_chk", "p_nq", "p_q", "p2_nq")) G[[v]] <- pd(v)
cat(sprintf("Check: r(p_tot recomputed, p_xepa) = %.4f; sd p_nq %.2f, sd p_q %.2f\n", cor(G$p_tot_chk, G$p_xepa), sd(G$p_nq), sd(G$p_q)))
lgp <- PRE |> distinct(season, lg_prev) |> group_by(season) |> summarise(lg_prev = mean(lg_prev))
G$lg_prev <- lgp$lg_prev[match(G$season, lgp$season)]
G$QBpre <- (coalesce(prior_of(st_of(G$game_id, G$home_team), G$season), 0) - coalesce(prior_of(st_of(G$game_id, G$away_team), G$season), 0)) * G$lg_prev

# --- in-season pieces, weeks 2+ -----------------------------------------------------------------------------------------
INS <- map_dfr(SEAS, function(s) {
  wks <- sort(unique(G$week[G$season == s])); wks <- wks[wks >= 2]
  out <- map_dfr(wks, function(w) {
    R <- week_ratings(s, w); S <- week_S(s, w); b <- BETA[[as.character(s)]]
    d <- dbw |> filter(season == s, week < w) |> with_e(R$def_plain)
    lg_dbpg <- nrow(d) / n_distinct(paste(d$game_id, d$team))
    g <- G |> filter(season == s, week == w) |> select(game_id, home_team, away_team)
    hi <- match(g$home_team, R$teams); ai <- match(g$away_team, R$teams)
    x <- g |> transmute(game_id, xepa_chk = R$xepa[hi] - R$xepa[ai])
    for (K in KQ) {
      qv <- qb_vals(d, s, K); qp <- qb_part(S, qv, b)
      sv <- function(team) { st <- st_of(g$game_id, team); v <- qv$value[match(st, qv$qb)]; coalesce(v, prior_of(st, s), 0) }
      x[[paste0("xNQ_", K)]] <- (R$xepa[hi] - qp[hi]) - (R$xepa[ai] - qp[ai])
      x[[paste0("QBst_", K)]] <- (sv(g$home_team) - sv(g$away_team)) * lg_dbpg
    }
    x
  })
  cli::cli_alert_info("{s} done"); out
})
G <- G |> left_join(INS, by = "game_id")
for (K in KQ) { G[[paste0("xNQ_", K)]] <- coalesce(G[[paste0("xNQ_", K)]], 0)
  G[[paste0("QBst_", K)]] <- coalesce(G[[paste0("QBst_", K)]], G$QBpre) }            # week 1: the prior
cat(sprintf("Check: r(xepa recomputed, stored) = %.4f (weeks 2+)\n", cor(G$xepa_chk, G$xepa, use = "complete")))

# --- stage A, split ------------------------------------------------------------------------------------------------------
loso_part <- function(X, keep) {                       # LOSO fit of margin ~ X + home; prediction from the 'keep' terms only
  pred <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s; te <- G$season == s
    cf <- lm.fit(cbind(as.matrix(G[tr, X]), home = G$home[tr]), G$margin[tr])$coefficients
    pred[te] <- as.matrix(G[te, keep, drop = FALSE]) %*% cf[keep] }
  list(pred = pred, coef = round(lm.fit(cbind(as.matrix(G[, X]), home = G$home), G$margin)$coefficients, 3))
}
A0 <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A0$pred
AS <- loso_part(c("p_nq", "p2_nq", "QBpre"), c("p_nq", "p2_nq")); G$preNQ <- AS$pred
AQ <- loso_part(c("p_nq", "p2_nq", "QBpre"), c("p_nq", "p2_nq", "QBpre")); G$pre_split <- AQ$pred
cat("Stage A, current:", paste(names(A0$coef), A0$coef, collapse = " "), "\n")
cat("Stage A, split:  ", paste(names(AS$coef), AS$coef, collapse = " "), "\n")

# --- weekly models, nested choice of (Kt, K) --------------------------------------------------------------------------
X_split <- function(Kt, K, qfade) { h <- Kt / (Kt + G$n); q <- G[[paste0("QBst_", K)]]; x <- G[[paste0("xNQ_", K)]]
  X <- cbind(pre = G$preNQ, pre_h = G$preNQ * h, x = x, x_h = x * h, q = q, qbc = G$qbc, home = G$home)
  if (qfade) X <- cbind(X, q_h = q * h); X }
X_cur <- function(Kt) { h <- Kt / (Kt + G$n)
  cbind(pre = G$pre, pre_h = G$pre * h, x = G$xepa, x_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
nested <- function(grid, Xf) {                         # grid: list of argument lists; picks by inner LOSO r
  pred <- numeric(nrow(G)); picks <- character(0)
  for (s in SEAS) { tr <- G$season != s
    inner <- map_dbl(grid, function(a) { X <- do.call(Xf, a); mean(map_dbl(setdiff(SEAS, s), function(i) {
      fit <- tr & G$season != i; t2 <- G$season == i; cf <- lm.fit(X[fit, ], G$margin[fit])$coefficients
      cor(X[t2, ] %*% cf, G$margin[t2]) })) })
    j <- which.max(inner); X <- do.call(Xf, grid[[j]]); cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients
    te <- G$season == s; pred[te] <- X[te, colnames(X) != "home"] %*% cf[colnames(X) != "home"]
    picks <- c(picks, paste(unlist(grid[[j]]), collapse = "/")) }
  list(pred = pred, picks = table(picks))
}
g_cur16 <- map(c(1, 2, 4, 8, 16), \(k) list(Kt = k)); g_cur32 <- map(KT, \(k) list(Kt = k))
g_split <- function(qf) unlist(map(KT, \(kt) map(KQ, \(k) list(Kt = kt, K = k, qfade = qf))), recursive = FALSE)
M <- list(cur = nested(g_cur16, X_cur), cur32 = nested(g_cur32, X_cur),
          split = nested(g_split(FALSE), X_split), split_qfade = nested(g_split(TRUE), X_split))
for (m in names(M)) { G[[m]] <- M[[m]]$pred; cat(m, "picks:", paste(names(M[[m]]$picks), M[[m]]$picks, sep = "×", collapse = " "), "\n") }
best <- names(which.max(M$split$picks)) |> strsplit("/") |> unlist() |> as.numeric()
cf <- lm.fit(X_split(best[1], best[2], FALSE), G$margin)$coefficients
cat(sprintf("Split, full fit at Kt %g, K %g: %s\n", best[1], best[2], paste(names(cf), round(cf, 3), collapse = " ")))

sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(sc$summ("cur", label = "current (adopted)"), sc$summ("cur32", label = "current, Kt up to 32"),
                 sc$summ("split", label = "QB split"), sc$summ("split_qfade", label = "QB split, QB weight fades"),
                 sc$summ("pre", label = "preseason, current"), sc$summ("pre_split", label = "preseason, split"),
                 sc$summ("spread_line", label = "spread"))
cli::cli_h2("DEV 2003–15, rest games out: r by week bucket")
print(sc$wide(tab), width = 200)
cli::cli_h2("Paired differences vs the current model")
print(bind_rows(sc$pair("split", "cur"), sc$pair("split_qfade", "cur"), sc$pair("cur32", "cur"), sc$pair("split", "cur32"),
                sc$pair("pre_split", "pre")) |>
        filter(bucket %in% c("1", "2-4", "5-8", "9-12", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(G |> select(season, week, game_id, margin, n, pre, preNQ, pre_split, cur, cur32, split, split_qfade,
                          starts_with("QBst_"), starts_with("xNQ_"), p_nq, p_q, p2_nq, QBpre),
              file.path(PROJ_ROOT, "data", "processed", paste0("qb_split_dev", QB_TAG, ".parquet")))
