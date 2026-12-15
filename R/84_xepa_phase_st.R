# =============================================================================
# 84_xepa_phase_st.R
# Two weekly xEPA tests after R/83 (xEPA trails weekly DVOA in weeks 5–8; user,
# 2026-12-12: test on xEPA only, leave wEPA as is).
#
# 1. Phased opponent adjustment. FO's weekly DVOA introduces opponent
#    adjustments in week 4 at 40% and adds 10% a week to full strength after
#    week 10 (FO articles, e.g. 2010 weeks 4, 5, 7). xEPA is fully adjusted from
#    week 2 (ridge 60 plays). After 3–6 games each opponent coefficient rests on
#    a few opponents measured on a few games, so a full adjustment may add noise.
#    Team rating = λ·adjusted + (1 − λ)·unadjusted, columns and weights as xEPA;
#    unadjusted = each team's play-value mean minus the league mean, with the
#    same 60-play ridge. λ:
#      fo     FO's schedule on weeks played: 0 through week 3, 0.4 through 4,
#             +0.1 a week, 1 from week 10
#      K      λ = n/(n + K), n = team games played, K by LOSO on xEPA-alone r
# 2. Special-teams weight. ST plays are pooled in xEPA (R/26); DVOA adds ST as
#    its own unit. Test a separate ST term: team net ST EPA per game (kickoffs,
#    punts, FG, XP; as possession team minus as defending team) through the
#    previous week, shrunk with 2 games toward 0, given its own weight (LOSO).
# Scored: xEPA alone (weeks 2–17), the adopted blend refit with each variant,
# and on the weekly-DVOA games (R/83). DEV 2003–15, rest games out.
# Output: data/processed/xepa_phase_st_dev.parquet (team-week values)
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
OUTF <- file.path(PROJ_ROOT, "data", "processed", "xepa_phase_st_dev.parquet")
f_st <- P$play_type %in% c("kickoff", "punt", "field_goal", "extra_point")

fe_un <- function(S, v, w) {                         # unadjusted means with the same ridge, league-centred
  vv <- v[S$rows]; ww <- if (is.null(w)) rep(1, length(vv)) else w[S$rows]; c0 <- sum(ww * vv) / sum(ww)
  po <- factor(P$posteam[S$rows], S$teams); de <- factor(P$defteam[S$rows], S$teams)
  off <- as.vector(tapply(ww * (vv - c0), po, sum, default = 0) / (tapply(ww, po, sum, default = 0) + RIDGE))
  def <- as.vector(tapply(ww * (vv - c0), de, sum, default = 0) / (tapply(ww, de, sum, default = 0) + RIDGE))
  list(off = off, def = def)
}
if (!file.exists(OUTF)) {
  TW <- map_dfr(sort(unique(G$season)), function(s) {
    sc <- as.character(s); b <- BETA[[sc]]
    wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
    out <- map_dfr(wks, function(w) {
      S <- week_S(s, w)
      Ma <- xepa_cols(S, sc, solver = fe); Mu <- xepa_cols(S, sc, solver = fe_un)
      r <- S$rows[f_st[S$rows]]
      st <- setNames(rep(0, S$nt), S$teams)
      so <- tapply(P$epa[r], factor(P$posteam[r], S$teams), sum, default = 0); sd_ <- tapply(P$epa[r], factor(P$defteam[r], S$teams), sum, default = 0)
      gp <- gsched |> filter(season == s, week < w) |> (\(d) table(factor(c(d$home_team, d$away_team), S$teams)))()
      tibble(season = s, week = w, team = S$teams, adj = as.vector(Ma[, names(b)] %*% b), un = as.vector(Mu[, names(b)] %*% b),
             n = as.vector(gp), st = as.vector((so - sd_) / (as.vector(gp) + 2)))
    })
    cli::cli_alert_info("{s} done"); out })
  write_parquet(TW, OUTF)
}
TW <- read_parquet(OUTF)
k <- \(s, w, t) paste(s, w, t)
tw <- \(col) setNames(TW[[col]], k(TW$season, TW$week, TW$team))
for (col in c("adj", "un", "n", "st")) { v <- tw(col)
  G[[paste0("h_", col)]] <- v[k(G$season, G$week, G$home_team)]; G[[paste0("a_", col)]] <- v[k(G$season, G$week, G$away_team)] }
Gw <- G$week >= 2
d_chk <- max(abs((G$h_adj - G$a_adj - G$xepa)[Gw])); cat(sprintf("max |adjusted − adopted weekly xEPA| = %.2e\n", d_chk)); stopifnot(d_chk < 1e-8)
lam_fo <- function(w) pmin(1, pmax(0, ifelse(w - 1 < 4, 0, 0.4 + 0.1 * (w - 1 - 4))))
phased <- function(lh, la) ifelse(Gw, lh * G$h_adj + (1 - lh) * G$h_un - (la * G$a_adj + (1 - la) * G$a_un), 0)
G$x_fo <- phased(lam_fo(G$week), lam_fo(G$week))
KS <- c(0.5, 1, 2, 4, 8, 16, 32)
XK <- map(KS, \(K) phased(G$h_n / (G$h_n + K), G$a_n / (G$a_n + K))) |> set_names(KS)
G$x_un <- phased(0, 0)
G$st <- ifelse(Gw, G$h_st - G$a_st, 0)

rmean <- function(x, keep) { d <- G[keep & Gw, ]; xx <- x[keep & Gw]
  mean(map_dbl(split(seq_len(nrow(d)), paste(d$season, d$bucket)), \(i) cor(xx[i], d$margin[i]))) }
G$x_K <- 0; kp <- c()
for (s in SEAS) { ir <- map_dbl(XK, \(x) rmean(x, G$season != s)); K <- KS[which.max(ir)]; kp <- c(kp, K); G$x_K[G$season == s] <- XK[[as.character(K)]][G$season == s] }
cat("K picked per held-out season (xEPA alone):", paste(kp, collapse = " "), "\n")
cli::cli_h2("xEPA alone, r by K (all seasons; reference: fully adjusted = K 0)")
print(tibble(K = c(0, KS, Inf), r = c(rmean(G$xepa, TRUE), map_dbl(XK, \(x) rmean(x, TRUE)), rmean(G$x_un, TRUE))) |> mutate(r = round(r, 4)))
G$x_st <- 0                                          # xEPA + separate ST term, weights by LOSO
for (s in SEAS) { tr <- G$season != s & Gw; cf <- lm.fit(cbind(1, G$xepa, G$st)[tr, ], G$margin[tr])$coefficients
  te <- G$season == s; G$x_st[te] <- cbind(G$xepa, G$st)[te, ] %*% cf[2:3] }
cat("ST weight (points per point of net ST EPA per game, all seasons):", round(lm(margin ~ xepa + st, data = G[Gw, ])$coefficients["st"], 3), "\n")

# --- blend refit with each variant (adopted fade, inner LOSO K) -----------------------------------------------
A <- stageA(c("p_xepa", "p2_tot", "qbp")); pre <- A$pred
blend_with <- function(xcol, extra = NULL) {
  X_of <- function(K) { h <- K / (K + G$n); cbind(pre = pre, pre_h = pre * h, xepa = G[[xcol]], xepa_h = G[[xcol]] * h, qbv = G$qbv, qbc = G$qbc,
                                                 if (!is.null(extra)) cbind(st = G[[extra]]), home = G$home) }
  pred <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & G$season != i; b <- G$season == i; cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) })
    X <- X_of(FADE_KS[which.max(inner)]); cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; te <- !tr; kk <- colnames(X) != "home"
    pred[te] <- X[te, kk] %*% cf[kk] }
  pred }
G$blend <- blend_with("xepa"); stopifnot(max(abs(G$blend - stageB_smooth(pre))) < 1e-9)
G$blend_fo <- blend_with("x_fo"); G$blend_K <- blend_with("x_K"); G$blend_st <- blend_with("xepa", "st")
sc <- make_scorer(G, all_label = "1-17")
cli::cli_h2("DEV 2003–15, rest games out (x_ = in-season xEPA alone, weeks 2+)")
XM <- c("xepa", "x_fo", "x_K", "x_un", "x_st"); BM <- c("blend", "blend_fo", "blend_K", "blend_st")
print(sc$wide(bind_rows(map_dfr(XM, sc$summ), map_dfr(BM, sc$summ), sc$summ("spread_line"))), width = 200)
print(bind_rows(map(XM[-1], \(m) sc$pair(m, "xepa")), map(BM[-1], \(m) sc$pair(m, "blend"))) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("2009–15 vs nfelo")
print(sc$wide(bind_rows(map_dfr(BM, \(m) sc$summ(m, nf_seasons, m)), sc$summ("nfelo_live", nf_seasons, "nfelo"))), width = 200)

# --- on the weekly-DVOA games (R/83) --------------------------------------------------------------------------
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
dvk <- setNames(dv$total_dvoa, k(dv$season, dv$through_week, dv$team))
D <- G |> mutate(dvoa = dvk[k(season, week - 1, home_team)] - dvk[k(season, week - 1, away_team)], wepa = wepa_adj) |> filter(!is.na(dvoa))
sd2 <- make_scorer(D, all_label = "2-17")
for (lab in c("2009–15", "2003–15")) { keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Weekly-DVOA games, {lab}")
  print(sd2$wide(map_dfr(c("dvoa", "wepa", XM), \(m) sd2$summ(m, keep, m))), width = 200)
  print(bind_rows(map(XM, \(m) sd2$pair(m, "dvoa", keep))) |> filter(bucket %in% c("5-8", "2-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200) }
