# =============================================================================
# 53_xepa_sample.R
# Sample-dependent xEPA inputs (user, 2026-12-10; design principle 2026-12-09:
# inputs earn weight as the sample grows). DEV 2003-15, weeks 1-17, inside
# the adopted smooth fade (R/46 stageB_smooth): each candidate F enters as
# F + F·h(n), h = K/(K + n), so its weight can be large early and fade (or
# grow). Features from the plays before week w of season s (as R/35):
#   sr      opp-adjusted success rate, net (offense − defense allowed).
#           Theory: success rate is less noisy than EPA per play, so it
#           should carry more weight in small samples.
#   blow    xEPA with blowout plays (wp < 10% or > 90%) at weight 0.5, minus
#           xEPA. Theory: blowouts distort a small sample more.
#   close   xEPA with only close-state plays (wp 25-75%) at full weight,
#           others 0.5, minus xEPA (a close-game premium).
#   drive   xEPA per drive (sum of play values per offensive drive, each
#           drive weighted equally, opp-adjusted), net.
#   cpoe    opp-adjusted CPOE, net (2006-15 only; option 3's in-season test).
# Base = adopted model (two-season preseason rating + xEPA + qbv + qbc, smooth
# fade). K by inner LOSO for every variant.
# Output: data/processed/xepa_sample_features_dev.parquet, xepa_sample_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
t0 <- Sys.time()

# --- per-play inputs ----------------------------------------------------------------------------------------
w_sc <- as.numeric(is_scrim & !is.na(P$success) & bv$w > 0)
suc <- coalesce(as.numeric(P$success), 0)
m_blow <- ifelse(gs_state %in% c("trail_big", "lead_big"), 0.5, 1)
m_close <- ifelse(gs_state == "close", 1, 0.5)
drv_key <- paste(P$game_id, P$posteam, P$fixed_drive)
in_drv <- is_scrim & has_pos & !is.na(P$fixed_drive) & bv$w > 0
cp_w <- as.numeric(f_pa & !is.na(P$cpoe) & bv$w > 0); cp_v <- coalesce(P$cpoe, 0) / 100
stopifnot(length(drv_key) == nrow(P))

week_feats <- function(s, w) {
  S <- week_S(s, w); sc <- as.character(s); b <- BETA[[sc]]
  xr <- \(mult) { M <- xepa_cols(S, sc, solver = \(S2, v, wt) fe(S2, v, wt * mult)); as.vector(M[, names(b)] %*% b) }
  xe <- xr(1); xb <- xr(m_blow); xc <- xr(m_close)
  f_sr <- fe(S, suc, w_sc); sr <- f_sr$off - f_sr$def
  x <- xepa_values(S$rows, sc); r <- S$rows; k <- in_drv[r]
  key <- drv_key[r]; ndrv <- ave(as.numeric(k), key, FUN = sum)
  so <- ave(ifelse(k, x$vo[r], 0), key, FUN = sum); sd_ <- ave(ifelse(k, x$vd[r], 0), key, FUN = sum)
  vo <- vd <- wd <- numeric(nrow(P)); vo[r] <- so; vd[r] <- sd_; wd[r] <- ifelse(k, 1 / pmax(ndrv, 1), 0)
  drive <- fe(S, vo, wd)$off - fe(S, vd, wd)$def
  cp <- if (s >= 2006 && sum(cp_w[r]) > 50) { f <- fe(S, cp_v, cp_w); f$off - f$def } else rep(0, S$nt)
  tibble(season = s, week = w, team = S$teams, xe, sr, blow = xb - xe, close = xc - xe, drive, cpoe = cp)
}
SW <- G |> filter(week >= 2) |> distinct(season, week) |> arrange(season, week)
FT <- map2_dfr(SW$season, SW$week, function(s, w) { if (w == SW$week[SW$season == s][1]) cli::cli_alert_info("{s} ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)"); week_feats(s, w) })
write_parquet(FT, file.path(PROJ_ROOT, "data", "processed", "xepa_sample_features_dev.parquet"))

FV <- c("xe", "sr", "blow", "close", "drive", "cpoe")
dj <- function(side) G |> select(season, week, team = all_of(side)) |> left_join(FT, by = c("season", "week", "team"))
h <- dj("home_team"); a <- dj("away_team")
for (v in FV) G[[paste0("f_", v)]] <- coalesce(h[[v]] - a[[v]], 0)             # week 1: no current-season data
cat(sprintf("Check: r(recomputed xEPA, stored xEPA), weeks 2-17 = %.4f\n", cor(G$f_xe[G$week >= 2], G$xepa[G$week >= 2])))
cat("Feature correlations with xEPA (weeks 2-17, game differences):\n")
print(round(cor(as.matrix(G[G$week >= 2, paste0("f_", FV)])), 3))

# --- smooth fade with extra terms -----------------------------------------------------------------------------
smooth_x <- function(pre, extra, D = G, seas = SEAS) {
  X_of <- function(K) { h <- K / (K + D$n)
    X <- cbind(pre = pre, pre_h = pre * h, xepa = D$xepa, xepa_h = D$xepa * h, qbv = D$qbv, qbc = D$qbc)
    for (e in extra) X <- cbind(X, D[[e]], D[[e]] * h) |> `colnames<-`(c(colnames(X), e, paste0(e, "_h")))
    cbind(X, home = D$home) }
  pred <- numeric(nrow(D)); Ks <- c()
  for (s in seas) { tr <- D$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(seas, s), function(i) {
      a <- tr & D$season != i; b <- D$season == i; cf <- lm.fit(X[a, ], D$margin[a])$coefficients; cor(X[b, ] %*% cf, D$margin[b]) })) })
    K <- FADE_KS[which.max(inner)]; Ks <- c(Ks, K); X <- X_of(K); cf <- lm.fit(X[tr, ], D$margin[tr])$coefficients; te <- D$season == s
    pred[te] <- X[te, colnames(X) != "home"] %*% cf[colnames(X) != "home"] }
  K <- as.numeric(names(which.max(table(Ks)))); X <- X_of(K); cf <- lm.fit(X, D$margin)$coefficients
  list(pred = pred, K = Ks, cf = cf, Kmode = K)
}
weight_at <- function(fit, e, ns = c(1, 3, 7, 12, 15)) { h <- fit$Kmode / (fit$Kmode + ns); setNames(round(fit$cf[e] + fit$cf[paste0(e, "_h")] * h, 3), paste0("n", ns)) }

B2 <- c("p_xepa", "p2_tot", "qbp")
pre <- stageA(B2)$pred
SPECS <- list(base = character(), sr = "f_sr", blow = "f_blow", close = "f_close", drive = "f_drive", all4 = c("f_sr", "f_blow", "f_close", "f_drive"))
FIT <- map(SPECS, \(e) smooth_x(pre, e))
for (n in names(SPECS)) G[[paste0("m_", n)]] <- FIT[[n]]$pred
stopifnot(abs(cor(G$m_base, stageB_smooth(pre)) - 1) < 1e-8)
cli::cli_h2("Fitted weights by games played (full-data fit at the modal K; points per unit of the game difference)")
for (n in setdiff(names(SPECS), "base")) for (e in SPECS[[n]]) cat(sprintf("%-6s %-8s K %2d  %s\n", n, e, FIT[[n]]$Kmode, paste(names(weight_at(FIT[[n]], e)), weight_at(FIT[[n]], e), sep = "=", collapse = " ")))
cat(sprintf("Feature sd (weeks 2-17): %s\n", paste(FV, round(map_dbl(paste0("f_", FV), \(v) sd(G[[v]][G$week >= 2])), 4), sep = "=", collapse = " ")))
cat(sprintf("K picks: %s\n", paste(names(FIT), map_chr(FIT, \(f) paste(f$K, collapse = "/")), sep = ": ", collapse = "; ")))

sc <- make_scorer(G, all_label = "1-17")
M <- paste0("m_", names(SPECS))
cli::cli_h1("Sample-dependent xEPA inputs, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(bind_rows(map_dfr(M, sc$summ), sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"))), width = 200)
print(bind_rows(map(setdiff(M, "m_base"), \(m) sc$pair(m, "m_base"))) |> filter(bucket != "1") |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)

# --- CPOE in-season, 2006-15 ---------------------------------------------------------------------------------
D6 <- G |> filter(season >= 2006); S6 <- sort(unique(D6$season)); pre6 <- pre[G$season >= 2006]
F6 <- list(base = smooth_x(pre6, character(), D6, S6), cpoe = smooth_x(pre6, "f_cpoe", D6, S6), sr_cpoe = smooth_x(pre6, c("f_sr", "f_cpoe"), D6, S6))
for (n in names(F6)) D6[[paste0("c_", n)]] <- F6[[n]]$pred
cat(sprintf("CPOE weights by games played: %s\n", paste(names(weight_at(F6$cpoe, "f_cpoe")), weight_at(F6$cpoe, "f_cpoe"), sep = "=", collapse = " ")))
sc6 <- make_scorer(D6, all_label = "1-17")
cli::cli_h1("CPOE in-season, DEV 2006-15 (games {nrow(D6)})")
print(sc6$wide(map_dfr(paste0("c_", names(F6)), sc6$summ)), width = 200)
print(bind_rows(sc6$pair("c_cpoe", "c_base"), sc6$pair("c_sr_cpoe", "c_base")) |> filter(bucket != "1") |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)

write_parquet(G |> select(game_id, season, week, bucket, n, margin, home, starts_with("f_"), starts_with("m_")),
              file.path(PROJ_ROOT, "data", "processed", "xepa_sample_dev.parquet"))
cli::cli_alert_success("Wrote xepa_sample_dev.parquet ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")
saveRDS(XEPA_R, file.path(PROJ_ROOT, "data", "processed", "xepa_canonical_ratings_dev.rds"))   # for R/54's comparison
