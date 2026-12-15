# =============================================================================
# 92_deep_share.R
# Early-season deep-pass share as its own signal (R/89b lead; user asked for
# the test 2026-12-12).
#
# Football logic: a team that throws deep a lot early is showing something its
# results haven't caught up with yet: QB arm and confidence, receivers who get
# separation, protection that holds, a play-caller who trusts all three. R/89b:
# weeks 2–8, margin ~ xEPA + mix differences, deep-pass share +18.8 per unit
# (p 0.10); pass share and outside-run share ≈ 0.
#
# Feature: offense deep share so far this season (weeks before the game),
# home − away, shrunk toward the league rate by k pseudo-plays (empirical
# Bayes from the spread of full-season team rates). nflfastR has no
# pass_length before 2006, so everything here is 2006–15 (base refit on the
# same seasons).
#   att    deep / pass attempts with a known length (aggressiveness per throw)
#   play   deep / scrimmage plays (R/89b's definition)
#   def    deep share the defense faces (theory unclear; diagnostic only)
# Blend: the adopted smooth fade (pre, pre·h, xepa, xepa·h, qbv, qbc, home;
# h = K/(K + n), K by inner LOSO) plus
#   fade   deep·h only (signal that dies out as games accumulate)
#   both   deep + deep·h (the fit decides how much persists)
# Also xEPA plus deep (LOSO lm per season, weeks 2–17) vs xEPA alone, and the
# deep coefficient by fold. Everything DEV; weekly ratings unchanged.
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
DS <- 2006:2015
stopifnot(all(G$season %in% SEAS), max(SEAS) <= 2015)

# --- deep share by team-week ------------------------------------------------------------------------------------
pl <- coalesce(P$pass_length, "")
cov <- tibble(season = P$season, pass = pt == "pass" & is_scrim, known = pl %in% c("short", "deep")) |>
  filter(pass) |> group_by(season) |> summarise(known = mean(known))
cli::cli_h2("pass_length known, share of pass plays by season"); print(cov |> mutate(known = round(known, 3)), n = Inf)

pw <- tibble(season = P$season, week = P$week, off = P$posteam, def = P$defteam, scrim = is_scrim,
             att = pt == "pass" & is_scrim & pl %in% c("short", "deep"), deep = pt == "pass" & is_scrim & pl == "deep") |>
  filter(season %in% DS, scrim)
tw_off <- pw |> group_by(season, week, team = off) |> summarise(deep = sum(deep), att = sum(att), plays = n(), .groups = "drop")
tw_def <- pw |> group_by(season, week, team = def) |> summarise(deep = sum(deep), att = sum(att), plays = n(), .groups = "drop")

# empirical-Bayes pseudo-count from full-season rates: k = p(1-p)/σ²_true
eb_k <- function(tw, den) { f <- tw |> group_by(season, team) |> summarise(d = sum(deep), n = sum(.data[[den]]), .groups = "drop") |>
    group_by(season) |> mutate(p = sum(d) / sum(n), r = d / n) |> ungroup()
  v_true <- var(f$r - f$p) - mean(f$p * (1 - f$p) / f$n)
  mean(f$p * (1 - f$p)) / v_true }
K_EB <- c(att = eb_k(tw_off, "att"), play = eb_k(tw_off, "plays"), def = eb_k(tw_def, "att"))
cli::cli_alert_info("EB pseudo-counts k: {paste(names(K_EB), round(K_EB), sep = ' = ', collapse = ', ')}")

to_date <- function(tw, den, k) {      # share through week w − 1, for every scheduled week ≥ 2
  map_dfr(DS, function(s) { d <- tw |> filter(season == s); lg <- sum(d$deep) / sum(d[[den]])
    wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
    map_dfr(wks, \(w) d |> filter(week < w) |> group_by(team) |> summarise(dp = sum(deep), n = sum(.data[[den]]), .groups = "drop") |>
      mutate(x = (dp + k * lg) / (n + k) - lg, raw = dp / n - lg, season = s, week = w)) })
}
FEAT <- list(att = to_date(tw_off, "att", K_EB[["att"]]), play = to_date(tw_off, "plays", K_EB[["play"]]),
             def = to_date(tw_def, "att", K_EB[["def"]]))

D <- G |> filter(season %in% DS) |> mutate(wepa = wepa_adj,
  dvoa = DVK[gkey(season, week - 1, home_team)] - DVK[gkey(season, week - 1, away_team)])
for (nm in names(FEAT)) { f <- FEAT[[nm]]; v <- setNames(f$x, gkey(f$season, f$week, f$team))
  D[[paste0("d_", nm)]] <- coalesce(v[gkey(D$season, D$week, D$home_team)] - v[gkey(D$season, D$week, D$away_team)], 0) }
stopifnot(all(D$d_att[D$week == 1] == 0))
A_DS <- A_PRE[G$season %in% DS]

cli::cli_h2("Correlations, weeks 2–8 (home − away)")
print(D |> filter(week >= 2, week <= 8) |> select(margin, xepa, qbv, qbc, d_att, d_play, d_def) |> cor() |> round(3))

# --- blend with a deep term -------------------------------------------------------------------------------------
blend_deep <- function(dcol = NULL, form = "none", D_ = D, pre = A_DS) {
  X_of <- function(K) { h <- K / (K + D_$n)
    X <- cbind(pre = pre, pre_h = pre * h, xepa = D_$xepa, xepa_h = D_$xepa * h, qbv = D_$qbv, qbc = D_$qbc)
    if (form %in% c("fade", "both")) X <- cbind(X, deep_h = D_[[dcol]] * h)
    if (form %in% c("flat", "both")) X <- cbind(X, deep = D_[[dcol]])
    cbind(X, home = D_$home) }
  pred <- numeric(nrow(D_)); co <- list()
  for (s in DS) { tr <- D_$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(DS, s), function(i) {
      a <- tr & D_$season != i; b <- D_$season == i; cf <- lm.fit(X[a, ], D_$margin[a])$coefficients; cor(X[b, ] %*% cf, D_$margin[b]) })) })
    K <- FADE_KS[which.max(inner)]; X <- X_of(K); cf <- lm.fit(X[tr, ], D_$margin[tr])$coefficients; kk <- colnames(X) != "home"
    pred[!tr] <- X[!tr, kk] %*% cf[kk]; co[[as.character(s)]] <- c(K = K, cf[kk]) }
  list(pred = pred, coef = bind_rows(map(co, \(x) as_tibble(as.list(x))), .id = "season"))
}
BL <- list(base = blend_deep())
for (f in c("att", "play", "def")) for (fm in c("fade", "both")) BL[[paste(f, fm, sep = "_")]] <- blend_deep(paste0("d_", f), fm)
for (nm in names(BL)) D[[paste0("b_", nm)]] <- BL[[nm]]$pred
stopifnot(max(abs(D$b_base - stageB_smooth(A_DS, D, DS))) < 1e-9)

# --- xEPA alone plus deep (LOSO lm, weeks 2–17) -----------------------------------------------------------------
xplus <- function(dcol) { out <- numeric(nrow(D)); w2 <- D$week >= 2; cf <- list()
  for (s in DS) { a <- w2 & D$season != s; b <- w2 & D$season == s
    m <- lm(margin ~ xepa + dd, data = D[a, ] |> mutate(dd = .data[[dcol]]))
    out[b] <- predict(m, D[b, ] |> mutate(dd = .data[[dcol]], home = 0)) - coef(m)[1]; cf[[as.character(s)]] <- coef(m)[["dd"]] }
  list(pred = out, cf = unlist(cf)) }
XP <- map(c(att = "d_att", play = "d_play", def = "d_def"), xplus)
for (nm in names(XP)) D[[paste0("x_", nm)]] <- XP[[nm]]$pred
D$x_base <- D$xepa

# --- scoring ----------------------------------------------------------------------------------------------------
sc <- make_scorer(D, all_label = "1-17"); Dd <- D |> filter(!is.na(dvoa)); sd2 <- make_scorer(Dd, all_label = "2-17")
pr <- \(scr, a, b, keep = \(d) TRUE) scr$pair(a, b, keep) |> select(bucket, d, lo, hi, p)
k9 <- \(d) d$season[1] >= 2009
cli::cli_h1("Blend with a deep-share term vs the adopted blend (both refit on 2006–15)")
TB <- map_dfr(setdiff(names(BL), "base"), \(nm) pr(sc, paste0("b_", nm), "b_base") |> mutate(variant = nm))
print(TB |> filter(bucket %in% c("1", "2-4", "5-8", "9-12", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))) |>
        select(variant, bucket, d, lo, hi, p), n = Inf)
cli::cli_h2("Deep-term coefficients by held-out season (median; points per unit share difference)")
print(map_dfr(setdiff(names(BL), "base"), \(nm) BL[[nm]]$coef |> summarise(across(-season, median)) |> mutate(variant = nm, .before = 1)) |>
        select(variant, K, any_of(c("deep_h", "deep", "xepa", "qbv"))) |> mutate(across(where(is.double), \(x) round(x, 2))))

cli::cli_h1("xEPA plus deep share (weeks 2–17) vs xEPA alone")
TX <- map_dfr(names(XP), \(nm) bind_rows(pr(sc, paste0("x_", nm), "x_base") |> mutate(set = "all games"),
                                          pr(sd2, paste0("x_", nm), "x_base", k9) |> mutate(set = "DVOA games 2009-15")) |> mutate(variant = nm))
print(TX |> filter(bucket %in% c("2-4", "5-8", "9-12", "13-17", "1-17", "2-17")) |> mutate(across(where(is.double), \(x) round(x, 4))) |>
        select(set, variant, bucket, d, lo, hi, p), n = Inf)
cli::cli_alert_info("deep coefficient by fold, att: {paste(round(XP$att$cf, 1), collapse = ' ')}")

cli::cli_h2("r levels, 2006–15 (DVOA and nfelo 2009–15)")
print(sc$wide(bind_rows(sc$summ("wepa"), sc$summ("x_base", label = "xepa"), sc$summ("x_att", label = "xepa + deep_att"),
                        sc$summ("b_base", label = "blend"), sc$summ("b_att_fade", label = "blend + deep_att fade"),
                        sc$summ("b_att_both", label = "blend + deep_att both"),
                        sc$summ("b_base", k9, "blend 2009-15"), sc$summ("b_att_fade", k9, "blend + deep_att fade 2009-15"),
                        sc$summ("nfelo_live", k9, "nfelo_live 2009-15"))), width = 200)
print(sd2$wide(bind_rows(sd2$summ("dvoa", k9), sd2$summ("wepa", k9), sd2$summ("x_base", k9, "xepa"), sd2$summ("x_att", k9, "xepa + deep_att"))), width = 200)

write_parquet(bind_rows(TB |> mutate(set = "blend"), TX), file.path(PROJ_ROOT, "data", "processed", "deep_share_dev.parquet"))
cli::cli_alert_success("Wrote deep_share_dev.parquet")
