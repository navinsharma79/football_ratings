# =============================================================================
# _variant_lib.R
# Shared machinery for xEPA variant tests after R/86 (R/89 play-type opponent
# adjustment, R/90 big-play shape, R/91 third downs by week). Same scoring as
# R/86 (user, 2026-12-12: gap to DVOA + guardrails; every change also vs wEPA).
#
# A variant is a list:
#   mod(x, rows, s, wk)  changes play values x = list(vo, vd, w); wk = the week
#                        being predicted in the weekly harness, NA full season
#   types                opponent adjustment by play type (below), or NULL
#   cols / extra / core  as R/86
#   refit                FALSE: keep the adopted weights (a weekly-only change)
#
# Opponent adjustment by play type (fe_types): plays split into coarse types
# (pass / run / other) and, optionally, fine types inside each coarse type.
#   stage 1  per coarse type: two-way FE (offense, defense, home) with a fixed
#            intercept per fine type, so the team effects are free of the
#            team's play mix; ridge as the base solve (0 full season, RIDGE
#            weekly)
#   stage 2  per fine type: FE on the stage-1 residuals, ridge lam_f (plays):
#            a team's deviation in that fine type, pulled toward its
#            coarse-type effect (lam_f = Inf: coarse only)
#   team     Σ over fine types of the team's own share × (fine-type level +
#            coarse effect + fine deviation), per side
# Coarse only (one fine type per coarse type) is R/86's opp_type exactly.
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
tick <- function(..., .envir = parent.frame()) cli::cli_alert_info(paste(format(Sys.time(), "%H:%M:%S"), ...), .envir = .envir)
fold_vec <- function(f) { out <- numeric(nrow(P)); for (s in SS) { i <- which(seas == as.integer(s)); out[i] <- f(s, i, seas != as.integer(s)) }; out }

# --- play types -----------------------------------------------------------------------------------------------
drop_b <- coalesce(P$qb_dropback, 0) == 1
TY <- local({
  pl <- coalesce(P$pass_length, ""); pk <- coalesce(P$pass_location, ""); rl <- coalesce(P$run_location, ""); rg <- coalesce(P$run_gap, "")
  is_p <- pt == "pass"; is_r <- pt == "run"
  coarse <- case_when(is_p ~ "pass", is_r ~ "run", TRUE ~ "other")
  coarse_db <- case_when((is_p | is_r) & drop_b ~ "pass", is_r ~ "run", TRUE ~ "other")
  r_io <- case_when(rl == "middle" | rg == "guard" ~ "inside", rg %in% c("tackle", "end") ~ "outside", TRUE ~ "x")
  p_user <- case_when(pl == "deep" ~ "deep", pl == "short" & pk == "middle" ~ "short_mid", pl == "short" & pk %in% c("left", "right") ~ "short_side", TRUE ~ "x")
  p_full <- if_else(pl %in% c("short", "deep") & pk %in% c("left", "middle", "right"), paste(pl, pk, sep = "_"), "x")
  r_full <- case_when(rl == "middle" ~ "mid", rl %in% c("left", "right") & rg %in% c("end", "tackle", "guard") ~ paste(rl, rg, sep = "_"), TRUE ~ "x")
  p_depth <- if_else(pl %in% c("short", "deep"), pl, "x")
  list(
    t3 = list(coarse = coarse, fine = coarse),
    t3d = list(coarse = coarse_db, fine = coarse_db),
    depth = list(coarse = coarse, fine = case_when(is_p ~ paste0("p_", p_depth), is_r ~ paste0("r_", r_io), TRUE ~ "other")),
    user = list(coarse = coarse, fine = case_when(is_p ~ paste0("p_", p_user), is_r ~ paste0("r_", r_io), TRUE ~ "other")),
    full = list(coarse = coarse, fine = case_when(is_p ~ paste0("p_", p_full), is_r ~ paste0("r_", r_full), TRUE ~ "other"))
  )
})

# FE on subset S (rows S$rows), fine-type intercepts ft (factor on S$rows or NULL), ridge on team effects
fe_fit <- function(S, v, w, ridge, ft = NULL) {
  vv <- v[S$rows]; ww <- w[S$rows]; nt <- S$nt
  ex <- if (!is.null(ft) && nlevels(ft) > 1) sparse.model.matrix(~ ft)[, -1, drop = FALSE] else NULL
  X <- if (ridge > 0) cbind(S$D, 1, ex) else cbind(S$D, ex)
  pen <- c(0, rep(ridge, nt), rep(ridge, nt - 1), rep(0, ncol(X) - 2 * nt))
  Xw <- X * ww
  co <- as.vector(solve(crossprod(X, Xw) + Diagonal(ncol(X), pen), crossprod(Xw, vv)))
  off <- co[2:(nt + 1)]; def <- c(0, co[(nt + 2):(2 * nt)])
  a <- if (is.null(ex)) 0 else c(0, tail(co, ncol(ex)))
  list(off = off - mean(off), def = def - mean(def), fitted = as.vector(X %*% co), a = a)
}
# mix "none": no credit for the play mix at all (diagnostic). keep (R/93): fine types whose own level is kept; the
# others in the same coarse type share their weighted mean level, so only the kept types' share earns mix credit
# within that coarse type (the pass/run/other split keeps its credit). side (R/93): which column gets the within-type
# mix credit ("off", "def", "both").
# lev (R/95): a coarser grouping of plays (e.g. TY$t3$coarse); each type's level is set to its group's mean, so a
# team gets no credit for its mix within the group (isolates the opponent adjustment of fully separate fine types).
fe_types <- function(S, ty, ridge_c, lam_f = Inf, mix = "fine", keep = NULL, side = "both", lev = NULL) {
  co <- ty$coarse[S$rows]; fi <- ty$fine[S$rows]
  po <- factor(P$posteam[S$rows], S$teams); de <- factor(P$defteam[S$rows], S$teams)
  function(v, w) {
    ww <- w[S$rows]; vv <- v[S$rows]; off <- 0; def <- 0
    for (cc in unique(co)) {
      kc <- co == cc; Sc <- sub_S(S, kc); ft <- factor(fi[kc])
      f1 <- fe_fit(Sc, v, w, ridge_c, ft)
      mu <- sum(ww[kc] * vv[kc]) / sum(ww[kc])
      sh <- as.vector(tapply(ww[kc], ft, sum, default = 0)); sh <- sh / sum(sh)
      lvl <- setNames(mu + f1$a - sum(sh * f1$a), levels(ft))
      if (mix == "none") lvl[] <- sum(ww * vv) / sum(ww)
      if (!is.null(lev)) { lv <- lev[S$rows]; g <- unique(lv[kc]); stopifnot(length(g) == 1); k2 <- lv == g
        lvl[] <- sum(ww[k2] * vv[k2]) / sum(ww[k2]) }
      if (!is.null(keep)) { j <- !(levels(ft) %in% keep); if (any(j)) lvl[j] <- sum(sh[j] * lvl[j]) / sum(sh[j]) }
      flat <- lvl; flat[] <- mu                              # no within-type credit (the side left out)
      lo <-if (side %in% c("both", "off")) lvl else flat; ld <- if (side %in% c("both", "def")) lvl else flat
      res <- numeric(nrow(P)); res[Sc$rows] <- vv[kc] - f1$fitted
      for (ff in levels(ft)) {
        kf <- kc & fi == ff
        dv <- if (is.finite(lam_f) && nlevels(ft) > 1 && sum(kf) >= 30) fe_season(sub_S(S, kf), res, w, ridge = lam_f) else list(off = 0, def = 0)
        off <- off + as.vector(tapply(ww * kf, po, sum, default = 0)) * (lo[[ff]] + f1$off + dv$off)
        def <- def + as.vector(tapply(ww * kf, de, sum, default = 0)) * (ld[[ff]] + f1$def + dv$def)
      }
    }
    off <- off / as.vector(tapply(ww, po, sum, default = 0)); def <- def / as.vector(tapply(ww, de, sum, default = 0))
    list(off = off - mean(off), def = def - mean(def))
  }
}

# --- variant columns, fit, weekly ratings -----------------------------------------------------------------------
xepa_cols_v <- function(S, s, v, ridge, wk = NA) {
  x <- xepa_values(S$rows, s); x$w <- bv$w
  if (!is.null(v$mod)) x <- v$mod(x, S$rows, s, wk)
  rc <- if (ridge == 0) v$ridge0 %||% 0 else ridge   # ridge0 (R/95): small full-season ridge for cells a team may not have
  fe_fun <- if (!is.null(v$types)) fe_types(S, v$types, rc, v$lam_f %||% Inf, v$mix %||% "fine", v$keep, v$side %||% "both", v$lev) else
    if (ridge > 0) \(vv, w) fe_season(S, vv, w, ridge = ridge) else { Q <- prep_S(S, x$w); \(vv, w) fe2(Q, vv) }
  of <- \(vv) fe_fun(vv, x$w)$off; df <- \(vv) -fe_fun(vv, x$w)$def
  m <- if (!is.null(v$core)) v$core(x, of, df) else cbind(OFF = of(x$vo), DEF = df(x$vd))
  m <- cbind(m, sack = df(x$vd * f_sack), incd = df(P$epa * depth * f_inc))
  if (!is.null(v$extra)) m <- cbind(m, v$extra(x, of, df))
  rownames(m) <- S$teams; m
}
BASE_FIT <- list(R = XEPA_R, b = map(XEPA_FITS, "b"), lam = map_dbl(XEPA_FITS, "lam"))
# options(variant_types = "t3") before sourcing: every variant on top of opponent adjustment by play type
# (R/89; weights of a weekly-only variant from R/89's t3 fit)
TYPES_BASE_NAME <- getOption("variant_types", if (XEPA_OPP_TYPE) "t3" else NULL)   # canonical xEPA has t3 since 2026-12-12
TYPES_BASE <- if (is.null(TYPES_BASE_NAME)) NULL else TY[[TYPES_BASE_NAME]]
if (!is.null(TYPES_BASE)) { .f <- readRDS(file.path(PROJ_ROOT, "data", "processed", "opp_type", paste0(TYPES_BASE_NAME, ".rds")))
  BASE_FIT <- .f[c("R", "b", "lam")]; rm(.f); cli::cli_alert_info("Variants on opponent adjustment by play type: {TYPES_BASE_NAME}") }
run_variant <- function(nm, v, dir) {
  if (isFALSE(v$refit)) { R <- BASE_FIT$R; bb <- BASE_FIT$b; lam <- BASE_FIT$lam } else {
    cols <- v$cols %||% XCOLS
    T <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) xepa_cols_v(S, s, v, 0))))
    fits <- nested(list(x = T), \(.) cols); R <- as_AB(fits, list(x = T)); bb <- map(fits, "b"); lam <- map_dbl(fits, "lam")
    tick("{nm}: full season fit (view A r {round(mean(score(H, R$A, 'A')$r), 4)})")
  }
  TW <- map_dfr(SEAS, function(s) { sc <- as.character(s); b <- bb[[sc]]
    wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
    map_dfr(wks, \(w) { S <- week_S(s, w); M <- xepa_cols_v(S, sc, v, RIDGE, w)
      tibble(season = s, week = w, team = S$teams, x = as.vector(M[, names(b), drop = FALSE] %*% b)) }) })
  out <- list(R = R, b = bb, lam = lam, TW = TW)
  saveRDS(out, file.path(dir, paste0(nm, ".rds"))); tick("{nm}: weekly done"); out
}
run_all <- function(V, dir, force = character(0)) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  for (nm in names(V)) if (!file.exists(file.path(dir, paste0(nm, ".rds"))) || nm %in% force) run_variant(nm, V[[nm]], dir)
  map(names(V) |> set_names(), \(nm) readRDS(file.path(dir, paste0(nm, ".rds"))))
}

# --- scoring ------------------------------------------------------------------------------------------------------
A_PRE <- stageA(c("p_xepa", "p2_tot", "qbp"))$pred
blend_with <- function(xcol, D = G) {
  X_of <- function(K) { h <- K / (K + D$n); cbind(pre = A_PRE, pre_h = A_PRE * h, xepa = D[[xcol]], xepa_h = D[[xcol]] * h, qbv = D$qbv, qbc = D$qbc, home = D$home) }
  pred <- numeric(nrow(D))
  for (s in SEAS) { tr <- D$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & D$season != i; b <- D$season == i; cf <- lm.fit(X[a, ], D$margin[a])$coefficients; cor(X[b, ] %*% cf, D$margin[b]) })) })
    X <- X_of(FADE_KS[which.max(inner)]); cf <- lm.fit(X[tr, ], D$margin[tr])$coefficients; kk <- colnames(X) != "home"
    pred[!tr] <- X[!tr, kk] %*% cf[kk] }
  pred }
gkey <- \(s, w, t) paste(s, w, t)
add_weekly <- function(G, RES) {
  Gw <- G$week >= 2
  for (nm in names(RES)) { d <- RES[[nm]]$TW; vv <- setNames(d$x, gkey(d$season, d$week, d$team))
    G[[paste0("x_", nm)]] <- ifelse(Gw, vv[gkey(G$season, G$week, G$home_team)] - vv[gkey(G$season, G$week, G$away_team)], 0) }
  G }
DVW <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
DVK <- setNames(DVW$total_dvoa, gkey(DVW$season, DVW$through_week, DVW$team))

# score_variants: Δ vs base on DVOA games (2009–15, 2003–15), all games (xEPA alone), blend, full season A/B;
# r levels for DVOA and wEPA on the same games. keep: season filter (e.g. 2006+ for pass-direction splits).
score_variants <- function(RES, base = "base", from = 2001, blend = TRUE, check = is.null(TYPES_BASE)) {
  Gx <- add_weekly(G, RES); vn <- setdiff(names(RES), base)
  if (blend) for (nm in names(RES)) Gx[[paste0("b_", nm)]] <- blend_with(paste0("x_", nm), Gx)
  if (blend && check) stopifnot(max(abs(Gx[[paste0("b_", base)]] - stageB_smooth(A_PRE))) < 1e-9)
  Gx <- Gx |> mutate(wepa = wepa_adj, dvoa = DVK[gkey(season, week - 1, home_team)] - DVK[gkey(season, week - 1, away_team)])
  kp <- \(d) d$season[1] >= from
  kp9 <- \(d) d$season[1] >= max(from, 2009)
  sc <- make_scorer(Gx, all_label = "1-17"); D <- Gx |> filter(!is.na(dvoa)); sd2 <- make_scorer(D, all_label = "2-17")
  pr <- \(scr, a, b, keep) scr$pair(a, b, keep) |> select(bucket, d, lo, hi, p)
  ss <- as.character(SS[as.integer(SS) >= from])
  FULL <- map_dfr(vn, \(nm) compare(H, RES[[nm]]$R$A[ss], RES[[nm]]$R$B[ss], RES[[base]]$R$A, RES[[base]]$R$B) |> mutate(variant = nm, .before = 1))
  DET <- map_dfr(vn, \(nm) bind_rows(
    pr(sd2, paste0("x_", nm), paste0("x_", base), kp9) |> mutate(what = "dvoa_0915"),
    pr(sd2, paste0("x_", nm), paste0("x_", base), kp) |> mutate(what = "dvoa_all"),
    pr(sc, paste0("x_", nm), paste0("x_", base), kp) |> mutate(what = "x_all"),
    if (blend) pr(sc, paste0("b_", nm), paste0("b_", base), kp) |> mutate(what = "blend")) |> mutate(variant = nm))
  LEV <- bind_rows(
    map_dfr(c("dvoa", "wepa", paste0("x_", names(RES))), \(m) sd2$summ(m, kp9, m) |> mutate(set = "dvoa_0915")),
    map_dfr(c("wepa", paste0("x_", names(RES))), \(m) sc$summ(m, kp, m) |> mutate(set = "all_games")),
    if (blend) map_dfr(paste0("b_", names(RES)), \(m) sc$summ(m, kp, m) |> mutate(set = "all_games")))
  g <- \(wh, bk, col = "d") { nm <- gsub("-", ".", paste(wh, bk, col, sep = "_")); DET |> filter(what == wh, bucket == bk) |> transmute(variant, !!nm := .data[[col]]) }
  parts <- list(FULL |> transmute(variant, full_dA = dA, full_dA_lo = dA_lo, full_dA_hi = dA_hi, full_dB = dB),
                g("dvoa_0915", "5-8"), g("dvoa_0915", "5-8", "lo"), g("dvoa_0915", "5-8", "hi"), g("dvoa_0915", "2-17"), g("dvoa_all", "5-8"),
                g("x_all", "2-4"), g("x_all", "5-8"), g("x_all", "9-12"), g("x_all", "13-17"), g("x_all", "1-17"), g("x_all", "1-17", "lo"), g("x_all", "1-17", "hi"))
  if (blend) parts <- c(parts, list(g("blend", "1-17"), g("blend", "1-17", "lo"), g("blend", "1-17", "hi")))
  SUM <- reduce(parts, left_join, by = "variant")
  list(SUM = SUM, DET = DET, LEV = LEV, FULL = FULL, G = Gx)
}
print_levels <- function(LEV) {
  print(LEV |> select(set, method, bucket, r) |> mutate(r = round(r, 3)) |> pivot_wider(names_from = bucket, values_from = r) |>
          select(set, method, any_of(c("2-4", "5-8", "9-12", "13-17", "2-17", "1-17"))), n = Inf, width = 200)
}
weights_tab <- function(RES) map_dfr(names(RES), \(nm) { b <- RES[[nm]]$b; cn <- names(b[[1]])
  tibble(variant = nm, weights = paste(cn, round(map_dbl(cn, \(c) median(map_dbl(b, c))), 2), sep = "=", collapse = " "), lam = median(RES[[nm]]$lam)) })
