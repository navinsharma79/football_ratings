# =============================================================================
# 32_xepa_v3.R
# xEPA v3: the theory-first spec agreed 2026-12-07 (summary doc, "xEPA v3
# spec"). Built on plain EPA with our opponent adjustment; target future
# margin; DEV only.
#
# Fixed pieces (no fitted weights; constants for a season's plays from the
# OTHER DEV seasons):
#   fum        fumble recovery luck removed by type (as v2)
#   sr         INT standard return, both sides: catch spot + league-mean
#              return (air_yards NA → league-mean INT air yards)
#   fgdef      defense: FG outcome → expected by distance + dome (blocks too)
#   sackdepth  defense: non-fumble sack → mean sack value
#   kneel      kneels/spikes dropped (regression weight 0)
#   caps       pre-declared: runs (and, separately, completions) longer than
#              20 or 30 yards valued as stopped at the cap (EP recomputed)
# Defensive INTs (int mode):
#   model      on every pass attempt the defense gets p̂·Δ instead of the
#              actual INT outcome; p̂ = league rate × (QB tendency / lg) ×
#              (defense tendency / lg), each tendency shrunk toward the league
#              rate by k = lg(1 − lg)/var_true (method of moments, other
#              seasons); QB tendency from prior DEV seasons + the plays being
#              rated; Δ = mean INT value − mean incompletion EPA, by down
#   disc       actual INT (standard return) + a fitted discount column
#   actual     actual INT (standard return), nothing fitted (ablation)
# Fitted columns (team level, each passed through the FE solve; game feature
# = home − away). Unpenalized: OFF, DEF (separate scales = defense scale).
# Ridge toward 0 on standardized columns, λ nested:
#   offL, defL   3rd/4th-down plays outside the red zone (early downs = base)
#   offR, defR   red-zone plays (yardline ≤ 20)
#   sack         defense sack credit
#   incd         defense credit on incompletions × nfelo depth curve
#   wp           win-probability bell, offense and defense sharing one weight
#   int          (disc mode only) defense INT credit
# Selection: int mode {model, disc} × run cap {none, 20, 30} × pass cap
# {none, 20, 30} × λ, by inner LOSO on holdout margin; split-half fit rows.
# Ablations: drop one piece at a time (int mode and caps fixed at the modal
# pick, λ nested).
# options(xepa_v3_lib = TRUE) before sourcing: helpers only.
# Output: data/processed/xepa_v3_dev.parquet, xepa_v3_ablation_dev.parquet,
#         xepa_v3_weights_dev.parquet
# =============================================================================

options(qb_game_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))
suppressMessages(library(splines))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")
SS <- as.character(H_SEASONS)
seas <- P$season

# --- flags ------------------------------------------------------------------------------------------
z <- \(x) coalesce(x, 0) == 1
pt <- P$play_type
f_fum <- z(P$fumble); f_lost <- z(P$fumble_lost); f_sack <- z(P$sack); f_int <- z(P$interception)
f_comp <- z(P$complete_pass); f_scr <- z(P$qb_scramble); f_rush <- z(P$rush_attempt)
is_kn <- pt %in% c("qb_kneel", "qb_spike"); is_st <- pt %in% c("kickoff", "punt", "field_goal", "extra_point")
is_scrim <- pt %in% c("pass", "run")
f_pa <- pt == "pass" & !f_sack                                   # pass attempts
f_inc <- pt == "pass" & !f_comp & !f_int & !f_sack
dn <- coalesce(P$down, 1)
in_R <- is_scrim & coalesce(P$yardline_100, 99) <= 20
in_L <- is_scrim & !in_R & dn >= 3
wpb <- with(P, coalesce(if_else(wp <= 0.5, 1 / (1 + exp(-10 * (2 * wp - 0.5))) - 0.5,
                                1 / (1 + exp(-10 * (2 * (1 - wp) - 0.5))) - 0.5), 0))
depth <- coalesce(2 * (1 / (1 + exp(-0.1 * P$air_yards + 0.75)) - 0.5), 0)
fum_type <- case_when(!f_fum ~ NA_character_, is_st ~ "st", f_sack ~ "sack", f_scr ~ "scramble",
                      f_comp ~ "reception", f_rush ~ "carry", TRUE ~ "other")
yg <- coalesce(P$yards_gained, 0)

# EP for 1st & 10 by yardline (offense perspective)
ep1 <- tibble(y = P$yardline_100, ep = P$ep) |> filter(P$down == 1, P$ydstogo == 10 | P$ydstogo == P$yardline_100, !is.na(ep)) |>
  group_by(y) |> summarise(ep = mean(ep), n = n())
ep_fit <- loess(ep ~ y, ep1, weights = n, span = 0.3)
ep_at <- function(y) predict(ep_fit, pmin(pmax(y, 1), 99))

# --- fixed transforms (constants from the other seasons) ---------------------------------------------
fum_shift <- local({                                              # recovery-luck shift on fumble plays
  sh <- numeric(nrow(P))
  for (s in SS) { k <- seas != as.integer(s) & f_fum
    cst <- tibble(t = fum_type[k], lost = f_lost[k], e = P$epa[k]) |> group_by(t) |> summarise(p = mean(lost), d = mean(e[lost]) - mean(e[!lost]))
    i <- which(seas == as.integer(s) & f_fum); m <- match(fum_type[i], cst$t)
    sh[i] <- -(f_lost[i] - cst$p[m]) * cst$d[m] }
  sh
})
adj_fum <- function(v) v + fum_shift
int_sr_vals <- local({                                            # standard-return INT value, all INT plays
  v <- P$epa
  for (s in SS) { k <- seas != as.integer(s) & f_int
    rbar <- mean(coalesce(P$return_yards[k], 0)); abar <- mean(P$air_yards[k], na.rm = TRUE)
    i <- which(seas == as.integer(s) & f_int)
    spot <- P$yardline_100[i] - coalesce(P$air_yards[i], abar)             # offense's distance to goal at the catch
    dist <- ifelse(spot <= 0, 80, 100 - spot - rbar)                        # defense's distance after a standard return
    v[i] <- ifelse(dist <= 0, -7, -ep_at(dist)) - P$ep[i] }
  v
})
sack_val <- local({ sk <- f_sack & !f_fum; v <- rep(NA_real_, nrow(P))
  for (s in SS) { i <- which(seas == as.integer(s) & sk); v[i] <- mean(P$epa[seas != as.integer(s) & sk]) }
  v })
adj_sack <- function(v) ifelse(is.na(sack_val), v, sack_val)
fg <- pt == "field_goal" & !is.na(P$field_goal_result)
fg_made <- P$field_goal_result == "made"; fg_dome <- coalesce(P$roof, "") %in% c("dome", "closed")
fg_bin <- cut(P$kick_distance, c(0, 30, 35, 40, 45, 50, 55, 80))
fg_shift <- local({
  sh <- numeric(nrow(P))
  for (s in SS) { k <- which(seas != as.integer(s) & fg); i <- which(seas == as.integer(s) & fg)
    d <- tibble(made = fg_made[k], dist = P$kick_distance[k], dome = fg_dome[k], bin = fg_bin[k], e = P$epa[k])
    p <- predict(glm(made ~ ns(dist, 4) + dome, binomial, d), tibble(dist = P$kick_distance[i], dome = fg_dome[i]), type = "response")
    dl <- d |> group_by(bin) |> summarise(dd = mean(e[made]) - mean(e[!made]))
    sh[i] <- -(fg_made[i] - p) * dl$dd[match(fg_bin[i], dl$bin)] }
  coalesce(sh, 0)
})
adj_fg <- function(v) v + fg_shift
adj_cap <- function(v, cap, which) {
  i <- which(if (which == "run") pt == "run" & !f_fum & yg > cap else pt == "pass" & f_comp & !f_fum & !f_int & yg > cap)
  v[i] <- ep_at(P$yardline_100[i] - cap) - P$ep[i]
  v
}
base_vals <- function(cfg) {
  vo <- P$epa
  if (!is.na(cfg$runcap)) vo <- adj_cap(vo, cfg$runcap, "run")
  if (!is.na(cfg$passcap)) vo <- adj_cap(vo, cfg$passcap, "pass")
  if (cfg$fum) vo <- adj_fum(vo)
  if (cfg$sr) vo[f_int] <- int_sr_vals[f_int]
  vd <- vo
  if (cfg$sackdepth) vd <- adj_sack(vd)
  if (cfg$fgdef) vd <- adj_fg(vd)
  list(vo = vo, vd = vd, w = if (cfg$kneel) as.numeric(!is_kn) else rep(1, nrow(P)))
}

# --- INT model constants (per season, from the other seasons) -----------------------------------------
qb_id <- P$passer_player_id
mm_k <- function(x, n, lg) { vt <- var(x / n) - mean(lg * (1 - lg) / n); if (vt <= 0) 1e6 else lg * (1 - lg) / vt }
INTC <- map(SS |> set_names(), function(s) {
  k <- seas != as.integer(s) & f_pa
  lg <- mean(f_int[k])
  dt <- tibble(se = seas[k], d = P$defteam[k], i = f_int[k]) |> group_by(se, d) |> summarise(x = sum(i), n = n(), .groups = "drop")
  qt <- tibble(se = seas[k], q = qb_id[k], i = f_int[k]) |> filter(!is.na(q)) |> group_by(se, q) |> summarise(x = sum(i), n = n(), .groups = "drop") |> filter(n >= 150)
  list(lg = lg, k_d = mm_k(dt$x, dt$n, lg), k_q = mm_k(qt$x, qt$n, lg))
})
qb_prior <- tibble(se = seas[f_pa], q = qb_id[f_pa], i = f_int[f_pa]) |> filter(!is.na(q)) |>
  group_by(se, q) |> summarise(x = sum(i), n = n(), .groups = "drop")
cat("INT model shrinkage k (attempts): defense", round(median(map_dbl(INTC, "k_d"))), " QB", round(median(map_dbl(INTC, "k_q"))),
    " league rate", round(median(map_dbl(INTC, "lg")), 4), "\n")
int_delta <- function(vo) map(SS |> set_names(), function(s) {   # Δ by down: mean INT value − mean incompletion EPA
  k <- seas != as.integer(s)
  map_dbl(1:4, \(d) mean(vo[k & f_int & dn == d]) - mean(P$epa[k & f_inc & dn == d])) |>
    (\(x) list(delta = x, cf = map_dbl(1:4, \(d) mean(P$epa[k & f_inc & dn == d]))))()
})
# QB INT tendency: history = TRUE adds the QB's earlier seasons (QB model only); xEPA uses this season's attempts
# only (adopted 2026-12-12, R/80; options(xepa_int_history = TRUE) reproduces the earlier xEPA)
int_model_vd <- function(vd, vo, rows, s, idelta, history = getOption("xepa_int_history", FALSE)) {
  C <- INTC[[s]]; ID <- idelta[[s]]
  r <- rows[f_pa[rows]]
  dtab <- tibble(d = P$defteam[r], i = f_int[r]) |> group_by(d) |> summarise(dh = (sum(i) + C$k_d * C$lg) / (n() + C$k_d))
  pr <- qb_prior |> filter(se < as.integer(s)) |> group_by(q) |> summarise(x = sum(x), n = sum(n))
  if (!history) pr <- pr[0, ]                                                # this season's attempts only
  qtab <- tibble(q = qb_id[r], i = f_int[r]) |> filter(!is.na(q)) |> group_by(q) |> summarise(x = sum(i), n = n()) |>
    full_join(pr, by = "q", suffix = c("", "_p")) |> mutate(across(c(x, n, x_p, n_p), \(v) coalesce(v, 0)),
                                                            qh = (x + x_p + C$k_q * C$lg) / (n + n_p + C$k_q))
  dh <- dtab$dh[match(P$defteam[r], dtab$d)]
  qh <- coalesce(qtab$qh[match(qb_id[r], qtab$q)], C$lg)
  ph <- pmin(C$lg * (qh / C$lg) * (dh / C$lg), 0.2)
  di <- pmin(pmax(dn[r], 1), 4)
  vd[r] <- ifelse(f_int[r], ID$cf[di], vd[r]) + ph * ID$delta[di]
  vd
}

# --- fast FE solve with a fixed per-play weight -----------------------------------------------------------
prep_S <- function(S, w) { Dw <- S$D * w[S$rows]; list(S = S, Dw = Dw, A = as.matrix(crossprod(S$D, Dw))) }
fe2 <- function(Q, v) {
  co <- solve(Q$A, as.vector(crossprod(Q$Dw, v[Q$S$rows]))); nt <- Q$S$nt
  off <- co[2:(nt + 1)]; def <- c(0, co[(nt + 2):(2 * nt)])
  list(off = off - mean(off), def = def - mean(def))
}
sub_S <- function(S, mask) list(rows = S$rows[mask], nt = S$nt, D = S$D[mask, ], teams = S$teams)
odd <- P$week %% 2 == 1
subsets <- function(s) { SA <- H$A[[s]]
  list(full = SA, viewB = H$B[[s]], odd = sub_S(SA, odd[SA$rows]), even = sub_S(SA, !odd[SA$rows])) }

# team columns for one subset
team_cols <- function(S, bv, int_mode, s, idelta) {
  Q <- prep_S(S, bv$w); vo <- bv$vo; vd <- bv$vd
  if (int_mode == "model") vd <- int_model_vd(vd, vo, S$rows, s, idelta)
  of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), offL = of(vo * in_L), defL = df(vd * in_L), offR = of(vo * in_R), defR = df(vd * in_R),
             sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc), wp = of(vo * wpb) + df(vd * wpb))
  if (int_mode == "disc") m <- cbind(m, int = df(vd * f_int))
  rownames(m) <- S$teams
  m
}

FULLCFG <- list(fum = TRUE, sr = TRUE, fgdef = TRUE, sackdepth = TRUE, kneel = TRUE, runcap = NA, passcap = NA)
build <- function(cfg, int_mode) {
  bv <- base_vals(cfg); idelta <- int_delta(bv$vo)
  map(SS |> set_names(), \(s) map(subsets(s), \(S) team_cols(S, bv, int_mode, s, idelta)))
}

# --- rows and fitting --------------------------------------------------------------------------------------
trg <- sched |> filter(game_id %in% train_games("A"))
gx <- function(M, hi, ai) M[hi, , drop = FALSE] - M[ai, , drop = FALSE]
rows_split <- function(T, s) { S <- H$A[[s]]
  d <- trg |> filter(season == as.integer(s)); hi <- match(d$home_team, S$teams); ai <- match(d$away_team, S$teams); ow <- d$week %% 2 == 1
  list(X = rbind(gx(T[[s]]$even, hi[ow], ai[ow]), gx(T[[s]]$odd, hi[!ow], ai[!ow])), y = c(d$result[ow], d$result[!ow]),
       home = as.numeric(d$location != "Neutral")[c(which(ow), which(!ow))]) }
rows_direct <- function(T, s) { S <- H$A[[s]]; list(X = gx(T[[s]]$full, S$g$hi, S$g$ai), y = S$g$margin) }
UNPEN <- c("OFF", "DEF", "TOT")
fit_beta <- function(rl, lam, cols) {
  X <- do.call(rbind, map(rl, \(r) r$X[, cols, drop = FALSE])); y <- unlist(map(rl, "y")); h <- unlist(map(rl, "home"))
  pen <- !(cols %in% UNPEN); sc <- ifelse(pen, apply(X, 2, sd), 1); Xs <- sweep(X, 2, sc, "/")
  Z <- cbind(Xs, h); Pm <- diag(c(as.numeric(pen), 0)) * lam * nrow(Z)
  b <- solve(crossprod(Z) + Pm, crossprod(Z, y))[seq_along(cols)] / sc
  setNames(b, cols)
}
add_tot <- function(T) map(T, \(x) map(x, \(m) cbind(m, TOT = m[, "OFF"] + m[, "DEF"])))
LAMS <- c(0, 0.001, 0.003, 0.01, 0.03, 0.1, 0.3, 1, 1e4)
nested <- function(Tlist, cols_of) {     # Tlist: named list of variants (team-column sets); cols_of(variant) → columns
  SPL <- map(Tlist, \(T) map(SS |> set_names(), \(s) rows_split(T, s)))
  DIR <- map(Tlist, \(T) map(SS |> set_names(), \(s) rows_direct(T, s)))
  map(SS |> set_names(), function(s) {
    tr <- setdiff(SS, s)
    inner <- map_dfr(names(Tlist), \(v) map_dfr(LAMS, \(lam) tibble(v, lam, r = mean(map_dbl(tr, \(i) {
      b <- fit_beta(SPL[[v]][setdiff(tr, i)], lam, cols_of(v)); d <- DIR[[v]][[i]]
      cor(as.vector(d$X[, names(b), drop = FALSE] %*% b), d$y) })))))
    best <- inner |> slice_max(r, n = 1, with_ties = FALSE)
    list(v = best$v, lam = best$lam, b = fit_beta(SPL[[best$v]][tr], best$lam, cols_of(best$v)))
  })
}
ratings_from <- function(fits, Tlist, which) map(SS |> set_names(), \(s) { f <- fits[[s]]; M <- Tlist[[f$v]][[s]][[which]]
  setNames(as.vector(M[, names(f$b), drop = FALSE] %*% f$b), rownames(M)) })
as_AB <- function(fits, Tlist) list(A = ratings_from(fits, Tlist, "full"), B = ratings_from(fits, Tlist, "viewB"))

if (!isTRUE(getOption("xepa_v3_lib"))) {
# --- main: nested over int mode × caps × λ ---------------------------------------------------------------
GRID <- expand_grid(int_mode = c("model", "disc"), runcap = c(NA, 20, 30), passcap = c(NA, 20, 30)) |>
  mutate(v = sprintf("%s_r%s_p%s", int_mode, coalesce(as.character(runcap), "0"), coalesce(as.character(passcap), "0")))
T_main <- pmap(GRID, function(int_mode, runcap, passcap, v) {
  cfg <- modifyList(FULLCFG, list(runcap = runcap, passcap = passcap)); T <- add_tot(build(cfg, int_mode))
  cli::cli_alert_info("built {v}"); T }) |> set_names(GRID$v)
FITCOLS <- c("OFF", "DEF", "offL", "defL", "offR", "defR", "sack", "incd", "wp")
cols_main <- \(v) if (startsWith(v, "disc")) c(FITCOLS, "int") else FITCOLS
fits_main <- nested(T_main, cols_main)
XV3 <- as_AB(fits_main, T_main)
picks <- tibble(season = SS, v = map_chr(fits_main, "v"), lam = map_dbl(fits_main, "lam"))
modal <- names(which.max(table(picks$v)))
cli::cli_h1("xEPA v3, DEV game level, future margin")
print(picks, n = Inf); cat("modal pick:", modal, "\n")

# equal-weight fixed base (no fitted weights) for the modal caps, INT actual (standard return)
mg <- GRID |> filter(v == modal)
cfg_modal <- modifyList(FULLCFG, list(runcap = mg$runcap, passcap = mg$passcap))
bv <- base_vals(cfg_modal)
fixed_only <- map(c(A = "A", B = "B"), \(vw) ratings_named(rate(H, list(v_off = bv$vo, v_def = bv$vd, w_off = bv$w, w_def = bv$w), vw)))

# --- references and QB ------------------------------------------------------------------------------------
rb <- map(BASES, \(b) map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, b, v))))
wepa_raw <- function(v) map(H[[v]], \(S) { i <- S$rows
  o <- tapply(BASES$nfelo$v_off[i], factor(P$posteam[i], S$teams), sum); d <- tapply(BASES$nfelo$v_def[i], factor(P$defteam[i], S$teams), sum)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct); setNames(as.vector((o - d) / ng), S$teams) })
REF <- list(plain = rb$plain, wepa_raw = list(A = wepa_raw("A"), B = wepa_raw("B")), wepa_adj = rb$nfelo, v3_fixed_only = fixed_only)
cmp <- function(x, ref, a, b) compare(H, x$A, x$B, ref$A, ref$B) |> mutate(xepa = a, vs = b, .before = 1)
res <- bind_rows(map(names(REF), \(rn) cmp(XV3, REF[[rn]], "v3 nested", rn)),
                 map(c("plain", "wepa_raw", "wepa_adj"), \(rn) cmp(fixed_only, REF[[rn]], "v3 fixed pieces only", rn)))
qf <- map(c(A = "A", B = "B"), \(v) qb_game_feats2(v, 400, TRUE, TRUE, TRUE))
with_qb <- function(r) map(c(A = "A", B = "B"), \(v) loso_games(game_rows(r[[v]], v, gfeat = qf[[v]], gcols = c("qbv", "qbc")), c("qbv", "qbc")) |> map(game_pred))
qx <- with_qb(XV3); qn <- with_qb(rb$nfelo); qp <- with_qb(rb$plain)
res <- bind_rows(res, cmp(qx, qp, "v3 + QB", "plain + QB"), cmp(qx, qn, "v3 + QB", "wepa_adj + QB"))
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)

W <- imap_dfr(fits_main, \(f, s) tibble(season = s, v = f$v, lam = f$lam, col = names(f$b), b = f$b))
cli::cli_h2("Fitted weights (points per unit of column; mean and range over folds)")
print(W |> group_by(col) |> summarise(b_mean = mean(b), b_lo = min(b), b_hi = max(b), .groups = "drop") |>
        mutate(across(where(is.double), \(x) round(x, 1))), n = Inf)

# --- ablations (int mode and caps fixed at the modal pick; λ nested) ---------------------------------------
int_m <- mg$int_mode
T_mod <- list(full = T_main[[modal]])
ab_fixed <- list(no_fum = list(fum = FALSE), no_sr = list(sr = FALSE), no_fgdef = list(fgdef = FALSE),
                 no_sackdepth = list(sackdepth = FALSE), keep_kneels = list(kneel = FALSE))
for (n in names(ab_fixed)) { T_mod[[n]] <- add_tot(build(modifyList(cfg_modal, ab_fixed[[n]]), int_m)); cli::cli_alert_info("built {n}") }
if (int_m != "model") T_mod$int_model <- add_tot(build(cfg_modal, "model")) else T_mod$int_actual <- add_tot(build(cfg_modal, "actual"))
base_cols <- if (int_m == "disc") c(FITCOLS, "int") else FITCOLS
ab_cols <- list(no_3rd = c("offL", "defL"), no_rz = c("offR", "defR"), no_sack = "sack", no_incd = "incd", no_wp = "wp")
abl <- list(); fit_of <- function(T, cols) { f <- nested(list(x = T), \(v) cols); as_AB(f, list(x = T)) }
ref_full <- fit_of(T_mod$full, base_cols)
for (n in setdiff(names(T_mod), "full")) abl[[n]] <- cmp(fit_of(T_mod[[n]], intersect(base_cols, colnames(T_mod[[n]][[1]]$full))), ref_full, n, "v3 (modal variant)")
for (n in names(ab_cols)) abl[[n]] <- cmp(fit_of(T_mod$full, setdiff(base_cols, ab_cols[[n]])), ref_full, n, "v3 (modal variant)")
abl$no_def_scale <- cmp(fit_of(T_mod$full, c("TOT", setdiff(base_cols, c("OFF", "DEF")))), ref_full, "no_def_scale", "v3 (modal variant)")
abl$fixed_only <- cmp(fit_of(T_mod$full, "TOT"), ref_full, "fixed pieces only (one scale)", "v3 (modal variant)")
abl <- bind_rows(abl)
cli::cli_h2("Ablations: drop one piece, refit (Δ = without − with; negative = the piece helps)")
print(abl |> select(xepa, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, dB) |> mutate(across(where(is.double), \(x) round(x, 4))) |> arrange(dA), n = Inf, width = 200)

write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "xepa_v3_dev.parquet"))
write_parquet(abl, file.path(PROJ_ROOT, "data", "processed", "xepa_v3_ablation_dev.parquet"))
write_parquet(W, file.path(PROJ_ROOT, "data", "processed", "xepa_v3_weights_dev.parquet"))
cli::cli_alert_success("Wrote xepa_v3_dev.parquet, xepa_v3_ablation_dev.parquet, xepa_v3_weights_dev.parquet")
}
