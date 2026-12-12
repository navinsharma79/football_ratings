# =============================================================================
# 87_dvoa_reverse.R
# Reverse-engineer DVOA from play-by-play (user, 2026-12-12), from FO's
# published method (archived pages in data/external/dvoa/methods/; summary in
# the R/86 header):
#   play value   "success points": success = 45% / 60% / 100% of yards to go
#                on 1st / 2nd / 3rd–4th down = 1 point; fractional below
#                (8 of 10 on 3rd down = 0.54 → (g/thr)^2.75); big plays up to
#                3 at 10 yards, 4 at 20, 5 at 40+; loss of 3+ = −1; TD +1.5;
#                INT −6 (4th down −2, none in the last 2 min); every fumble
#                −1.7…−4.0 by how often that kind is lost; turnover within 20
#                of a goal line −1; DPI and intentional grounding as passes,
#                false start / delay of game for the offense only; aborted
#                snaps offense only.
#   baseline     each play against the average for its down × distance ×
#                field zone (season-normalised, v7.0); red zone ×1.20 offense,
#                ×1.05 defense.
#   adjustment   opponent adjustment (two-way FE here); weekly: FO phase-in
#                (none through week 3, 40% at week 4, +10%/week, full at 10).
#   ST           not rebuilt play-by-play: net ST EPA per game as a stand-in.
# Part 1 — match: r of the rebuilt offense / defense / total with FO's final
#   season DVOA (late-2020 re-run, one formula for all years), DEV 2001–15,
#   within season. Documented constants (θ_FO); then a coordinate search on
#   the constants (θ_cal) to see which ones FO's numbers pin down; ablations.
#   EPA on the same plays as a reference.
# Part 2 — what drives prediction: weekly rebuilt DVOA (through week w−1,
#   phase-in, constants from other seasons) on the weekly-DVOA games, vs FO's
#   own weekly DVOA, xEPA, wEPA; each piece removed in turn; and whether the
#   part of FO's DVOA we don't rebuild (residual) predicts margin.
# options(dvoa_rev_lib = TRUE) before sourcing: play inputs and functions only.
# DEV only; no VAL/TEST. Output: data/processed/dvoa_reverse_*_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
E <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "dvoa_hyp_extra_dev.parquet"))
stopifnot(identical(E$game_id, P$game_id), identical(E$play_id, P$play_id))
tick <- function(..., .envir = parent.frame()) cli::cli_alert_info(paste(format(Sys.time(), "%H:%M:%S"), ...), .envir = .envir)

# --- play inputs -------------------------------------------------------------------------------------------
yl <- coalesce(P$yardline_100, 50); need <- pmax(coalesce(P$ydstogo, 10), 1); d4 <- pmin(dn, 4)
pen <- coalesce(E$penalty_type, ""); nop <- pt == "no_play"
dpi <- nop & pen == "Defensive Pass Interference"; ig <- nop & pen == "Intentional Grounding"
fsdg <- nop & pen %in% c("False Start", "Delay of Game")
two <- coalesce(P$is_two_pt, FALSE)
scrim <- is_scrim & !two
ab <- (z(E$aborted_play) | (f_fum & z(E$fumble_not_forced))) & scrim
turnover <- f_int | f_lost
pyd <- coalesce(P$penalty_yards, 0)
g_all <- case_when(dpi ~ pyd, ig | fsdg ~ -pyd, TRUE ~ yg)
conv_all <- (dpi) | ((z(P$first_down) | z(P$touchdown)) & !turnover & !nop)
ispot <- yl - coalesce(P$air_yards, 8)
late <- coalesce(P$game_seconds_remaining, 999) <= 120
p_lost_type <- local({ k <- f_fum & scrim; p <- tapply(f_lost[k], fum_type[k], mean); coalesce(as.vector(p[fum_type]), mean(p)) })
zone <- cut(yl, c(-1, 10, 20, 40, 60, 80, 100))
cell <- interaction(pmin(d4, 3), cut(need, c(0, 1, 2, 4, 7, 10, 15, 999)), zone, drop = TRUE)
rz <- yl <= 20

TH_FO <- list(t1 = .45, t2 = .60, fe = 2.75, big = 1, loss = -1, td = 1.5, int = -6, int4 = -2, fum = 1, tovg = -1,
              rz_o = 1.20, rz_d = 1.05, pen = TRUE, ab_off = TRUE)
sv_val <- function(th) {
  thr <- c(th$t1, th$t2, 1, 1)[d4] * need; g <- g_all
  succ <- if_else(d4 >= 3, conv_all, g >= thr)
  big <- 1 + th$big * (approx(c(-999, 0, 10, 20, 40, 999), c(0, 0, 3, 4, 5, 5), g)$y - 1)
  val <- case_when(succ & conv_all ~ pmax(1, big), succ ~ pmin(pmax(1, big), 1 + .5 * th$big),
                   g > 0 ~ pmin(g / thr, 1)^th$fe, g <= -3 ~ th$loss, TRUE ~ -th$loss * g / 3)
  val <- val + th$td * (z(P$touchdown) & !turnover & !nop)
  int_v <- case_when(d4 == 4 & late ~ 0, d4 == 4 ~ th$int4, TRUE ~ th$int) + th$tovg * ((ispot <= 20 | ispot >= 80) & d4 < 4)
  val <- ifelse(f_int, int_v, val)
  val <- ifelse(f_fum & scrim, val - th$fum * (1.7 + 2.3 * p_lost_type) + th$tovg * (f_lost & (yl <= 20 | yl >= 80)), val)
  val
}
masks <- function(th) {
  o <- scrim | (th$pen & (dpi | ig | fsdg)); d <- scrim | (th$pen & (dpi | ig))
  if (th$ab_off) d <- d & !ab
  list(o = o, d = d)
}
# deviation from the cell baseline; base_from: rows whose means define the baseline (default: same season)
dev_of <- function(val, mk, rows, base_rows = rows) {
  b <- tapply(val[base_rows][mk[base_rows]], cell[base_rows][mk[base_rows]], mean)
  out <- val[rows] - coalesce(as.vector(b[cell[rows]]), mean(val[base_rows][mk[base_rows]])); out[!mk[rows]] <- 0; out
}

# --- team ratings for a play set -----------------------------------------------------------------------------
# S from week_S(); returns adjusted (FE) and plain (noadj) offense/defense on success-point deviations
team_sv <- function(S, th, val, base_rows = S$rows, ridge = 0) {
  mk <- masks(th); r <- S$rows
  devo <- devd <- numeric(nrow(P))
  dv <- dev_of(val, mk$o, r, base_rows); devo[r] <- dv * ifelse(rz[r], th$rz_o, 1)
  dd <- dev_of(val, mk$d, r, base_rows); devd[r] <- dd * ifelse(rz[r], th$rz_d, 1)
  wo <- as.numeric(mk$o); wd <- as.numeric(mk$d)
  fa <- \(v, w) fe_season(S, v, w, ridge = ridge); fu <- \(v, w) fe_season(S, v, w, noadj = TRUE)
  list(off = fa(devo, wo)$off, def = fa(devd, wd)$def, off_u = fu(devo, wo)$off, def_u = fu(devd, wd)$def)
}
st_net <- function(S) {                                   # net ST EPA per game (stand-in for ST DVOA)
  r <- S$rows[is_st[S$rows]]
  so <- tapply(P$epa[r], factor(P$posteam[r], S$teams), sum, default = 0); sd_ <- tapply(P$epa[r], factor(P$defteam[r], S$teams), sum, default = 0)
  gp <- tapply(P$game_id[S$rows], factor(P$posteam[S$rows], S$teams), \(x) length(unique(x)), default = 0)
  as.vector((so - sd_) / pmax(gp, 1))
}

if (!isTRUE(getOption("dvoa_rev_lib"))) {   # R/88 sources the definitions only
# --- Part 1: match FO's final season DVOA ------------------------------------------------------------------
FIN <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_final.csv"), show_col_types = FALSE) |> filter(season %in% as.integer(SS))
SFULL <- map(SS |> set_names(), \(s) week_S(as.integer(s), 99))
fin_of <- map(SS |> set_names(), \(s) { f <- FIN |> filter(season == as.integer(s)); f[match(SFULL[[s]]$teams, f$team), ] })
stopifnot(!anyNA(map_dbl(fin_of, \(f) sum(f$off_dvoa))))
STF <- map(SS |> set_names(), \(s) st_net(SFULL[[s]]))

match_score <- function(th, adj = TRUE) {
  val <- sv_val(th)
  map_dfr(SS, function(s) { R <- team_sv(SFULL[[s]], th, val); f <- fin_of[[s]]
    o <- if (adj) R$off else R$off_u; d <- if (adj) R$def else R$def_u
    tibble(season = s, off = cor(o, f$off_dvoa), def = cor(d, f$def_dvoa), od = cor(o - d, f$off_dvoa - f$def_dvoa),
           tot = cor(lm.fit(cbind(1, o - d, STF[[s]]), f$total_dvoa)$fitted.values, f$total_dvoa)) })
}
msum <- \(m) m |> summarise(across(c(off, def, od, tot), mean))
obj <- \(th) with(msum(match_score(th)), (off + def) / 2)

# EPA reference on the same plays (scrimmage + DVOA penalties; FE)
epa_ref <- map_dfr(SS, function(s) { S <- SFULL[[s]]; mk <- masks(TH_FO); f <- fin_of[[s]]
  o <- fe_season(S, P$epa, as.numeric(mk$o))$off; d <- fe_season(S, P$epa, as.numeric(mk$d))$def
  x <- xepa_cols(S, s, solver = \(S2, v, w) fe_season(S2, v, w))
  tibble(season = s, epa_off = cor(o, f$off_dvoa), epa_def = cor(d, f$def_dvoa), epa_od = cor(o - d, f$off_dvoa - f$def_dvoa),
         xepa_off = cor(x[, "OFF"], f$off_dvoa), xepa_def = cor(-x[, "DEF"], f$def_dvoa)) })
cli::cli_h1("Part 1: rebuilt DVOA vs FO final DVOA (DEV 2001–15, r within season, mean)")
cat("EPA / xEPA columns on the same plays:\n"); print(epa_ref |> summarise(across(-season, \(x) round(mean(x), 3))))
M_FO <- match_score(TH_FO); M_FO_u <- match_score(TH_FO, adj = FALSE)
cat("Documented constants (θ_FO), opponent-adjusted:\n"); print(msum(M_FO) |> mutate(across(everything(), \(x) round(x, 3))))
cat("θ_FO without opponent adjustment (VOA):\n"); print(msum(M_FO_u) |> mutate(across(everything(), \(x) round(x, 3))))
tick("part 1 reference done")

# coordinate search (2 passes) on the constants
GRID <- list(t1 = c(.35, .40, .45, .50, .55), t2 = c(.50, .55, .60, .65, .70), fe = c(1, 1.5, 2, 2.75, 4, 6), big = c(0, .25, .5, 1, 1.5, 2),
             loss = c(0, -.5, -1, -1.5, -2), td = c(0, .75, 1.5, 2.5, 4), int = c(-3, -4.5, -6, -8, -10), fum = c(0, .5, 1, 1.5, 2),
             tovg = c(0, -1, -2), rz_o = c(1, 1.1, 1.2, 1.35), rz_d = c(1, 1.05, 1.2), pen = c(FALSE, TRUE), ab_off = c(FALSE, TRUE))
th <- TH_FO; best <- obj(th); trace <- tibble()
for (pass in 1:2) for (p in names(GRID)) {
  sc_p <- map_dbl(GRID[[p]], \(v) { t2 <- th; t2[[p]] <- v; obj(t2) })
  trace <- bind_rows(trace, tibble(pass, param = p, value = as.character(GRID[[p]]), obj = sc_p))
  if (max(sc_p) > best + 1e-5) { th[[p]] <- GRID[[p]][which.max(sc_p)]; best <- max(sc_p) }
  tick("pass {pass} {p} = {th[[p]]}: {round(best, 4)}") }
TH_CAL <- th
cat("Calibrated constants (θ_cal) vs documented:\n")
print(tibble(param = names(TH_FO), documented = map_chr(TH_FO, as.character), calibrated = map_chr(TH_CAL[names(TH_FO)], as.character)), n = Inf)
M_CAL <- match_score(TH_CAL)
print(bind_rows(msum(M_FO) |> mutate(set = "θ_FO"), msum(M_CAL) |> mutate(set = "θ_cal")) |> mutate(across(where(is.double), \(x) round(x, 3))))
cat("Search surface (pass 2; mean of offense and defense r):\n")
print(trace |> filter(pass == 2) |> group_by(param) |> summarise(range = round(max(obj) - min(obj), 4), best = value[which.max(obj)], .groups = "drop") |> arrange(desc(range)), n = Inf)

# ablations from θ_FO: each piece switched to its "plain" setting
ABL <- list(no_fraction = list(fe = 50), no_bigplay = list(big = 0), no_loss_pen = list(loss = 0), no_td_bonus = list(td = 0),
            int_mild = list(int = -3), no_fum_pen = list(fum = 0), no_tov_goal = list(tovg = 0), no_redzone = list(rz_o = 1, rz_d = 1),
            no_penalties = list(pen = FALSE), ab_both = list(ab_off = FALSE), thr_50_50 = list(t1 = .5, t2 = .5))
M_ABL <- imap_dfr(ABL, \(a, nm) msum(match_score(modifyList(TH_FO, a))) |> mutate(ablation = nm, .before = 1)) |>
  mutate(d_off = off - msum(M_FO)$off, d_def = def - msum(M_FO)$def)
cat("Ablations from θ_FO (Δr vs θ_FO; negative = that piece helps match FO):\n"); print(M_ABL |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
write_parquet(bind_rows(M_FO |> mutate(set = "fo"), M_FO_u |> mutate(set = "fo_voa"), M_CAL |> mutate(set = "cal")), file.path(PROJ_ROOT, "data", "processed", "dvoa_reverse_match_dev.parquet"))
tick("part 1 done")

# --- Part 2: weekly rebuilt DVOA as a predictor --------------------------------------------------------------
lam_fo <- \(t) pmin(pmax(0.4 + 0.1 * (t - 4), 0), 1) * (t >= 4)
WV <- c(list(fo = list(th = TH_FO), cal = list(th = TH_CAL), fo_fulladj = list(th = TH_FO, lam = \(t) 1), fo_noadj = list(th = TH_FO, lam = \(t) 0)),
        imap(ABL, \(a, nm) list(th = modifyList(TH_FO, a))))
VALS <- map(WV, \(v) sv_val(v$th))
weekly <- map_dfr(SEAS, function(s) {
  wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
  other <- which(seas != s & P$week <= 17)
  map_dfr(wks, function(w) { S <- week_S(s, w); t <- w - 1; st <- st_net(S)
    imap_dfr(WV, function(v, nm) { R <- team_sv(S, v$th, VALS[[nm]], base_rows = other, ridge = RIDGE); l <- (v$lam %||% lam_fo)(t)
      tibble(season = s, week = w, team = S$teams, variant = nm, od = l * (R$off - R$def) + (1 - l) * (R$off_u - R$def_u), st = st) }) }) })
tick("weekly rebuilt DVOA done")
# total = a·(off − def) + c·ST, a and c from FO's final DVOA in the other seasons (scale only)
sc_fin <- map_dfr(SS, \(s) { f <- fin_of[[s]]; R <- team_sv(SFULL[[s]], TH_FO, VALS$fo); tibble(season = as.integer(s), od = R$off - R$def, st = STF[[s]], y = f$total_dvoa) })
k <- \(s, w, t) paste(s, w, t)
for (nm in names(WV)) { d <- weekly |> filter(variant == nm)
  tot <- map_dbl(seq_len(nrow(d)), \(i) 0)
  for (s in SEAS) { tr <- sc_fin |> filter(season != s); cf <- lm.fit(cbind(tr$od, tr$st), tr$y)$coefficients; i <- d$season == s; tot[i] <- cf[1] * d$od[i] + cf[2] * d$st[i] }
  v <- setNames(tot, k(d$season, d$week, d$team))
  G[[paste0("r_", nm)]] <- ifelse(G$week >= 2, v[k(G$season, G$week, G$home_team)] - v[k(G$season, G$week, G$away_team)], 0) }
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
dvk <- setNames(dv$total_dvoa, k(dv$season, dv$through_week, dv$team))
D <- G |> mutate(dvoa = dvk[k(season, week - 1, home_team)] - dvk[k(season, week - 1, away_team)], wepa = wepa_adj) |> filter(!is.na(dvoa))
# how closely the rebuilt weekly number tracks FO's weekly DVOA (game differences)
cli::cli_h1("Part 2: weekly rebuilt DVOA")
cat("r(rebuilt − , FO weekly DVOA) on game differences, by bucket:\n")
print(map_dfr(names(WV), \(nm) D |> group_by(bucket) |> summarise(r = cor(.data[[paste0("r_", nm)]], dvoa), .groups = "drop") |> mutate(variant = nm)) |>
        mutate(r = round(r, 3)) |> pivot_wider(names_from = bucket, values_from = r), n = Inf)
sd2 <- make_scorer(D, all_label = "2-17")
RM <- c("dvoa", "xepa", "wepa", paste0("r_", names(WV)))
for (lab in c("2009–15", "2003–15")) { keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Prediction r on the weekly-DVOA games, {lab}")
  print(sd2$wide(map_dfr(RM, \(m) sd2$summ(m, keep, m))), n = Inf, width = 200)
  print(bind_rows(map(paste0("r_", names(WV)), \(m) sd2$pair(m, "r_fo", keep))) |> filter(bucket %in% c("5-8", "2-17")) |>
          mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200) }
# does the part of FO's DVOA we don't rebuild predict margin? (LOSO, within D)
D$resid <- NA_real_
for (s in unique(D$season)) { tr <- D$season != s; cf <- lm.fit(cbind(1, D$r_cal[tr]), D$dvoa[tr])$coefficients; D$resid[!tr] <- D$dvoa[!tr] - cbind(1, D$r_cal[!tr]) %*% cf }
cat("\nMargin ~ rebuilt + residual (pooled, standardized coefficients):\n")
print(summary(lm(scale(margin) ~ scale(r_cal) + scale(resid) + home, D))$coefficients |> round(4))
print(D |> group_by(bucket) |> summarise(r_resid_margin = round(cor(resid, margin), 3), r_dvoa_rebuilt = round(cor(dvoa, r_cal), 3)))
write_parquet(D |> select(game_id, season, week, bucket, margin, dvoa, xepa, wepa, resid, starts_with("r_")), file.path(PROJ_ROOT, "data", "processed", "dvoa_reverse_weekly_dev.parquet"))
saveRDS(list(TH_FO = TH_FO, TH_CAL = TH_CAL, trace = trace, ablation = M_ABL, epa_ref = epa_ref), file.path(PROJ_ROOT, "data", "processed", "dvoa_reverse_fit_dev.rds"))
cli::cli_alert_success("Wrote dvoa_reverse_match_dev.parquet, dvoa_reverse_weekly_dev.parquet, dvoa_reverse_fit_dev.rds")
}
