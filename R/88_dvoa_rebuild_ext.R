# =============================================================================
# 88_dvoa_rebuild_ext.R
# Follow-ups to R/87 (rebuilt DVOA). R/87: the rebuild (FO's documented
# constants, FO phase-in) tracks FO's weekly DVOA at r 0.94–0.96 and
# reproduces its weeks 5–8 edge over xEPA; the big-play bonus drives it. FO's
# DVOA has a predictive part the rebuild misses in weeks 9–17 (not ST). Two
# documented DVOA pieces the rebuild leaves out:
#   gs     baseline by game state: FO compares each play to plays with the
#          same "time remaining and lead or deficit" (methods page; v6.0
#          4th-quarter baselines). Here: down × distance × zone × win-
#          probability state (xEPA's 5 game-script states), other seasons.
#   type   opponent adjustment by play type (passes for the opponent's pass
#          defense, runs for its run defense), as R/86 opp_type.
# Then: the rebuilt DVOA as a second in-season term in the adopted weekly
# blend (its own weight and fade), and on its own vs xEPA, on all games.
# DEV 2003–15 weekly; rest games out. Output: dvoa_rebuild_ext_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(dvoa_rev_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "87_dvoa_reverse.R"))
FIT <- readRDS(file.path(PROJ_ROOT, "data", "processed", "dvoa_reverse_fit_dev.rds")); TH_FO <- FIT$TH_FO
cell_gs <- interaction(cell, gs_state, drop = TRUE)
TYPES <- case_when(pt == "pass" | dpi | ig ~ 1L, pt == "run" ~ 2L, TRUE ~ 3L)   # DPI / grounding count as passes (FO)
fe_type <- function(S, v, w, ridge) {
  ty <- TYPES[S$rows]; ww <- w[S$rows]; vv <- v[S$rows]
  po <- factor(P$posteam[S$rows], S$teams); de <- factor(P$defteam[S$rows], S$teams); off <- 0; def <- 0
  for (t in 1:3) { k <- ty == t & ww > 0; if (!any(k)) next
    f <- fe_season(sub_S(S, ty == t), v, w, ridge = max(ridge, 5)); mu <- sum(ww[k] * vv[k]) / sum(ww[k])   # ridge floor: type 3 (FS/DOG) is sparse
    off <- off + as.vector(tapply(ww * (ty == t), po, sum, default = 0)) * (mu + f$off)
    def <- def + as.vector(tapply(ww * (ty == t), de, sum, default = 0)) * (mu + f$def) }
  off <- off / pmax(as.vector(tapply(ww, po, sum, default = 0)), 1e-9); def <- def / pmax(as.vector(tapply(ww, de, sum, default = 0)), 1e-9)
  list(off = off - mean(off), def = def - mean(def))
}
dev_cell <- function(val, mk, rows, base_rows, cv) {
  b <- tapply(val[base_rows][mk[base_rows]], cv[base_rows][mk[base_rows]], mean)
  out <- val[rows] - coalesce(as.vector(b[cv[rows]]), mean(val[base_rows][mk[base_rows]])); out[!mk[rows]] <- 0; out
}
team_sv2 <- function(S, th, val, base_rows, ridge, cv = cell, type = FALSE) {
  mk <- masks(th); r <- S$rows; devo <- devd <- numeric(nrow(P))
  devo[r] <- dev_cell(val, mk$o, r, base_rows, cv) * ifelse(rz[r], th$rz_o, 1)
  devd[r] <- dev_cell(val, mk$d, r, base_rows, cv) * ifelse(rz[r], th$rz_d, 1)
  wo <- as.numeric(mk$o); wd <- as.numeric(mk$d)
  fa <- if (type) \(v, w) fe_type(S, v, w, ridge) else \(v, w) fe_season(S, v, w, ridge = ridge)
  fu <- \(v, w) fe_season(S, v, w, noadj = TRUE)
  list(off = fa(devo, wo)$off, def = fa(devd, wd)$def, off_u = fu(devo, wo)$off, def_u = fu(devd, wd)$def)
}
lam_fo <- \(t) pmin(pmax(0.4 + 0.1 * (t - 4), 0), 1) * (t >= 4)
WV <- list(fo = list(cv = cell, type = FALSE), fo_gs = list(cv = cell_gs, type = FALSE),
           fo_type = list(cv = cell, type = TRUE), fo_gs_type = list(cv = cell_gs, type = TRUE))
val <- sv_val(TH_FO)

# scale: total = a·(off − def) + c·ST from FO's final DVOA in the other seasons, per variant
SFULL <- map(SS |> set_names(), \(s) week_S(as.integer(s), 99))
FIN <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_final.csv"), show_col_types = FALSE) |> filter(season %in% as.integer(SS))
SCF <- map(WV, \(v) map_dfr(SS, \(s) { S <- SFULL[[s]]; f <- FIN |> filter(season == as.integer(s)); f <- f[match(S$teams, f$team), ]
  R <- team_sv2(S, TH_FO, val, S$rows, 0, v$cv, v$type)
  tibble(season = as.integer(s), od = R$off - R$def, st = st_net(S), y = f$total_dvoa, off = cor(R$off, f$off_dvoa), def = cor(R$def, f$def_dvoa)) }))
cat("Match to FO final DVOA (r within season, mean):\n")
print(imap_dfr(SCF, \(d, nm) d |> summarise(off = mean(off), def = mean(def)) |> mutate(variant = nm)) |> mutate(across(where(is.double), \(x) round(x, 3))))
tick("full-season match done")

weekly <- map_dfr(SEAS, function(s) {
  wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]; other <- which(seas != s & P$week <= 17)
  map_dfr(wks, function(w) { S <- week_S(s, w); l <- lam_fo(w - 1); st <- st_net(S)
    imap_dfr(WV, function(v, nm) { R <- team_sv2(S, TH_FO, val, other, RIDGE, v$cv, v$type)
      tibble(season = s, week = w, team = S$teams, variant = nm, od = l * (R$off - R$def) + (1 - l) * (R$off_u - R$def_u), st = st) }) }) })
tick("weekly done")
k <- \(s, w, t) paste(s, w, t)
for (nm in names(WV)) { d <- weekly |> filter(variant == nm); tot <- numeric(nrow(d))
  for (s in SEAS) { tr <- SCF[[nm]] |> filter(season != s); cf <- lm.fit(cbind(tr$od, tr$st), tr$y)$coefficients; i <- d$season == s; tot[i] <- cf[1] * d$od[i] + cf[2] * d$st[i] }
  v <- setNames(tot, k(d$season, d$week, d$team))
  G[[paste0("r_", nm)]] <- ifelse(G$week >= 2, v[k(G$season, G$week, G$home_team)] - v[k(G$season, G$week, G$away_team)], 0) }

# blends: adopted, + rebuilt DVOA as a second fading term
A <- stageA(c("p_xepa", "p2_tot", "qbp")); pre <- A$pred
blend_X <- function(cols) {
  X_of <- function(K) { h <- K / (K + G$n); X <- cbind(pre = pre, pre_h = pre * h)
    for (c in cols) X <- cbind(X, G[[c]], G[[c]] * h)
    cbind(X, qbv = G$qbv, qbc = G$qbc, home = G$home) }
  pred <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s
    inner <- map_dbl(FADE_KS, function(K) { X <- X_of(K); mean(map_dbl(setdiff(SEAS, s), function(i) {
      a <- tr & G$season != i; b <- G$season == i; cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) })
    X <- X_of(FADE_KS[which.max(inner)]); cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; kk <- colnames(X) != "home"
    pred[!tr] <- X[!tr, kk] %*% cf[kk] }
  pred }
G$b_base <- blend_X("xepa"); stopifnot(max(abs(G$b_base - stageB_smooth(pre))) < 1e-9)
for (nm in names(WV)) G[[paste0("b_x_", nm)]] <- blend_X(c("xepa", paste0("r_", nm)))
G$b_wepa_x <- blend_X(c("xepa", "wepa_adj"))
G$b_fo_only <- blend_X("r_fo")
tick("blends done")

sc <- make_scorer(G, all_label = "1-17")
cli::cli_h1("All games, DEV 2003–15 (weeks 2–17 for in-season terms alone)")
print(sc$wide(map_dfr(c("xepa", "wepa_adj", paste0("r_", names(WV)), "b_base", paste0("b_x_", names(WV)), "b_wepa_x", "b_fo_only", "spread_line"), sc$summ)), n = Inf, width = 200)
pp <- bind_rows(map(paste0("r_", names(WV)), \(m) sc$pair(m, "xepa")), map(paste0("r_", names(WV)[-1]), \(m) sc$pair(m, "r_fo")),
                map(c(paste0("b_x_", names(WV)), "b_wepa_x", "b_fo_only"), \(m) sc$pair(m, "b_base")))
print(pp |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("2009–15 vs nfelo")
print(sc$wide(map_dfr(c("b_base", paste0("b_x_", names(WV)), "nfelo_live"), \(m) sc$summ(m, nf_seasons, m))), width = 200)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE) |> filter(season %in% 2001:2015)
dvk <- setNames(dv$total_dvoa, k(dv$season, dv$through_week, dv$team))
D <- G |> mutate(dvoa = dvk[k(season, week - 1, home_team)] - dvk[k(season, week - 1, away_team)]) |> filter(!is.na(dvoa))
sd2 <- make_scorer(D, all_label = "2-17")
for (lab in c("2009–15", "2003–15")) { keep <- if (lab == "2009–15") nf_seasons else \(d) TRUE
  cli::cli_h2("Weekly-DVOA games, {lab}")
  print(sd2$wide(map_dfr(c("dvoa", "xepa", "wepa_adj", paste0("r_", names(WV))), \(m) sd2$summ(m, keep, m))), width = 200)
  cat("r(rebuilt, FO weekly DVOA) by bucket:\n")
  print(D |> filter(if (lab == "2009–15") season >= 2009 else TRUE) |> group_by(bucket) |>
          summarise(across(all_of(paste0("r_", names(WV))), \(x) round(cor(x, dvoa), 3))), width = 200) }
write_parquet(G |> select(game_id, season, week, bucket, margin, starts_with("r_"), starts_with("b_")), file.path(PROJ_ROOT, "data", "processed", "dvoa_rebuild_ext_dev.parquet"))
cli::cli_alert_success("Wrote dvoa_rebuild_ext_dev.parquet")
