# =============================================================================
# 102_export_xepa_verify.R
# Verification pack for xEPA (user, 2026-12-20: check xEPA independently in
# RStudio on a laptop, before moving on to the QB and preseason models).
# Exports every layer of the adopted xEPA so each step can be rebuilt with
# plain R and checked against the next:
#   1 plays.parquet        play values: plain EPA, each adjustment's delta, the
#                          final offense / defense values (view A train plays)
#   2 team_columns.csv     OFF, DEF, sack, incd per team-season (full, odd, even)
#   3 weights.csv          xEPA weights per fold (season left out)
#   4 games_heldout.csv    full-season test: held-out games, xEPA and plain EPA
#                          predictions (home − away)
#   5 team_week.csv        weekly columns and xEPA per team, from plays before
#                          the week (ridge 60)
#   6 games_weekly.csv     weekly game predictions, 2003–15, with plain EPA,
#                          wEPA and DVOA (rest games out)
#   7 constants/           third-down lookup, game-script effects, INT constants
#   README.md              formulas and the numbers to reproduce (written here,
#                          from these same files)
# Before writing, the team columns are rebuilt from plays.parquet with lm() and
# must match (the recipe in the README is the one checked here).
# Output: data/processed/verify_xepa/ (gitignored: DVOA is FO data).
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
source(file.path(PROJ_ROOT, "R", "_points_scorer.R"))
stopifnot(H_SPLIT == "DEV", XEPA_OPP_TYPE, XEPA_GS, XEPA_BLK, isFALSE(XEPA_SS), !is.null(THIRD_OFF))
OUT <- file.path(PROJ_ROOT, "data", "processed", "verify_xepa"); dir.create(file.path(OUT, "constants"), recursive = TRUE, showWarnings = FALSE)
r6 <- \(x) round(x, 6)

# --- 1. play values ---------------------------------------------------------------------------------------
cfg0 <- modifyList(FULLCFG, list(fum = FALSE, sr = FALSE, sackdepth = FALSE, fgdef = FALSE))
b0 <- base_vals(cfg0); stopifnot(isTRUE(all.equal(b0$vo, P$epa)))
b1 <- base_vals(modifyList(cfg0, list(fum = TRUE))); b2 <- base_vals(modifyList(cfg0, list(fum = TRUE, sr = TRUE)))
b3 <- base_vals(modifyList(cfg0, list(fum = TRUE, sr = TRUE, sackdepth = TRUE)))
stopifnot(max(abs(b3$vo - bv$vo)) < 1e-12, max(abs(bv$vd - adj_fg(b3$vd))) < 1e-12)
D_FUM <- b1$vo - P$epa; D_INTRET <- b2$vo - b1$vo; D_SACK <- b3$vd - b2$vd; D_FG <- bv$vd - b3$vd
subset_parts <- function(rows, s) {                  # the pieces that depend on which plays are in the sample
  vd_int <- int_model_vd(bv$vd, bv$vo, rows, s, idelta); a <- third_adj(rows, s)
  tibble(d_intmodel = (vd_int - bv$vd)[rows], d_third_off = THIRD_OFF(rows, s)[rows], d_third_def = a$def[rows])
}
PL <- map_dfr(SS, function(s) {
  SB <- subsets(s); rows <- SB$full$rows; ro <- SB$odd$rows; re <- SB$even$rows
  full <- subset_parts(rows, s)
  hv <- bind_rows(subset_parts(ro, s) |> mutate(r = ro), subset_parts(re, s) |> mutate(r = re))
  hv <- hv[match(rows, hv$r), ]
  g <- GS_SHIFT[[s]]; k <- BLK_SHIFT[[s]]; tn <- TEN_SHIFT[[s]]
  d <- tibble(season = as.integer(s), week = P$week[rows], game_id = P$game_id[rows], play_id = P$play_id[rows],
              posteam = P$posteam[rows], defteam = P$defteam[rows], is_home = P$is_home[rows],
              half = if_else(P$week[rows] %% 2 == 1, "odd", "even"),
              play_group = c("pass", "run", "other")[OPP_TYPE[rows]], w = bv$w[rows], epa = P$epa[rows],
              d_fum = D_FUM[rows], d_intret = D_INTRET[rows], d_sackdepth = D_SACK[rows], d_fgdef = D_FG[rows],
              d_intmodel = full$d_intmodel, d_third_off = full$d_third_off, d_third_def = full$d_third_def,
              d_ten = tn[rows], d_gs_off = g$vo[rows], d_gs_def = g$vd[rows], d_blk_off = k$vo[rows], d_blk_def = k$vd[rows],
              d_intmodel_half = hv$d_intmodel, d_third_off_half = hv$d_third_off, d_third_def_half = hv$d_third_def,
              sack = as.integer(f_sack[rows]), incd_value = (P$epa * depth * f_inc)[rows]) |>
    mutate(vo = epa + d_fum + d_intret + d_third_off + d_ten + d_gs_off + d_blk_off,
           vd = epa + d_fum + d_intret + d_sackdepth + d_fgdef + d_intmodel + d_third_def + d_ten + d_gs_def + d_blk_def,
           vo_half = vo - d_third_off + d_third_off_half, vd_half = vd - d_intmodel - d_third_def + d_intmodel_half + d_third_def_half)
  x <- xepa_values(rows, s); stopifnot(max(abs(d$vo - x$vo[rows])) < 1e-9, max(abs(d$vd - x$vd[rows])) < 1e-9)
  xo <- xepa_values(ro, s); i <- match(ro, rows); stopifnot(max(abs(d$vo_half[i] - xo$vo[ro])) < 1e-9, max(abs(d$vd_half[i] - xo$vd[ro])) < 1e-9)
  d
})
stopifnot(!anyNA(PL$vo), !anyNA(PL$vd))
cli::cli_alert_success("Play values: {nrow(PL)} plays; vo and vd match xepa_values() for full and half samples")

# --- 2. team columns, and the lm() rebuild the README describes -------------------------------------------
TC <- map_dfr(SS, \(s) map_dfr(c("full", "odd", "even"), \(h) { M <- XEPA_T[[s]][[h]]
  tibble(season = as.integer(s), sample = h, team = rownames(M), OFF = M[, "OFF"], DEF = M[, "DEF"], sack = M[, "sack"], incd = M[, "incd"]) }))
lm_cols <- function(d, vo, vd) {                   # independent rebuild: lm per play group, share-weighted
  teams <- sort(unique(c(d$posteam, d$defteam)))
  one <- function(v) {
    off <- 0; def <- 0; wo <- 0; wd <- 0
    for (g in c("pass", "run", "other")) {
      k <- d$play_group == g; dg <- d[k, ] |> mutate(y = v[k], pos = factor(posteam, teams), dfn = factor(defteam, teams))
      cf <- coef(lm(y ~ is_home + pos + dfn, data = dg, weights = w))
      eo <- c(0, cf[paste0("pos", teams[-1])]); eo <- coalesce(eo, 0); ed <- c(0, cf[paste0("dfn", teams[-1])]); ed <- coalesce(ed, 0)
      eo <- eo - mean(eo); ed <- ed - mean(ed); mu <- weighted.mean(dg$y, dg$w)
      so <- tapply(dg$w, dg$pos, sum, default = 0); sd_ <- tapply(dg$w, dg$dfn, sum, default = 0)
      off <- off + so * (mu + eo); def <- def + sd_ * (mu + ed); wo <- wo + so; wd <- wd + sd_
    }
    off <- off / wo; def <- def / wd; list(off = off - mean(off), def = def - mean(def))
  }
  o <- one(vo); dd <- one(vd); sk <- one(vd * d$sack); ic <- one(d$incd_value)
  tibble(team = teams, OFF = o$off, DEF = -dd$def, sack = -sk$def, incd = -ic$def)
}
CHK <- map_dfr(c(2003L, 2012L), function(s) { d <- PL |> filter(season == s)
  bind_rows(lm_cols(d, d$vo, d$vd) |> mutate(sample = "full"),
            lm_cols(filter(d, half == "odd"), filter(d, half == "odd")$vo_half, filter(d, half == "odd")$vd_half) |> mutate(sample = "odd")) |>
    mutate(season = s) })
chk <- CHK |> inner_join(TC, by = c("season", "sample", "team"), suffix = c("_lm", ""))
dmax <- max(abs(c(chk$OFF_lm - chk$OFF, chk$DEF_lm - chk$DEF, chk$sack_lm - chk$sack, chk$incd_lm - chk$incd)))
cat(sprintf("lm() rebuild of team columns (2003 and 2012, full and odd): max diff %.1e over %d team-samples\n", dmax, nrow(chk))); stopifnot(dmax < 1e-8)

# --- 3. weights, 4. held-out games --------------------------------------------------------------------------
W <- map_dfr(SS, \(s) { f <- XEPA_FITS[[s]]; tibble(fold_season = as.integer(s), lambda = f$lam, OFF = f$b["OFF"], DEF = f$b["DEF"], sack = f$b["sack"], incd = f$b["incd"]) })
RT <- TC |> filter(sample == "full") |> left_join(W, by = c("season" = "fold_season"), suffix = c("", "_w")) |>
  mutate(xepa = OFF * OFF_w + DEF * DEF_w + sack * sack_w + incd * incd_w) |> select(season, team, xepa)
stopifnot(max(abs(RT$xepa - unlist(map(SS, \(s) XEPA_R$A[[s]][RT$team[RT$season == as.integer(s)]])))) < 1e-9)
PLAIN <- rate(H, list(v_off = P$epa), "A")
GH <- map_dfr(SS, \(s) { S <- H$A[[s]]; x <- setNames(XEPA_R$A[[s]], S$teams); p <- setNames(PLAIN[[s]]$rating, S$teams)
  S$g |> transmute(season = as.integer(s), game_id, home_team, away_team, neutral, margin,
                   xepa_pred = x[home_team] - x[away_team], epa_pred = p[home_team] - p[away_team]) })
rA <- GH |> group_by(season) |> summarise(x = cor(xepa_pred, margin), e = cor(epa_pred, margin))
stopifnot(abs(mean(rA$x) - mean(score(H, XEPA_R$A, "A")$r)) < 1e-12)
cat(sprintf("Held-out games: %d; mean season r xEPA %.4f, plain EPA %.4f\n", nrow(GH), mean(rA$x), mean(rA$e)))

# --- 5. weekly columns and ratings, 6. weekly games --------------------------------------------------------
TW <- map_dfr(SEAS, function(s) { sc <- as.character(s); b <- BETA[[sc]]
  wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
  map_dfr(wks, \(w) { S <- week_S(s, w); M <- xepa_cols(S, sc, solver = fe)
    tibble(season = s, week = w, team = S$teams, OFF = M[, "OFF"], DEF = M[, "DEF"], sack = M[, "sack"], incd = M[, "incd"],
           xepa = as.vector(M[, names(b), drop = FALSE] %*% b)) }) })
tw_b <- readRDS(file.path(PROJ_ROOT, "data", "processed", "xepa_drop_one", "base.rds"))$TW
stopifnot(max(abs(TW$xepa - tw_b$x[match(paste(TW$season, TW$week, TW$team), paste(tw_b$season, tw_b$week, tw_b$team))]), na.rm = TRUE) < 1e-9)
dv <- read_csv(file.path(PROJ_ROOT, "data", "external", "dvoa", "dvoa_weekly.csv"), show_col_types = FALSE)
dk <- setNames(dv$total_dvoa, paste(dv$season, dv$through_week, dv$team))
GW <- G |> transmute(season, week, bucket = as.character(bucket), game_id, home_team, away_team, home, margin,
                     xepa = if_else(week >= 2, xepa, NA_real_), epa = if_else(week >= 2, plain, NA_real_), wepa = if_else(week >= 2, wepa_adj, NA_real_),
                     dvoa = 100 * (dk[paste(season, week - 1, home_team)] - dk[paste(season, week - 1, away_team)]))
tk <- setNames(TW$xepa, paste(TW$season, TW$week, TW$team))
stopifnot(max(abs(GW$xepa - (tk[paste(GW$season, GW$week, GW$home_team)] - tk[paste(GW$season, GW$week, GW$away_team)])), na.rm = TRUE) < 1e-9)
sc_all <- make_scorer_pts(GW); sc_dv <- make_scorer_pts(GW |> filter(!is.na(dvoa)))
k09 <- \(d) d$season >= 2009; kall <- \(d) TRUE
LV <- bind_rows(map_dfr(c("xepa", "epa", "wepa"), \(m) bind_rows(sc_all$summ(m, kall) |> mutate(set = "all games 2003-15"),
                                                                 sc_all$summ(m, k09) |> mutate(set = "all games 2009-15"))),
                map_dfr(c("xepa", "epa", "wepa", "dvoa"), \(m) sc_dv$summ(m, kall) |> mutate(set = "games with DVOA 2003-15"))) |>
  filter(bucket %in% c("2-4", "5-8", "9-12", "13-17", "2-17"))
PR <- bind_rows(sc_all$pair("xepa", "epa", kall) |> mutate(set = "all games 2003-15"), sc_all$pair("xepa", "epa", k09) |> mutate(set = "all games 2009-15"),
                sc_dv$pair("xepa", "dvoa", kall) |> mutate(set = "games with DVOA 2003-15"), sc_dv$pair("xepa", "wepa", kall) |> mutate(set = "games with DVOA 2003-15")) |>
  filter(bucket == "2-17")
CAL <- map_dfr(c("2-4", "5-8", "9-12", "13-17"), \(bk) { d <- GW |> filter(bucket == bk, season != 2014, !is.na(xepa))
  cf <- lm.fit(cbind(d$home, d$xepa), d$margin)$coefficients; tibble(bucket = bk, home = cf[1], slope = cf[2]) })

# --- 7. constants ----------------------------------------------------------------------------------------
write_csv(read_parquet(file.path(PROJ_ROOT, "data", "processed", "third_down_lookup_dev.parquet")), file.path(OUT, "constants", "third_down_lookup.csv"))
write_csv(map_dfr(SS, \(s) GS_EFF_SEASON |> filter(season != s) |> group_by(side, state = st) |> summarise(effect = weighted.mean(d, n), .groups = "drop") |>
                    mutate(fold_season = as.integer(s), .before = 1)), file.path(OUT, "constants", "game_script_effects.csv"))
write_csv(map_dfr(SS, \(s) tibble(fold_season = as.integer(s), league_int_rate = INTC[[s]]$lg, k_defense = INTC[[s]]$k_d, k_qb = INTC[[s]]$k_q,
                                  down = 1:4, int_minus_inc_value = idelta[[s]]$delta, inc_value = idelta[[s]]$cf)), file.path(OUT, "constants", "int_model.csv"))

# --- write ---------------------------------------------------------------------------------------------------
write_parquet(PL, file.path(OUT, "plays.parquet"))
write_csv(TC |> mutate(across(c(OFF, DEF, sack, incd), \(x) signif(x, 10))), file.path(OUT, "team_columns.csv"))
write_csv(W, file.path(OUT, "weights.csv"))
write_csv(GH, file.path(OUT, "games_heldout.csv"))
write_csv(TW, file.path(OUT, "team_week.csv"))
write_csv(GW, file.path(OUT, "games_weekly.csv"), na = "")

f4 <- \(x) sprintf("%.4f", x); f2 <- \(x) sprintf("%.2f", x)
lvtab <- LV |> select(set, method, bucket, rmse) |> mutate(rmse = f2(rmse)) |> pivot_wider(names_from = bucket, values_from = rmse)
md_tab <- function(d) { h <- paste0("| ", paste(names(d), collapse = " | "), " |"); s <- paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|")
  c(h, s, apply(d, 1, \(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
README <- c(
  "# xEPA verification pack", "",
  sprintf("Written %s by R/102_export_xepa_verify.R from the adopted xEPA (development seasons 2001-15). Every expected number below was computed from these same files.", Sys.Date()), "",
  "Read the parquet file with `arrow::read_parquet()`; the rest are CSV.", "",
  "## Step 1: play values (plays.parquet)", "",
  sprintf("%s plays: the view A training plays (each team's games except its last 4) of every season. One row per play.", format(nrow(PL), big.mark = ",")), "",
  "- `epa` plain nflfastR EPA. `w` play weight (0 for kneels and spikes, else 1). `play_group` pass / run / other. `half` odd or even week.",
  "- Offense value: `vo = epa + d_fum + d_intret + d_third_off + d_ten + d_gs_off + d_blk_off`",
  "- Defense value: `vd = epa + d_fum + d_intret + d_sackdepth + d_fgdef + d_intmodel + d_third_def + d_ten + d_gs_def + d_blk_def`",
  "- The INT model and the third-down pieces are estimated from the plays in the sample, so a half-season sample has its own values: `vo_half`, `vd_half` (with `d_intmodel_half`, `d_third_off_half`, `d_third_def_half`).",
  "- `sack` 1 on sacks. `incd_value` = epa × depth curve on incompletions (0 elsewhere).",
  "- Check 1: vo and vd equal those sums (to rounding). Constants behind the deltas for season s come from the other seasons (`constants/`).", "",
  "## Step 2: team columns (team_columns.csv)", "",
  "One season, one sample (`full` = all of the season's rows in plays.parquet; `odd`, `even` = that half, using `vo_half`, `vd_half`). For a value vector v:", "",
  "1. For each play group g (pass, run, other): weighted least squares `v ~ is_home + posteam + defteam`, weights w, on that group's plays. Take each team's offense effect and defense effect, each centered to mean 0 over the teams (unweighted). mu_g = w-weighted mean of v in the group.",
  "2. A team's offense number = sum over g of (its share of its own offensive plays in g, by w) × (mu_g + offense effect). Its defense number is the same with the plays it faced and its defense effect.",
  "3. Center each over teams (unweighted mean 0).", "",
  "Columns: `OFF` = offense number of vo; `DEF` = −defense number of vd; `sack` = −defense number of vd × sack; `incd` = −defense number of incd_value.", "",
  sprintf("Check 2: your columns match team_columns.csv. This exact recipe, with `lm()`, matched to %.0e here.", dmax), "",
  "## Step 3: weights and full-season ratings (weights.csv)", "",
  "Weights for season s are fit without season s (`fold_season` = s). xEPA = OFF·w_OFF + DEF·w_DEF + sack·w_sack + incd·w_incd, using the `full` columns.", "",
  "How the weights were fit (to refit, optional): for every game in the training plays' games, the home − away difference of the columns from the other half (odd-week games use even-half columns, and the reverse) predicts the home margin, with a home term; OFF and DEF unpenalized, sack and incd ridge-penalized (columns scaled to sd 1, λ × games), λ chosen by an inner leave-one-season-out loop. Medians: OFF 41.8, DEF 32.2, sack 0.5, incd −32.1.", "",
  "## Step 4: full-season test (games_heldout.csv)", "",
  sprintf("%s held-out games (each team's last 4). Prediction = xEPA(home) − xEPA(away); the file has it as `xepa_pred`, and plain EPA (same opponent adjustment, all plays, no adjustments, offense − defense) as `epa_pred`.", format(nrow(GH), big.mark = ",")), "",
  sprintf("Check 4: r(xepa_pred, margin) within each season, averaged over the 15 seasons = **%s** (plain EPA %s). This is the doc's 0.426.", f4(mean(rA$x)), f4(mean(rA$e))), "",
  "## Step 5: weekly ratings (team_week.csv)", "",
  "For a game in week w, the columns use all of the season's plays before week w, with the Step 2 recipe except that each team effect is ridge-penalized toward 0 (60 added to its diagonal, like 60 plays at league average), so early weeks are defined. Play values are recomputed on those plays (the INT model and third downs depend on the sample). `xepa` = the columns × the weights for that season's fold. These samples include each team's last 4 games, which plays.parquet leaves out, so this pack does not let you rebuild the weekly columns; it checks how they combine and how they score.", "",
  "Check 5: `xepa` = OFF·w_OFF + DEF·w_DEF + sack·w_sack + incd·w_incd with weights.csv.", "",
  "## Step 6: weekly game predictions and RMSE (games_weekly.csv)", "",
  sprintf("%s games, 2003-15, rest games out. `xepa`, `epa`, `wepa` = home − away weekly ratings (empty in week 1); `dvoa` = FO total DVOA through week w−1, home − away, in percentage points (empty where FO has no table). `home` = 0 at neutral sites.", format(nrow(GW), big.mark = ",")), "",
  "Scoring (RMSE in points): for each part of the season (weeks 2-4, 5-8, 9-12, 13-17) and each season s, fit `margin ~ 0 + home + x` on the other seasons' games in the same set and part of the season (games where x exists), predict season s, and take the root mean squared error over all games, each counted once. The 2009-15 rows use the same fits (trained on the other 2003-15 seasons) and score only the 2009-15 games, to line up with the nfelo and FiveThirtyEight comparisons, which start in 2009. The DVOA rows refit on the games with DVOA only.", "",
  "Check 6: your RMSEs match:", "", md_tab(lvtab), "",
  sprintf("Paired differences, weeks 2-17 (negative = xEPA better): %s", paste(sprintf("%s − %s %s (%s)", PR$a, PR$b, sprintf("%+.3f", PR$d_rmse), PR$set), collapse = "; ")), "",
  "Example calibration line (xEPA, season 2014 left out, all games 2003-15):", "", md_tab(CAL |> mutate(home = f2(home), slope = f2(slope))), "",
  "## constants/", "",
  "- `third_down_lookup.csv`: league conversion rate and the EPA value of converting vs failing, by yards to go and field zone.",
  "- `game_script_effects.csv`: per fold, the within-team effect of each win-probability band (vs close games) on offense and defense; the play-value shift is minus this.",
  "- `int_model.csv`: per fold, the league INT rate, the shrinkage constants (in attempts) for defense and QB tendency, and by down the INT value minus the incompletion value."
)
writeLines(README, file.path(OUT, "README.md"))
print(lvtab, width = 200); print(PR |> select(set, a, b, d_rmse, rmse_lo, rmse_hi))
cli::cli_alert_success("Wrote {OUT}: plays.parquet ({nrow(PL)}), team_columns.csv, weights.csv, games_heldout.csv, team_week.csv, games_weekly.csv, constants/, README.md")
