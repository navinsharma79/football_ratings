# =============================================================================
# 101_xepa_drop_one.R
# Drop-one test of the current xEPA (user, 2026-12-20: "run the drop-one test
# and update the doc"; for the walkthrough doc's adjustment table). Each
# variant removes one piece of the adopted xEPA and is otherwise identical;
# the earlier ablation (R/32, 2026-12-07) predates the third-down pull, the
# inside-10 scale, game script, blocked kicks and the play-type opponent
# adjustment.
#
# Variants (weights refit, nested LOSO, as every adopted change was tested):
#   base       adopted xEPA (must reproduce XEPA_R)
#   fum        fumbles at their actual outcome (no recovery adjustment)
#   intret     interceptions with their actual return
#   intmodel   defense credited with its actual interceptions (no INT model)
#   sackdepth  each sack at its actual yardage for the defense
#   fgdef      defense charged with actual FG makes and misses
#   kneel      kneels and spikes kept
#   third      no third-down adjustment (offense and defense)
#   ten        inside the 10s on the normal EPA scale
#   gs         no game-script adjustment
#   blk        blocked kicks at their actual value
#   opptype    one opponent-adjustment solve over all plays (not by play type)
#   sackcol    without the sack column
#   incdcol    without the incompletion-depth column
#   plain      every play-value adjustment off (fum … blk): plain EPA with
#              the same opponent adjustment and columns
#
# Scores (each variant minus base):
#   full season  view A r (team ratings from the train games → held-out
#                games; XEPA_R's 0.426), paired over seasons (compare())
#   weekly       xEPA alone, weeks 2–17, RMSE in points (_points_scorer.R)
#   preseason    s−1 and s−2 ratings rebuilt from the variant (rest games out,
#                as R/46), stage A refit: RMSE on week-1 games
#   blend        the adopted blend (R/46 stageB_smooth) refit with the
#                variant's weekly xEPA and preseason rating: RMSE weeks 1–17
# The QB terms (R/74, QB xEPA per dropback) are held fixed. DEV only.
# Output: data/processed/xepa_drop_one_dev.parquet; variant fits in
#   data/processed/xepa_drop_one/
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_variant_lib.R"))
source(file.path(PROJ_ROOT, "R", "_points_scorer.R"))
stopifnot(H_SPLIT == "DEV", XEPA_OPP_TYPE, XEPA_GS, XEPA_BLK, isFALSE(XEPA_SS))
DIR <- file.path(PROJ_ROOT, "data", "processed", "xepa_drop_one")

# --- play values with pieces removed ------------------------------------------------------------------------
BCFG <- c(fum = "fum", intret = "sr", sackdepth = "sackdepth", fgdef = "fgdef", kneel = "kneel")
PLAY_PIECES <- c(names(BCFG), "intmodel", "third", "ten", "gs", "blk")
mk <- function(drop = character(0)) {
  cf <- FULLCFG; for (k in intersect(drop, names(BCFG))) cf[[BCFG[[k]]]] <- FALSE
  same <- identical(cf, FULLCFG)
  b <- if (same) bv else base_vals(cf); id <- if (same) idelta else int_delta(b$vo)
  function(x, rows, s, wk) {
    s <- as.character(s); vo <- b$vo
    vd <- if ("intmodel" %in% drop) b$vd else int_model_vd(b$vd, vo, rows, s, id)
    if (!"third" %in% drop) { a <- third_adj(rows, s); vo <- vo + (if (is.null(THIRD_OFF)) a$off else THIRD_OFF(rows, s)); vd <- vd + a$def }
    if (!"ten" %in% drop) { d <- TEN_SHIFT[[s]]; vo <- vo + d; vd <- vd + d }
    if (!"gs" %in% drop) { g <- GS_SHIFT[[s]]; vo <- vo + g$vo; vd <- vd + g$vd }
    if (!"blk" %in% drop) { k <- BLK_SHIFT[[s]]; vo <- vo + k$vo; vd <- vd + k$vd }
    list(vo = vo, vd = vd, w = b$w)
  }
}
local({                                                    # base play values = xepa_values() exactly
  f <- mk(); for (s in c("2004", "2012")) { r <- which(seas == as.integer(s) & P$week < 9); a <- f(NULL, r, s, NA); e <- xepa_values(r, s)
    stopifnot(max(abs(a$vo[r] - e$vo[r])) < 1e-12, max(abs(a$vd[r] - e$vd[r])) < 1e-12, identical(a$w, bv$w)) }
  cli::cli_alert_success("Base play values reproduce xepa_values()")
})

T3 <- TY$t3
V <- c(list(base = list(types = T3, mod = mk())),
       map(set_names(PLAY_PIECES), \(p) list(types = T3, mod = mk(p))),
       list(opptype = list(types = NULL, mod = mk()),
            sackcol = list(types = T3, mod = mk(), cols = setdiff(XCOLS, "sack")),
            incdcol = list(types = T3, mod = mk(), cols = setdiff(XCOLS, "incd")),
            plain = list(types = T3, mod = mk(PLAY_PIECES))))
RES <- run_all(V, DIR, force = commandArgs(TRUE))
d_base <- max(abs(unlist(RES$base$R$A) - unlist(XEPA_R$A)))
cat(sprintf("base reproduces XEPA_R (view A ratings): max diff %.1e\n", d_base)); stopifnot(d_base < 1e-8)

# --- preseason ratings (s−1, s−2) and blend per variant ------------------------------------------------------
G0 <- G
pri_v <- function(v, bb) map_dfr(SEAS, function(s) {
  one <- function(t) { S <- range_S(t, 1, 99); M <- xepa_cols_v(S, as.character(t), v, RIDGE); b <- bb[[as.character(s)]]
    tibble(team = S$teams, tot = as.vector(M[, names(b), drop = FALSE] %*% b)) }
  one(s - 1) |> rename(p_tot = tot) |> left_join(one(s - 2) |> rename(p2_tot = tot), by = "team") |> mutate(season = s)
})
Gx <- add_weekly(G0, RES)
OUT <- G0 |> select(game_id, season, week, bucket, home, margin, spread_line)
for (nm in names(V)) {
  f <- file.path(DIR, paste0("pri_", nm, ".rds"))
  PR <- if (file.exists(f) && !(nm %in% commandArgs(TRUE))) readRDS(f) else { x <- pri_v(V[[nm]], RES[[nm]]$b); saveRDS(x, f); x }
  h <- G0 |> select(season, team = home_team) |> left_join(PR, by = c("season", "team"))
  a <- G0 |> select(season, team = away_team) |> left_join(PR, by = c("season", "team"))
  G <- G0; G$p_xepa <- coalesce(h$p_tot, 0) - coalesce(a$p_tot, 0); G$p2_tot <- coalesce(h$p2_tot, 0) - coalesce(a$p2_tot, 0)
  G$xepa <- Gx[[paste0("x_", nm)]]
  if (nm == "base") cat(sprintf("base preseason inputs vs adopted: p_xepa max diff %.1e, p2_tot %.1e; weekly xEPA vs G$xepa r %.6f\n",
                                max(abs(G$p_xepa - G0$p_xepa)), max(abs(G$p2_tot - G0$p2_tot)), cor(G$xepa[G$week >= 2], G0$xepa[G0$week >= 2])))
  pre <- stageA(c("p_xepa", "p2_tot", "qbp"))$pred
  OUT[[paste0("x_", nm)]] <- ifelse(G$week >= 2, G$xepa, NA_real_)
  OUT[[paste0("p_", nm)]] <- pre
  OUT[[paste0("b_", nm)]] <- stageB_smooth(pre, G)
  tick("{nm}: preseason and blend done")
}
G <- G0
cat(sprintf("base blend vs adopted blend: max diff %.2e\n", max(abs(OUT$b_base - stageB_smooth(A_PRE)))))

# --- scores -------------------------------------------------------------------------------------------------
vn <- setdiff(names(V), "base")
sc <- make_scorer_pts(OUT)
all_s <- \(d) TRUE
FULL <- map_dfr(vn, \(nm) compare(H, RES[[nm]]$R$A, RES[[nm]]$R$B, RES$base$R$A, RES$base$R$B) |> mutate(variant = nm, .before = 1))
lev <- map_dfr(names(V), \(nm) tibble(variant = nm, fullA_r = mean(score(H, RES[[nm]]$R$A, "A")$r),
  x_rmse = sc$summ(paste0("x_", nm), all_s) |> filter(bucket == "2-17") |> pull(rmse),
  p_rmse_w1 = sc$summ(paste0("p_", nm), all_s) |> filter(bucket == "1") |> pull(rmse),
  b_rmse = sc$summ(paste0("b_", nm), all_s) |> filter(bucket == "1-17") |> pull(rmse)))
pp <- function(pref, bk) map_dfr(vn, \(nm) sc$pair(paste0(pref, nm), paste0(pref, "base"), all_s) |> filter(bucket == bk) |>
  transmute(variant = nm, d = d_rmse, lo = rmse_lo, hi = rmse_hi))
SUM <- lev |> left_join(FULL |> transmute(variant, fullA_d = dA, fullA_lo = dA_lo, fullA_hi = dA_hi), by = "variant") |>
  left_join(pp("x_", "2-17") |> rename(x_d = d, x_lo = lo, x_hi = hi), by = "variant") |>
  left_join(pp("p_", "1") |> rename(p_d = d, p_lo = lo, p_hi = hi), by = "variant") |>
  left_join(pp("b_", "1-17") |> rename(b_d = d, b_lo = lo, b_hi = hi), by = "variant")
BK <- map_dfr(vn, \(nm) sc$pair(paste0("b_", nm), "b_base", all_s) |> transmute(variant = nm, bucket, d = d_rmse)) |>
  mutate(d = round(d, 3)) |> pivot_wider(names_from = bucket, values_from = d)

cli::cli_h1("xEPA drop-one (DEV; each variant minus adopted xEPA)")
cat("fullA: view A r (higher better; d < 0 = the piece helps). x / p / b: RMSE in points (lower better; d > 0 = the piece helps)\n")
cat("x = weekly xEPA alone weeks 2–17 (2003–15); p = preseason rating, week-1 games; b = blend weeks 1–17\n")
print(SUM |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 250)
cli::cli_h2("Blend RMSE difference by part of the season")
print(BK, n = Inf, width = 200)
cli::cli_h2("Weights per variant (median over folds) and λ")
print(weights_tab(RES), n = Inf, width = 250)
cli::cli_h2("Seasons where the piece helps (full season A; weekly blend)")
print(map_dfr(vn, \(nm) {
  a <- score(H, RES[[nm]]$R$A, "A")$r - score(H, RES$base$R$A, "A")$r
  per <- map_dbl(SEAS, \(s) sc$pair(paste0("b_", nm), "b_base", \(d) d$season == s) |> filter(bucket == "1-17") |> pull(d_rmse))
  tibble(variant = nm, fullA_helps = sum(a < 0), fullA_n = length(a), blend_helps = sum(per > 0), blend_n = length(per)) }))
write_parquet(SUM, file.path(PROJ_ROOT, "data", "processed", "xepa_drop_one_dev.parquet"))
cli::cli_alert_success("Wrote xepa_drop_one_dev.parquet")
