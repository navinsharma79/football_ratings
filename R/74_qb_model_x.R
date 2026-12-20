# =============================================================================
# 74_qb_model_x.R
# QB model on QB xEPA per dropback (user, 2026-12-11; target agreed after
# R/72–73). Ties the earlier QB terms on game margin; adopted by the user
# 2026-12-11 (R/46 reads qb_model_x_games_dev.parquet for qbv and qbp).
#
# Play value of a QB dropback (R/73: the pieces that are about the QB):
#   v = EPA with expected INTs (INT model on defense, QB × defense rates)
#       + fumble-recovery luck removed + game script added back
#       − the opponent's plain defensive coefficient (two-way FE, ridge 60)
#   No team third-down piece (carries team context, R/73), no inside-10
#   scale (neutral), plain FE (the xEPA FE was slightly worse).
# Every value used for a game in week w of season s is built on that
# season's weeks < w only (INT tendencies and the FE on those plays); the
# outcomes (prior target, rest-of-season target) use full seasons.
# Values are kept relative to the league mean of the plays they come from.
#
# 1. Prior (preseason value of QB q in season s), learned:
#    y = q's season v/db − league; WLS by dropbacks, QB-seasons n ≥ 50.
#    Inputs as R/18 but on v and each past season against its own league
#    (R/18 subtracts season s's league mean: a look-ahead): decayed history
#    × rel = pn/(pn + KREL), rel, prior CPOE, age, age², log pick, no-history
#    flag. DECAY and KREL chosen by inner LOSO; coefficients LOSO.
#    Fold s (all of a game-season's QB inputs) never sees season s.
# 2. In-season value: (Σ(v − league) + K·prior)/(n + K) over weeks < w; K
#    chosen LOSO on rest-of-season v/db (weeks ≥ w), weighted MSE.
# 3. Game terms, built as in R/36/R/37 with these values:
#    qbv = (value(starter) − team's dropback-weighted value) × league db/game
#    qbp = (prior(starter, s) − team's s−1 QB baseline) × league db/game (s−1)
#    qbc unchanged (starter ≠ most-used QB). Then the adopted blend (R/46:
#    stage A p_xepa + p2_tot + qbp, smooth fade, rest filter) is refit LOSO
#    with the new qbv/qbp and compared with the adopted QB terms.
# DEV 2001–2015 only.
# Run:  Rscript R/74_qb_model_x.R build   (QB values, prior, K, game terms)
#       Rscript R/74_qb_model_x.R game    (blend refit and comparison)
#       Rscript R/74_qb_model_x.R         (both, each in its own process)
# Outputs: data/processed/qb_model_x_{prior,inseason,games,blend}_dev.parquet
# (options(qb_model_x_tag = "_x") suffixes the build outputs; R/46 reads the same tag)
# =============================================================================

ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
args <- commandArgs(trailingOnly = TRUE); MODE <- if (length(args)) args[1] else "both"
PROC <- file.path(ROOT, "data", "processed")
if (MODE == "both") {
  for (m in c("build", "game")) { st <- system2("Rscript", c(file.path(ROOT, "R", "74_qb_model_x.R"), m)); if (st != 0) stop(m, " failed") }
  quit(save = "no")
}

options(weekly_lib = TRUE)
if (MODE == "game") options(preseason_lib = TRUE, preseason_qb_model = "old")   # G starts with the earlier terms
source(file.path(ROOT, "R", if (MODE == "game") "46_preseason_last.R" else "35_weekly_harness.R"))

if (MODE == "build") {
qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)
dbm <- !is.na(qbid) & !is.na(P$epa) & !is.na(P$posteam)
qb_vals <- function(S, s) {                         # QB play values on subset S of season s
  sc <- as.character(s); r <- S$rows
  vdm <- int_model_vd(bv$vd, bv$vo, r, sc, idelta, history = getOption("qb_int_history", TRUE))
  defp <- setNames(fe(S, P$epa)$def, S$teams)
  i <- r[dbm[r]]
  v <- ifelse(f_int[i], vdm[i], bv$vo[i] + vdm[i] - bv$vd[i]) + GS_SHIFT[[sc]]$vo[i] - defp[P$defteam[i]]
  tibble(i = i, qb = qbid[i], team = P$posteam[i], game_id = P$game_id[i], week = P$week[i], v = unname(v))
}

# --- full seasons: history and outcomes -------------------------------------------------------------------
VF <- map_dfr(SS, \(sc) qb_vals(week_S(as.integer(sc), 99), sc) |> mutate(season = as.integer(sc)))
stopifnot(max(VF$season) <= 2015)
VF <- VF |> group_by(season) |> mutate(e = v - mean(v)) |> ungroup()
QS <- VF |> group_by(qb, season) |> summarise(n = n(), sv = sum(e), raw = mean(v), .groups = "drop")
chk <- read_parquet(file.path(PROC, "qb_xepa_pieces_dev.parquet")) |> filter(part == "full") |>
  transmute(qb, season, ref = `+fum` + `+gs` - ri) |> inner_join(QS, by = c("qb", "season"))
cat(sprintf("Check vs R/73 (ri + fum + gs), QB-season means: max |diff| %.2e over %d\n", max(abs(chk$ref - chk$raw)), nrow(chk)))

# --- 1. prior ---------------------------------------------------------------------------------------------------
SP <- 2002:2015
keys <- bind_rows(QS |> select(qb, season), starters |> select(qb, season)) |> filter(season %in% c(2001, SP)) |> distinct()
cp <- qm |> select(qb, season, cpoe, n_cp)
plx <- pl |> select(qb, birth, draft_pick)
feats <- function(decay, krel) {
  h <- keys |> inner_join(QS |> select(qb, hs = season, n, sv), by = "qb", relationship = "many-to-many") |> filter(hs < season) |>
    left_join(cp, by = c("qb", "hs" = "season")) |> mutate(w = decay^(season - hs - 1)) |>
    group_by(qb, season) |> summarise(pn = sum(w * n), pe = sum(w * sv) / sum(w * n),
      pcp = ifelse(sum(w * coalesce(n_cp, 0)) > 0, sum(w * coalesce(cpoe, 0) * coalesce(n_cp, 0)) / sum(w * coalesce(n_cp, 0)), NA), .groups = "drop")
  keys |> left_join(h, by = c("qb", "season")) |> left_join(plx, by = "qb") |>
    left_join(QS |> select(qb, season, n_y = n, sv_y = sv), by = c("qb", "season")) |>
    mutate(rel = coalesce(pn, 0) / (coalesce(pn, 0) + krel), x_pe = rel * coalesce(pe, 0), x_rel = rel, x_cp = coalesce(pcp, 0) / 100 * rel,
           age_c = coalesce(as.numeric(as.Date(sprintf("%d-12-01", season)) - birth) / 365.25, 26) - 28, x_age = age_c, x_age2 = age_c^2,
           x_lpick = log(coalesce(as.numeric(draft_pick), 260)), x_rookie = as.numeric(is.na(pn)), y = sv_y / n_y)
}
XC <- c("x_pe", "x_rel", "x_cp", "x_age", "x_age2", "x_lpick", "x_rookie")
GRID <- expand_grid(decay = c(0.5, 0.65, 0.75, 0.85, 1), krel = c(100, 200, 300, 500, 800))
FT <- map(seq_len(nrow(GRID)), \(g) feats(GRID$decay[g], GRID$krel[g]))
fitrows <- function(d, seas) d |> filter(season %in% seas, coalesce(n_y, 0) >= 50)
fitw <- function(d) lm(reformulate(XC, "y"), data = d, weights = n_y)
wmse <- function(p, d) sum(d$n_y * (d$y - p)^2) / sum(d$n_y)
inner_score <- function(g, out) { d <- FT[[g]]; ins <- setdiff(SP, out)
  e <- map_dbl(ins, \(i) { te <- fitrows(d, i); sum(te$n_y * (te$y - predict(fitw(fitrows(d, setdiff(ins, i))), te))^2) })
  sum(e) / sum(fitrows(d, ins)$n_y) }
PR <- list(); pick <- integer(0)
for (f in SP) {
  g <- which.min(map_dbl(seq_len(nrow(GRID)), \(g) inner_score(g, f))); pick <- c(pick, g)
  d <- FT[[g]]; PR[[as.character(f)]] <- d |> transmute(fold = f, qb, season, prior = predict(fitw(fitrows(d, setdiff(SP, f))), d))
}
PR <- bind_rows(PR)
cat("Prior DECAY/KREL picks:", paste(names(table(paste(GRID$decay[pick], GRID$krel[pick], sep = "/"))), table(paste(GRID$decay[pick], GRID$krel[pick], sep = "/")), sep = "×", collapse = " "), "\n")
gm <- as.integer(names(which.max(table(pick))))
cli::cli_h2("Prior coefficients (all DEV, modal DECAY {GRID$decay[gm]} / KREL {GRID$krel[gm]})")
print(round(coef(fitw(fitrows(FT[[gm]], SP))), 4))
# held-out check: each season's prior from its own fold
own <- PR |> filter(fold == season) |> inner_join(FT[[1]] |> select(qb, season, n_y, y), by = c("qb", "season")) |> filter(coalesce(n_y, 0) >= 50)
old <- priors |> left_join(lg, by = "season") |> transmute(qb, season, old = prior - lg)
own <- own |> left_join(old, by = c("qb", "season")) |> left_join(QS |> select(qb, season), by = c("qb", "season"))
wcor <- function(a, b, w) { k <- !is.na(a) & !is.na(b); cov.wt(cbind(a[k], b[k]), wt = w[k], cor = TRUE)$cor[1, 2] }
cli::cli_h2("Prior vs season QB xEPA/db (held-out folds, QB-seasons n ≥ 50, 2002–15)")
cat(sprintf("  new prior   r %.3f   wMSE×1000 %.3f\n  R/18 prior  r %.3f   (raw-EPA prior, for reference)\n  n %d QB-seasons\n",
  wcor(own$prior, own$y, own$n_y), wmse(own$prior, own) * 1000, wcor(own$old, own$y, own$n_y), nrow(own)))
prior_of <- function(f, q, s) { k <- PR[PR$fold == f, ]; k$prior[match(paste(q, s), paste(k$qb, k$season))] }

# --- 2. in-season: weekly values (weeks < w) and rest-of-season targets ---------------------------------------------
WK <- list(); TQ <- list(); LGD <- list(); TGT <- list()
for (s in SP) {
  wks <- sort(unique(gsched$week[gsched$season == s])); wks <- wks[wks >= 2]
  vf <- VF |> filter(season == s)
  for (w in wks) {
    x <- qb_vals(week_S(s, w), s) |> mutate(e = v - mean(v))
    WK[[paste(s, w)]] <- x |> group_by(qb) |> summarise(se = sum(e), n = n(), .groups = "drop") |> mutate(season = s, week = w)
    TQ[[paste(s, w)]] <- x |> count(team, qb, name = "nd") |> mutate(season = s, week = w)
    LGD[[paste(s, w)]] <- tibble(season = s, week = w, lg_dbpg = nrow(x) / n_distinct(paste(x$game_id, x$team)))
    a <- vf |> filter(week >= w)
    TGT[[paste(s, w)]] <- a |> mutate(e = v - mean(v)) |> group_by(qb) |> summarise(y = mean(e), nr = n(), .groups = "drop") |>
      filter(nr >= 20) |> mutate(season = s, week = w)
  }
  cli::cli_alert_info("{s} weekly values done")
}
WK <- bind_rows(WK); TQ <- bind_rows(TQ); LGD <- bind_rows(LGD); TGT <- bind_rows(TGT)
KG <- c(50, 100, 150, 200, 300, 400, 600, 800, 1200, 2000)
IR <- TGT |> left_join(WK, by = c("qb", "season", "week")) |> mutate(se = coalesce(se, 0), n = coalesce(n, 0L))
IR$prior <- PR$prior[match(paste(IR$season, IR$qb, IR$season), paste(PR$fold, PR$qb, PR$season))]
IR <- IR |> filter(!is.na(prior)) |> mutate(bucket = cut(week, c(1, 4, 8, 12, 17), labels = c("2-4", "5-8", "9-12", "13-17")))
val <- function(d, K) (d$se + K * d$prior) / (d$n + K)
mse_k <- function(d, K) sum(d$nr * (d$y - val(d, K))^2) / sum(d$nr)
KS <- setNames(map_dbl(SP, \(s) KG[which.min(map_dbl(KG, \(K) mse_k(IR[IR$season != s, ], K)))]), SP)
IR$K <- KS[as.character(IR$season)]
cat("In-season K picks (LOSO):", paste(names(table(KS)), table(KS), sep = "×", collapse = " "), "; all seasons:", KG[which.min(map_dbl(KG, \(K) mse_k(IR, K)))], "\n")
wm <- \(d, p) sum(d$nr * (d$y - p)^2) / sum(d$nr) * 1000
cli::cli_h2("Rest-of-season QB xEPA/db: weighted MSE ×1000 (QB-weeks {nrow(IR)})")
print(bind_rows(IR |> group_by(bucket) |> summarise(prior_only = wm(pick(everything()), prior), k400 = wm(pick(everything()), val(pick(everything()), 400)),
                                                    k_loso = wm(pick(everything()), (se + K * prior) / (n + K)), ytd_only = wm(pick(everything()), ifelse(n > 0, se / pmax(n, 1), 0))) |>
                  mutate(bucket = as.character(bucket)),
                IR |> summarise(prior_only = wm(IR, prior), k400 = wm(IR, val(IR, 400)), k_loso = wm(IR, (se + K * prior) / (n + K)),
                                ytd_only = wm(IR, ifelse(n > 0, se / pmax(n, 1), 0))) |> mutate(bucket = "all")) |>
        mutate(across(where(is.double), \(x) round(x, 3))))

# --- 3. game terms ------------------------------------------------------------------------------------------------------
GS <- gsched |> filter(season %in% 2003:2015)
st_of <- function(gid, team) starters$qb[match(paste(gid, team), paste(starters$game_id, starters$team))]
# s−1 baselines per fold s (team's dropback-weighted value in s−1)
BASE <- map_dfr(2003:2015, function(s) { K <- KS[[as.character(s)]]; t <- s - 1
  q <- QS |> filter(season == t) |> mutate(value = (sv + K * prior_of(s, qb, t)) / (n + K))
  tq <- VF |> filter(season == t) |> count(team, qb, name = "nd") |> left_join(q |> select(qb, value), by = "qb")
  tq |> group_by(team) |> summarise(qb_base = sum(nd * value) / sum(nd), .groups = "drop") |>
    mutate(season = s, lg_dbpg = nrow(VF[VF$season == t, ]) / n_distinct(paste(VF$game_id[VF$season == t], VF$team[VF$season == t]))) })
side <- function(g, team) {
  s <- g$season; w <- g$week; st <- st_of(g$game_id, team)
  pr_st <- map2_dbl(st, s, \(q, s) prior_of(s, q, s))
  b <- BASE[match(paste(s, team), paste(BASE$season, BASE$team)), ]
  qbp <- coalesce((pr_st - b$qb_base) * b$lg_dbpg, 0)
  qbv <- map_dbl(seq_len(nrow(g)), function(j) {
    if (w[j] < 2) return(0)
    K <- KS[[as.character(s[j])]]; wk <- WK[WK$season == s[j] & WK$week == w[j], ]
    tq <- TQ[TQ$season == s[j] & TQ$week == w[j] & TQ$team == team[j], ]
    vq <- function(q) { k <- match(q, wk$qb); p <- prior_of(s[j], q, s[j]); ifelse(is.na(k), p, (wk$se[k] + K * p) / (wk$n[k] + K)) }
    if (!nrow(tq) || is.na(st[j])) return(0)
    (vq(st[j]) - sum(tq$nd * vq(tq$qb)) / sum(tq$nd)) * LGD$lg_dbpg[LGD$season == s[j] & LGD$week == w[j]]
  })
  tibble(qbv = qbv, qbp = qbp, miss_prior = is.na(pr_st))
}
h <- side(GS, GS$home_team); a <- side(GS, GS$away_team)
GX <- GS |> select(game_id, season, week) |> mutate(qbv_x = h$qbv - a$qbv, qbp_x = h$qbp - a$qbp)
cat(sprintf("Game terms: %d games; starters without a prior %d; sd qbv_x %.2f, sd qbp_x %.2f\n",
  nrow(GX), sum(h$miss_prior | a$miss_prior), sd(GX$qbv_x[GX$week >= 2]), sd(GX$qbp_x)))
write_parquet(PR, file.path(PROC, paste0("qb_model_x_prior_dev", getOption("qb_model_x_tag", ""), ".parquet")))
write_parquet(IR, file.path(PROC, paste0("qb_model_x_inseason_dev", getOption("qb_model_x_tag", ""), ".parquet")))
write_parquet(GX, file.path(PROC, paste0("qb_model_x_games_dev", getOption("qb_model_x_tag", ""), ".parquet")))
# team-side values per game (added 2026-12-20 for R/100: each team's QB term frozen at its week-1 starter)
write_parquet(bind_rows(GS |> transmute(game_id, season, week, team = home_team, qb = st_of(game_id, home_team), qbp = h$qbp),
                        GS |> transmute(game_id, season, week, team = away_team, qb = st_of(game_id, away_team), qbp = a$qbp)),
              file.path(PROC, paste0("qb_model_x_teamgames_dev", getOption("qb_model_x_tag", ""), ".parquet")))
cli::cli_alert_success("Wrote qb_model_x prior / inseason / games")
}

if (MODE == "game") {
GX <- read_parquet(file.path(PROC, "qb_model_x_games_dev.parquet"))
m <- match(G$game_id, GX$game_id); stopifnot(!anyNA(m))
G$qbv_old <- G$qbv; G$qbp_old <- G$qbp; G$qbv_x <- GX$qbv_x[m]; G$qbp_x <- GX$qbp_x[m]
cat(sprintf("r(old, new): qbv %.3f (weeks 2+), qbp %.3f; sd old/new qbv %.2f/%.2f, qbp %.2f/%.2f\n",
  cor(G$qbv_old[G$week >= 2], G$qbv_x[G$week >= 2]), cor(G$qbp_old, G$qbp_x), sd(G$qbv_old[G$week >= 2]), sd(G$qbv_x[G$week >= 2]), sd(G$qbp_old), sd(G$qbp_x)))
VAR <- list(old = c("old", "old"), new = c("x", "x"), new_qbv = c("x", "old"), new_qbp = c("old", "x"))
for (nm in names(VAR)) {
  G$qbv <- G[[paste0("qbv_", VAR[[nm]][1])]]; G$qbp <- G[[paste0("qbp_", VAR[[nm]][2])]]
  A <- stageA(c("p_xepa", "p2_tot", "qbp")); G[[paste0("pre_", nm)]] <- A$pred; G[[paste0("blend_", nm)]] <- stageB_smooth(A$pred)
  X <- { h <- 16 / (16 + G$n); cbind(pre = A$pred, pre_h = A$pred * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
  cat(sprintf("%-8s stage A: %s | fade at K 16: %s\n", nm, paste(names(A$coef), A$coef, collapse = " "),
              paste(colnames(X), round(lm.fit(X, G$margin)$coefficients, 3), collapse = " ")))
}
sc <- make_scorer(G, all_label = "1-17")
tab <- bind_rows(map_dfr(names(VAR), \(nm) sc$summ(paste0("blend_", nm))), map_dfr(c("old", "new"), \(nm) sc$summ(paste0("pre_", nm))),
                 sc$summ("spread_line"), sc$summ("nfelo_live", nf_seasons, "nfelo (2009-15)"))
cli::cli_h2("DEV 2003–15, rest games out: r by week bucket")
print(sc$wide(tab), width = 200)
cli::cli_h2("Paired differences vs the adopted QB terms")
print(bind_rows(map(setdiff(names(VAR), "old"), \(nm) sc$pair(paste0("blend_", nm), "blend_old")), sc$pair("pre_new", "pre_old")) |>
        mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("Blend Δr (new − old) by starter change, season-mean r")
print(G |> mutate(chg = if_else(qbc != 0, "change", "same")) |> group_by(bucket, chg, season) |>
        summarise(d = cor(blend_new, margin) - cor(blend_old, margin), n = n(), .groups = "drop") |>
        group_by(bucket, chg) |> summarise(games = sum(n), d = round(mean(d), 4), .groups = "drop") |> pivot_wider(names_from = chg, values_from = c(games, d)))
write_parquet(G |> select(game_id, season, week, margin, n, starts_with("blend_"), starts_with("pre_"), qbv_old, qbv_x, qbp_old, qbp_x, qbc, spread_line, nfelo_live),
              file.path(PROC, "qb_model_x_blend_dev.parquet"))
}
