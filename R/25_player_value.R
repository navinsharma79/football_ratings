# =============================================================================
# 25_player_value.R
# Multi-season values for non-QB players and their per-game effect in the game
# predictor (DEV 2001-2015, game-level metric). Added on top of nfelo EPA + the
# per-game QB model (23_qb_game_model.R: k 400, history, opp-adjusted, league
# dropbacks/game, qbc).
#
# Player-game production (play-by-play, REG):
#   off  RB/WR/TE (non-QB): Σ(EPA − season mean) over rushes and catches.
#        Catches only, not targets: incomplete-pass receivers are missing in
#        nflverse for 2003-2008. Present = any rush or catch.
#   def  Σ share of −EPA on plays where credited with a sack (half sacks 0.5),
#        INT, pass defensed, forced fumble (credit split equally per play).
#        QB hits / TFL are not used (missing 2002-05 / 2002-08).
#        Present = any credit or tackle.
#   ol   No production data. Pregame depth-chart starters (LT LG C RG RT;
#        depth charts are a pregame view, stale for ~half of lineup changes).
#        missing: Σ train start share of regulars not starting (the count of
#        regular OL starters missing); exper: Σ log1p(career starter-weeks
#        before the season) × (starts − train share).
# Multi-season value (off, def): value/game in season s ~ decayed prior
#   value/game (reliability-weighted), age, age², log draft pick, rookie flag;
#   WLS by games, coefficients LOSO by season. In-season value =
#   (Σ train-game value + k·prior) / (train games + k).
# Game term per group, team side: Σ_p value_p × (present in this game −
#   share of the team's train games p was present in), over the team's train
#   players and anyone present in the game; entered home − away.
# Output: data/processed/player_value_dev.parquet, player_value_models_dev.rds
# =============================================================================

options(qb_game_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))
plx <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |>
  transmute(pid = gsis_id, pos = position, birth = as.Date(birth_date), draft_pick)

# --- player-game production --------------------------------------------------------------------
DEFC <- c("sack_player_id", "half_sack_1_player_id", "half_sack_2_player_id", "interception_player_id",
          "pass_defense_1_player_id", "pass_defense_2_player_id", "forced_fumble_player_1_player_id",
          "forced_fumble_player_2_player_id")
TACK <- c("solo_tackle_1_player_id", "solo_tackle_2_player_id", "assist_tackle_1_player_id", "assist_tackle_2_player_id",
          "assist_tackle_3_player_id", "assist_tackle_4_player_id", "tackle_with_assist_1_player_id", "tackle_with_assist_2_player_id")
raw <- map_dfr(DEV_SEASONS, \(y) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", y)),
      col_select = any_of(c("game_id", "play_id", "season", "season_type", "posteam", "defteam", "play_type", "epa",
                            "complete_pass", "receiver_player_id", "rusher_player_id", DEFC, TACK))) |>
  filter(season_type == "REG", play_type %in% c("pass", "run"), !is.na(epa), !is.na(posteam)))
qbs <- plx$pid[plx$pos %in% "QB"]
lgx <- raw |> group_by(season) |> summarise(lg_run = mean(epa[play_type == "run"]), lg_catch = mean(epa[complete_pass %in% 1]))
off_pg <- bind_rows(
    raw |> filter(play_type == "run", !is.na(rusher_player_id), !rusher_player_id %in% qbs) |> transmute(season, game_id, team = posteam, pid = rusher_player_id, epa, kind = "run"),
    raw |> filter(complete_pass %in% 1, !is.na(receiver_player_id)) |> transmute(season, game_id, team = posteam, pid = receiver_player_id, epa, kind = "catch")) |>
  left_join(lgx, by = "season") |>
  mutate(v = epa - ifelse(kind == "run", lg_run, lg_catch)) |>
  group_by(season, game_id, team, pid) |> summarise(v = sum(v), .groups = "drop")
dcr <- raw |> select(season, game_id, play_id, team = defteam, epa, all_of(DEFC)) |>
  pivot_longer(all_of(DEFC), names_to = "col", values_to = "pid") |> filter(!is.na(pid)) |>
  distinct(season, game_id, play_id, team, epa, pid) |>
  group_by(play_id, game_id) |> mutate(share = 1 / n()) |> ungroup()
def_pres <- raw |> select(season, game_id, team = defteam, all_of(c(DEFC, TACK))) |>
  pivot_longer(-c(season, game_id, team), values_to = "pid") |> filter(!is.na(pid)) |> distinct(season, game_id, team, pid)
def_pg <- def_pres |> left_join(dcr |> group_by(season, game_id, team, pid) |> summarise(v = sum(-epa * share), .groups = "drop"),
                                by = c("season", "game_id", "team", "pid")) |> mutate(v = coalesce(v, 0))
rm(raw, dcr, def_pres); invisible(gc())
PG <- list(off = off_pg, def = def_pg)

# --- multi-season model per group ---------------------------------------------------------------
KREL_G <- 8
season_tab <- function(pg) {
  pg |> group_by(pid, season) |> summarise(g = n(), s = sum(v), .groups = "drop") |>
    left_join(plx, by = "pid") |>
    mutate(age_c = coalesce(as.numeric(as.Date(sprintf("%d-12-01", season)) - birth) / 365.25, 26) - 27,
           lpick = log(coalesce(as.numeric(draft_pick), 260)))
}
model_group <- function(pg) {
  st <- season_tab(pg)
  pf <- st |> select(pid, cur = season) |> inner_join(st |> select(pid, season, g, s), by = "pid", relationship = "many-to-many") |>
    filter(season < cur) |> mutate(w = DECAY^(cur - season - 1)) |>
    group_by(pid, season = cur) |> summarise(pg = sum(w * g), pv = sum(w * s) / sum(w * g), .groups = "drop")
  m <- st |> left_join(pf, by = c("pid", "season")) |>
    mutate(rel = coalesce(pg, 0) / (coalesce(pg, 0) + KREL_G), x_pv = rel * coalesce(pv, 0), x_rel = rel,
           x_age = age_c, x_age2 = age_c^2, x_lpick = lpick, x_rookie = as.numeric(is.na(pg)), y = s / g)
  X <- c("x_pv", "x_rel", "x_age", "x_age2", "x_lpick", "x_rookie")
  fr <- m |> filter(season >= 2002, g >= 4)
  fit <- \(d) lm(reformulate(X, "y"), data = d, weights = g)
  pri <- map_dfr(H_SEASONS, \(s) m |> filter(season == s) |> transmute(pid, season, prior = predict(fit(fr |> filter(season != s)), pick(everything()))))
  full <- fit(fr); yo <- fr |> mutate(p = predict(full, fr))
  list(priors = pri, coef = coef(full),
       r_model = cov.wt(cbind(yo$p, yo$y), wt = yo$g, cor = TRUE)$cor[1, 2],
       r_prior = with(yo |> filter(!is.na(pv)), cov.wt(cbind(pv, y), wt = g, cor = TRUE)$cor[1, 2]),
       age = tibble(age = 22:36, eff = coef(full)["x_age"] * (age - 27) + coef(full)["x_age2"] * (age - 27)^2))
}
MOD <- map(PG, model_group)
cli::cli_h2("Year-over-year value/game models")
iwalk(MOD, \(m, g) cat(sprintf("%s: r(model) %.3f vs r(prior value only) %.3f | aging vs 27: %s\n", g, m$r_model, m$r_prior,
  paste(m$age$age[c(1, 4, 7, 9, 11, 13, 15)], round(m$age$eff[c(1, 4, 7, 9, 11, 13, 15)], 3), sep = ":", collapse = " "))))
iwalk(MOD, \(m, g) cat(g, "coef:", paste(names(m$coef), round(m$coef, 3), sep = "=", collapse = " "), "\n"))

# --- per-game group terms --------------------------------------------------------------------------
tgt_games <- function(v) VIEW[[v]]$tgt                                  # season, team, game_id
group_term <- function(v, grp, k) {
  pg <- PG[[grp]]; tg <- train_games(v)
  ntr <- TG |> filter(game_id %in% tg) |> count(season, team, name = "n_tr")
  cur <- pg |> filter(game_id %in% tg) |> group_by(season, pid) |> summarise(cs = sum(v), cg = n(), .groups = "drop")
  val <- function(d) d |> left_join(cur, by = c("season", "pid")) |> left_join(MOD[[grp]]$priors, by = c("pid", "season")) |>
    mutate(across(c(cs, cg), \(x) coalesce(x, 0)), prior = coalesce(prior, 0), value = (cs + k * prior) / (cg + k))
  rate <- pg |> filter(game_id %in% tg) |> count(season, team, pid, name = "n_p") |> left_join(ntr, by = c("season", "team")) |>
    mutate(rate = n_p / n_tr) |> select(season, team, pid, rate)
  tt <- tgt_games(v)
  pres <- pg |> semi_join(tt, by = c("season", "game_id", "team")) |> distinct(season, game_id, team, pid) |> mutate(pres = 1)
  tt |> left_join(rate, by = c("season", "team"), relationship = "many-to-many") |>
    full_join(pres, by = c("season", "game_id", "team", "pid")) |> filter(!is.na(pid)) |>
    mutate(rate = coalesce(rate, 0), pres = coalesce(pres, 0)) |> val() |>
    group_by(season, game_id, team) |> summarise(x = sum(value * (pres - rate)), .groups = "drop")
}

# offensive line from depth charts
OLPOS <- c(LT = "T", RT = "T", T = "T", LOT = "T", ROT = "T", LG = "G", RG = "G", G = "G", C = "C", OC = "C")
dc <- map_dfr(DEV_SEASONS, \(y) read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "depth_charts", sprintf("depth_charts_%d.parquet", y))) |>
                mutate(across(everything(), as.character))) |>
  mutate(season = as.integer(season), week = as.integer(week), dp = gsub("\\s", "", depth_position),
         team = recode(club_code, OAK = "LV", SD = "LAC", STL = "LA")) |>
  filter(game_type == "REG", depth_team == "1", formation == "Offense", dp %in% names(OLPOS), !is.na(gsis_id)) |>
  distinct(season, week, team, pid = gsis_id)
car <- dc |> distinct(pid, season, week) |> count(pid, season, name = "wk") |> arrange(pid, season) |>
  group_by(pid) |> mutate(career_before = cumsum(wk) - wk) |> ungroup()
olw <- dc |> left_join(TG |> distinct(season, week, team, game_id), by = c("season", "week", "team")) |> filter(!is.na(game_id)) |>
  group_by(season, game_id, team) |> filter(n() >= 5) |> ungroup()          # weeks with a full OL listed
ol_term <- function(v, score) {
  tg <- train_games(v)
  tr <- olw |> filter(game_id %in% tg)
  ntr <- tr |> distinct(season, team, game_id) |> count(season, team, name = "n_tr")
  rate <- tr |> count(season, team, pid, name = "n_p") |> left_join(ntr, by = c("season", "team")) |> mutate(rate = n_p / n_tr) |> select(-n_p, -n_tr)
  tt <- tgt_games(v) |> semi_join(olw, by = c("season", "game_id", "team"))   # target week has a full OL listed
  tt |> left_join(rate, by = c("season", "team"), relationship = "many-to-many") |>
    full_join(olw |> semi_join(tt, by = c("season", "game_id", "team")) |> mutate(pres = 1), by = c("season", "game_id", "team", "pid")) |>
    filter(!is.na(pid)) |> mutate(rate = coalesce(rate, 0), pres = coalesce(pres, 0)) |>
    left_join(car |> select(pid, season, career_before), by = c("pid", "season")) |>
    mutate(sc = log1p(coalesce(career_before, 0))) |>
    group_by(season, game_id, team) |>
    summarise(x = if (score == "missing") sum(rate * (1 - pres)) else sum(sc * (pres - rate)), .groups = "drop")
}
cli::cli_alert_info("OL: {n_distinct(olw$game_id)} games with a full listed OL for at least one team; target team-games covered (A): {round(nrow(semi_join(tgt_games('A'), olw, by = c('season', 'game_id', 'team'))) / nrow(tgt_games('A')), 3)}")

# --- assemble features per view ---------------------------------------------------------------------
KG <- c(2, 4, 8, 16)
feat_view <- function(v) {
  base <- qb_game_feats2(v, 400, TRUE, TRUE, TRUE) |> select(season, game_id, team, qbv, qbc)
  terms <- c(
    map(KG, \(k) group_term(v, "off", k) |> rename(!!paste0("off_k", k) := x)),
    map(KG, \(k) group_term(v, "def", k) |> rename(!!paste0("def_k", k) := x)),
    list(ol_term(v, "missing") |> rename(ol_missing = x), ol_term(v, "exper") |> rename(ol_exper = x)))
  reduce(terms, \(a, b) left_join(a, b, by = c("season", "game_id", "team")), .init = base) |>
    mutate(across(-c(season, game_id, team), \(x) coalesce(x, 0)))
}
FV <- map(c(A = "A", B = "B"), feat_view)
cli::cli_alert_info("Feature spread (A, team-game sd): {paste(names(FV$A)[-(1:3)], round(map_dbl(FV$A[-(1:3)], sd), 2), sep = '=', collapse = ' ')}")

# --- stage 1: does each term move the unit it belongs to in that game? ------------------------------
# target team-game offensive EPA/play (and EPA/play allowed) minus the team's train average;
# OLS on the group term with the QB terms as controls; t-stat clustered by nothing (indicative).
unit <- H$P |> group_by(season, game_id, team = posteam) |> summarise(o = mean(epa), .groups = "drop") |>
  inner_join(H$P |> group_by(season, game_id, team = defteam) |> summarise(d = mean(epa), .groups = "drop"), by = c("season", "game_id", "team"))
tr_u <- unit |> filter(game_id %in% train_games("A")) |> group_by(season, team) |> summarise(o_tr = mean(o), d_tr = mean(d), .groups = "drop")
s1d <- FV$A |> inner_join(unit, by = c("season", "game_id", "team")) |> inner_join(tr_u, by = c("season", "team")) |>
  mutate(do = o - o_tr, dd = d - d_tr)
s1 <- map_dfr(c(paste0("off_k", KG), paste0("def_k", KG), "ol_missing", "ol_exper"), function(f) {
  map_dfr(c(offense = "do", defense_allowed = "dd"), function(y) {
    m <- summary(lm(reformulate(c(f, "qbv", "qbc"), y), data = s1d))$coefficients
    tibble(term = f, outcome = y, coef = m[f, 1], t = m[f, 3])
  })
})
cli::cli_h2("Stage 1 (view A): term → change in the team's EPA/play in that game vs train")
print(s1 |> mutate(outcome = recode(outcome, do = "off EPA/play", dd = "def EPA/play allowed")) |>
        mutate(across(where(is.double), \(x) round(x, 4))), n = Inf)

# --- stage 2 ---------------------------------------------------------------------------------------
QB <- c("qbv", "qbc")
SPECS <- list(
  off = map(KG, \(k) paste0("off_k", k)),
  def = map(KG, \(k) paste0("def_k", k)),
  ol  = list("ol_missing", "ol_exper"),
  all = cross3(KG, KG, c("ol_missing", "ol_exper")) |> map(\(x) c(paste0("off_k", x[[1]]), paste0("def_k", x[[2]]), x[[3]])))
res <- list(); coefs <- list()
for (bn in names(BASES)) {
  rb <- map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, BASES[[bn]], v)))
  ref <- map(c(A = "A", B = "B"), \(v) loso_games(game_rows(rb[[v]], v, gfeat = FV[[v]], gcols = QB), QB))
  for (sn in names(SPECS)) {
    vars <- SPECS[[sn]]
    preds <- map(c(A = "A", B = "B"), \(v) map(vars, \(cols) loso_games(game_rows(rb[[v]], v, gfeat = FV[[v]], gcols = c(QB, cols)), c(QB, cols))))
    rmat <- map(preds$A, \(p) score(H, p, "A")$r) |> do.call(what = rbind)
    ss <- names(rb$A)
    pick <- map_int(ss, \(s) which.max(rowMeans(rmat[, setdiff(ss, s), drop = FALSE]))) |> set_names(ss)
    nest <- map(c(A = "A", B = "B"), \(v) map(ss, \(s) game_pred(preds[[v]][[pick[[s]]]][[s]])) |> set_names(ss))
    modal <- as.integer(names(which.max(table(pick))))
    res[[paste(bn, sn)]] <- compare(H, nest$A, nest$B, ref$A, ref$B) |>
      mutate(base = bn, spec = sn, modal = paste(vars[[modal]], collapse = "+"), pick_share = max(table(pick)) / length(pick), .before = 1)
    coefs[[paste(bn, sn)]] <- paste(names(attr(preds$A[[modal]], "coef")), attr(preds$A[[modal]], "coef"), sep = "=", collapse = " ")
  }
}
res <- bind_rows(res) |> mutate(coefs = unlist(coefs))
cli::cli_h1("Non-QB player terms on top of base + per-game QB model (DEV, game-level; Δ vs base + QB)")
print(res |> select(base, spec, modal, pick_share, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |>
        mutate(across(where(is.double), \(x) round(x, 3))), width = 220)
cat("\nFull-DEV coefficients (modal variant, points per unit):\n"); walk2(paste(res$base, res$spec), res$coefs, \(i, c) cat(" ", i, ":", c, "\n"))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "player_value_dev.parquet"))
saveRDS(map(MOD, \(m) m[c("coef", "r_model", "r_prior", "age")]), file.path(PROJ_ROOT, "data", "processed", "player_value_models_dev.rds"))
cli::cli_alert_success("Wrote player_value_dev.parquet, player_value_models_dev.rds")
