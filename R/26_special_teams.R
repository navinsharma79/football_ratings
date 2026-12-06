# =============================================================================
# 26_special_teams.R
# Special teams in the game predictor (DEV 2001-2015, game-level metric).
# All specs include the per-game QB model (23_qb_game_model.R).
#
# The harness ratings pool ST plays (kickoff, punt, FG, XP) with scrimmage plays
# in one opponent adjustment. Specs:
#   pooled       base rating on all plays (current predictor)
#   scrim        base rating on scrimmage plays only (ST weight 0)
#   scrim+st     scrim + one ST net term
#   scrim+comp   scrim + five ST components
#   …+kicker     with the kicking component replaced by a multi-season kicker value
#   pooled+st    pooled + extra ST net term
# ST components (train games, raw EPA, team rates shrunk to 0 with k plays,
# × league plays per game, so in points per game):
#   fg_k     own FG + XP attempts (posteam = kicking team)
#   punt_k   own punts (punter + coverage; posteam = punting team)
#   punt_r   −EPA of opponents' punts (return unit)
#   ko_r     own kickoff returns (posteam = receiving team)
#   ko_k     −EPA of opponents' kickoff returns (kicker + coverage)
#   st_net   sum of the five
# Kicker value: kicker = the team's most recent FG/XP kicker before the game
# (who kicked in the game itself would reveal scoring). Value per attempt =
# points above expected (FG: 3·(made − p(distance, dome, era)); XP: 1·(made −
# p(era))): decayed (0.75/yr) career before this season plus this season's
# train attempts, shrunk to 0 with k_kick attempts; × league attempts/game.
# (Raw FG/XP EPA per attempt was tried first: wrong-signed, −1 to −2 points,
# because it mixes in offense quality: good offenses kick many XPs, bad ones
# long FGs.)
# Output: data/processed/special_teams_dev.parquet
# =============================================================================

options(qb_game_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))

STT <- c("kickoff", "punt", "field_goal", "extra_point")
is_st <- H$P$phase == "special_teams" & H$P$play_type %in% STT
cli::cli_alert_info("ST plays in the harness: {sum(is_st)} of {nrow(H$P)}")
st <- H$P[is_st, ] |> select(season, game_id, play_id, posteam, defteam, play_type, epa) |>
  mutate(comp = recode(play_type, field_goal = "fg", extra_point = "fg", punt = "punt", kickoff = "ko"))

# --- team ST components from train games -------------------------------------------------------
st_feats <- function(v, k) {
  tr <- st |> filter(game_id %in% train_games(v))
  ng <- TG |> filter(game_id %in% train_games(v)) |> count(season, team, name = "g")
  lgpp <- tr |> group_by(season, comp) |> summarise(ppg = n() / n_distinct(paste(game_id, posteam)) , .groups = "drop")  # per team-game as posteam
  side <- function(d, who, sign, name) d |> group_by(season, team = .data[[who]], comp) |>
    summarise(s = sum(epa), n = n(), .groups = "drop") |>
    left_join(lgpp, by = c("season", "comp")) |>
    transmute(season, team, comp = paste0(comp, name), x = sign * s / (n + k) * ppg)
  bind_rows(side(tr |> filter(comp == "fg"), "posteam", 1, "_k"),
            side(tr |> filter(comp == "punt"), "posteam", 1, "_k"),
            side(tr |> filter(comp == "punt"), "defteam", -1, "_r"),
            side(tr |> filter(comp == "ko"), "posteam", 1, "_r"),
            side(tr |> filter(comp == "ko"), "defteam", -1, "_k")) |>
    pivot_wider(names_from = comp, values_from = x, values_fill = 0) |>
    mutate(st_net = fg_k + punt_k + punt_r + ko_r + ko_k)
}

# --- kicker multi-season value ------------------------------------------------------------------
kick <- map_dfr(DEV_SEASONS, \(y) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", y)),
                 col_select = c("game_id", "play_id", "season", "season_type", "posteam", "play_type", "kicker_player_id",
                                "kick_distance", "field_goal_result", "extra_point_result", "roof"))) |>
  filter(season_type == "REG", play_type %in% c("field_goal", "extra_point"), !is.na(kicker_player_id)) |>
  mutate(fg = play_type == "field_goal",
         made = ifelse(fg, field_goal_result == "made", extra_point_result == "good"),
         dome = as.numeric(roof %in% c("dome", "closed"))) |>
  filter(!is.na(made), !fg | !is.na(kick_distance))
# expected make probability: FG by distance (spline) + dome + era trend; XP by era (fit on all DEV kicks: a league curve)
fgm <- glm(made ~ splines::ns(kick_distance, 4) + dome + season, family = binomial, data = kick |> filter(fg))
xpm <- glm(made ~ season, family = binomial, data = kick |> filter(!fg))
kick <- kick |> mutate(p = ifelse(fg, predict(fgm, pick(everything()), type = "response"), predict(xpm, pick(everything()), type = "response")),
                       epa = ifelse(fg, 3, 1) * (made - p)) |>           # points above expected per attempt
  left_join(H$TG |> distinct(game_id, game_date), by = "game_id") |>
  select(season, game_id, play_id, team = posteam, kicker = kicker_player_id, epa, game_date)
kick_career <- kick |> group_by(kicker, season) |> summarise(s = sum(epa), n = n(), .groups = "drop")
kick_prior <- kick_career |> select(kicker, cur = season) |>
  inner_join(kick_career, by = "kicker", relationship = "many-to-many") |> filter(season < cur) |>
  mutate(w = DECAY^(cur - season - 1)) |> group_by(kicker, season = cur) |>
  summarise(ps = sum(w * s), pn = sum(w * n), .groups = "drop")
# most recent kicker before each target game (any earlier game this season, train or target)
kick_last <- kick |> distinct(season, team, game_id, game_date, kicker)
kicker_feats <- function(v, kk) {
  tg <- train_games(v)
  cur <- kick |> filter(game_id %in% tg) |> group_by(season, kicker) |> summarise(cs = sum(epa), cn = n(), .groups = "drop")
  team_tr <- kick |> filter(game_id %in% tg) |> group_by(season, team) |> summarise(ts = sum(epa), tn = n(), .groups = "drop")
  lg_apg <- kick |> filter(game_id %in% tg) |> group_by(season) |> summarise(apg = n() / n_distinct(paste(game_id, team)))
  VIEW[[v]]$tgt |> left_join(H$TG |> distinct(game_id, game_date), by = "game_id") |>
    left_join(kick_last |> rename(gd0 = game_date, gid0 = game_id), by = c("season", "team"), relationship = "many-to-many") |>
    filter(is.na(gd0) | gd0 < game_date) |> group_by(season, team, game_id) |> slice_max(gd0, n = 1, with_ties = FALSE) |> ungroup() |>
    left_join(cur, by = c("season", "kicker")) |> left_join(kick_prior, by = c("kicker", "season")) |>
    left_join(team_tr, by = c("season", "team")) |> left_join(lg_apg, by = "season") |>
    mutate(across(c(cs, cn, ps, pn, ts, tn), \(x) coalesce(x, 0)),
           kval = (cs + ps) / (cn + pn + kk),                  # shrunk to 0 = expected
           kick_v = kval * apg) |>
    select(season, game_id, team, kick_v)
}

# --- specs ----------------------------------------------------------------------------------------
QB <- c("qbv", "qbc")
KST <- c(0, 25, 50, 100, 200, 400)
KKICK <- c(10, 25, 50, 100, 200)
COMP <- c("fg_k", "punt_k", "punt_r", "ko_r", "ko_k")
qgf <- map(c(A = "A", B = "B"), \(v) qb_game_feats2(v, 400, TRUE, TRUE, TRUE) |> select(season, game_id, team, qbv, qbc))
stf <- map(c(A = "A", B = "B"), \(v) map(KST, \(k) st_feats(v, k)) |> set_names(KST))
kf  <- map(c(A = "A", B = "B"), \(v) map(KKICK, \(kk) kicker_feats(v, kk)) |> set_names(KKICK))
gfe <- function(v, kk) qgf[[v]] |> left_join(kf[[v]][[as.character(kk)]], by = c("season", "game_id", "team")) |> mutate(kick_v = coalesce(kick_v, 0))

# team features enter z-scored within season in game_rows(); ST components are in points/game,
# but z-scoring is harmless for a linear LOSO fit (the coefficient absorbs scale).
run_spec <- function(rb, v, tcols, gcols, k, kk) {
  loso_games(game_rows(rb, v, stf[[v]][[as.character(k)]], tcols, gfe(v, kk), c(QB, gcols)), c(tcols, QB, gcols))
}
w_scrim <- as.numeric(!is_st)
res <- list(); coefs <- list()
for (bn in names(BASES)) {
  b <- BASES[[bn]]
  scr <- c(b, list(w_off = w_scrim, w_def = w_scrim))
  rb <- list(pooled = map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, b, v))),
             scrim  = map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, scr, v))))
  ref <- map(c(A = "A", B = "B"), \(v) run_spec(rb$pooled[[v]], v, character(0), character(0), 0, 10))
  SPECS <- list(
    scrim            = list(base = "scrim",  t = character(0), g = character(0), grid = expand_grid(k = 0, kk = 10)),
    `scrim+st`       = list(base = "scrim",  t = "st_net",     g = character(0), grid = expand_grid(k = KST, kk = 10)),
    `scrim+comp`     = list(base = "scrim",  t = COMP,         g = character(0), grid = expand_grid(k = KST, kk = 10)),
    `scrim+comp-fg+kicker` = list(base = "scrim", t = setdiff(COMP, "fg_k"), g = "kick_v", grid = expand_grid(k = KST, kk = KKICK)),
    `pooled+st`      = list(base = "pooled", t = "st_net",     g = character(0), grid = expand_grid(k = KST, kk = 10)),
    `pooled+kicker`  = list(base = "pooled", t = character(0), g = "kick_v",     grid = expand_grid(k = 0, kk = KKICK)))
  for (sn in names(SPECS)) {
    sp <- SPECS[[sn]]
    preds <- map(c(A = "A", B = "B"), \(v) pmap(sp$grid, \(k, kk) run_spec(rb[[sp$base]][[v]], v, sp$t, sp$g, k, kk)))
    rmat <- map(preds$A, \(p) score(H, p, "A")$r) |> do.call(what = rbind)
    ss <- names(rb$pooled$A)
    pick <- map_int(ss, \(s) which.max(rowMeans(rmat[, setdiff(ss, s), drop = FALSE]))) |> set_names(ss)
    nest <- map(c(A = "A", B = "B"), \(v) map(ss, \(s) game_pred(preds[[v]][[pick[[s]]]][[s]])) |> set_names(ss))
    modal <- as.integer(names(which.max(table(pick))))
    res[[paste(bn, sn)]] <- compare(H, nest$A, nest$B, ref$A, ref$B) |>
      mutate(base = bn, spec = sn, modal = sprintf("k=%g kk=%g", sp$grid$k[modal], sp$grid$kk[modal]),
             pick_share = max(table(pick)) / length(pick), .before = 1)
    coefs[[paste(bn, sn)]] <- paste(names(attr(preds$A[[modal]], "coef")), attr(preds$A[[modal]], "coef"), sep = "=", collapse = " ")
  }
}
res <- bind_rows(res) |> mutate(coefs = unlist(coefs))
cli::cli_h1("Special teams (DEV, game-level; Δ vs pooled base + per-game QB)")
print(res |> select(base, spec, modal, pick_share, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |>
        mutate(across(where(is.double), \(x) round(x, 3))), width = 220)
cat("\nFull-DEV coefficients (modal variant; team terms are within-season z, game terms in points):\n")
walk2(paste(res$base, res$spec), res$coefs, \(i, c) cat(" ", i, ":", c, "\n"))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "special_teams_dev.parquet"))
cli::cli_alert_success("Wrote special_teams_dev.parquet")
