# =============================================================================
# 30_xepa_v2.R
# xEPA v2 (DEV, game level, target future margin): luck-adjusted play values,
# then component weights as in v1 (29_xepa.R). Built on plain EPA with our
# opponent adjustment; wEPA is only a benchmark.
#
# Stage 1, luck adjustments (fixed transforms, no fitting; constants for a
# season's plays come from the OTHER DEV seasons). Offense value v_off and
# defense value v_def can differ.
#   fum      fumble recovery luck, by type (sack strip, carry, scramble,
#            reception, other, special teams):
#            v = epa − (lost − p_lost) · (mean epa lost − mean epa kept)
#   sackdef  defense only: non-fumble sack → mean non-fumble sack EPA
#            (sack depth reflects the offense, not the rusher; earlier finding)
#   int_ret  every INT valued at the catch spot with no return:
#            −EP(1st & 10 for the defense at the spot) − ep_before
#            (end-zone catch → touchback at the 20; air_yards NA → actual)
#   int_p6   only pick-sixes (INT with a touchdown) get that value
#   fgdef    defense only: FG outcome → expected, by distance and dome
#            v = epa − (made − p_make) · Δ(distance bin)
#   fgboth   the same for the kicking team too
#   all      fum + sackdef + int_ret + fgdef;  all_p6: fum + sackdef + int_p6 + fgdef
# Each config is scored with equal weights (no fitting) against plain EPA.
#
# Stage 2, xEPA v2: component weights (ridge toward equal, split-half target,
# which won every fold in v1), with luck config ∈ {none, all, all_p6} ×
# component set ∈ {coarse, v2} × λ chosen by inner LOSO.
#   v2 set (each side): kneel, penalty, ST, garbage (wp < .1 or > .9),
#   turnover, goal line (yardline < 3, down < 4), sack, incompletion,
#   completion, rush — first match wins, in that order.
# Output: data/processed/xepa_v2_luck_dev.parquet, xepa_v2_dev.parquet,
#         xepa_v2_weights_dev.parquet
# =============================================================================

options(qb_game_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))
suppressMessages(library(splines))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")
SS <- as.character(H_SEASONS)

# --- play flags -----------------------------------------------------------------------------------
z <- \(x) coalesce(x, 0) == 1
pt <- P$play_type
f_fum <- z(P$fumble); f_lost <- z(P$fumble_lost); f_sack <- z(P$sack); f_int <- z(P$interception)
f_comp <- z(P$complete_pass); f_scr <- z(P$qb_scramble); f_rush <- z(P$rush_attempt); f_td <- z(P$touchdown)
is_kn <- pt %in% c("qb_kneel", "qb_spike"); is_pen <- pt == "no_play"
is_st <- pt %in% c("kickoff", "punt", "field_goal", "extra_point")
fum_type <- case_when(!f_fum ~ NA_character_, is_st ~ "st", f_sack ~ "sack", f_scr ~ "scramble",
                      f_comp ~ "reception", f_rush ~ "carry", TRUE ~ "other")
rows_of <- \(s) P$season == as.integer(s)

# EP for 1st & 10 by yardline (nflfastR ep, smoothed): the INT catch-spot value
ep1 <- tibble(y = P$yardline_100, ep = P$ep) |> filter(P$down == 1, P$ydstogo == 10 | P$ydstogo == P$yardline_100, !is.na(ep)) |>
  group_by(y) |> summarise(ep = mean(ep), n = n())
ep_fit <- loess(ep ~ y, ep1, weights = n, span = 0.3)
ep_at <- function(y) predict(ep_fit, pmin(pmax(y, 1), 99))

# --- luck transforms ------------------------------------------------------------------------------
adj_fum <- function(v) {
  for (s in SS) {
    k <- P$season != as.integer(s)
    cst <- tibble(t = fum_type[k], lost = f_lost[k], e = P$epa[k]) |> filter(!is.na(t)) |>
      group_by(t) |> summarise(p = mean(lost), d = mean(e[lost]) - mean(e[!lost]))
    i <- which(rows_of(s) & !is.na(fum_type)); m <- match(fum_type[i], cst$t)
    v[i] <- v[i] - (f_lost[i] - cst$p[m]) * cst$d[m]
  }
  v
}
adj_sack <- function(v) {
  sk <- f_sack & !f_fum
  for (s in SS) { k <- !rows_of(s); i <- which(rows_of(s) & sk); v[i] <- mean(P$epa[k & sk]) }
  v
}
int_nr <- local({                                                 # no-return INT value (INT plays only)
  v <- P$epa; i <- which(f_int & !is.na(P$air_yards))
  spot <- P$yardline_100[i] - P$air_yards[i]
  v[i] <- -ep_at(ifelse(spot <= 0, 80, 100 - spot)) - P$ep[i]
  v
})
adj_int <- function(v, p6_only) { i <- which(f_int & (!p6_only | f_td)); v[i] <- int_nr[i]; v }
fg <- pt == "field_goal" & !is.na(P$field_goal_result)
fg_made <- P$field_goal_result == "made"
fg_dome <- coalesce(P$roof, "") %in% c("dome", "closed")
fg_bin <- cut(P$kick_distance, c(0, 30, 35, 40, 45, 50, 55, 80))
adj_fg <- function(v) {
  for (s in SS) {
    k <- which(!rows_of(s) & fg); i <- which(rows_of(s) & fg)
    d <- tibble(made = fg_made[k], dist = P$kick_distance[k], dome = fg_dome[k], bin = fg_bin[k], e = P$epa[k])
    m <- glm(made ~ ns(dist, 4) + dome, binomial, d)
    p <- predict(m, tibble(dist = P$kick_distance[i], dome = fg_dome[i]), type = "response")
    dl <- d |> group_by(bin) |> summarise(dd = mean(e[made]) - mean(e[!made]))
    v[i] <- v[i] - (fg_made[i] - p) * dl$dd[match(fg_bin[i], dl$bin)]
  }
  v
}
LUCK <- list(none = character(0), fum = "fum", sackdef = "sackdef", int_ret = "int_ret", int_p6 = "int_p6",
             fgdef = "fgdef", fgboth = "fgboth", all = c("fum", "sackdef", "int_ret", "fgdef"),
             all_p6 = c("fum", "sackdef", "int_p6", "fgdef"))
luck_values <- function(cfg) {
  vo <- P$epa
  if ("fum" %in% cfg) vo <- adj_fum(vo)
  if ("int_ret" %in% cfg) vo <- adj_int(vo, FALSE)
  if ("int_p6" %in% cfg) vo <- adj_int(vo, TRUE)
  vd <- vo
  if ("sackdef" %in% cfg) vd <- adj_sack(vd)
  if ("fgdef" %in% cfg) vd <- adj_fg(vd)
  if ("fgboth" %in% cfg) { vo <- adj_fg(vo); vd <- adj_fg(vd) }
  list(v_off = vo, v_def = vd)
}
LV <- map(LUCK, luck_values)
cat(sprintf("INT EPA mean: actual %.3f, no return %.3f (n %d, air_yards NA %d); pick-sixes %d\n",
            mean(P$epa[f_int]), mean(int_nr[f_int]), sum(f_int), sum(f_int & is.na(P$air_yards)), sum(f_int & f_td)))
cat(sprintf("Fumbles %d (lost %.1f%%); FG attempts %d; non-fumble sacks %d\n", sum(f_fum), 100 * mean(f_lost[f_fum]), sum(fg), sum(f_sack & !f_fum)))

# --- stage 1: luck configs, equal weights ---------------------------------------------------------
rb <- map(BASES, \(b) map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, b, v))))
RL <- map(LV, \(lv) map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, list(v_off = lv$v_off, v_def = lv$v_def), v))))
luck_res <- map_dfr(names(RL), \(n) compare(H, RL[[n]]$A, RL[[n]]$B, rb$plain$A, rb$plain$B) |> mutate(luck = n, .before = 1))
cli::cli_h1("Stage 1: luck adjustments, equal weights, vs plain EPA (future margin)")
print(luck_res |> select(luck, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 3))), width = 200)

# --- stage 2: components -------------------------------------------------------------------------
late <- coalesce(P$down, 1) >= 3
garb <- coalesce(P$wp, .5) < .1 | coalesce(P$wp, .5) > .9
goal <- coalesce(P$yardline_100, 99) < 3 & coalesce(P$down, 4) < 4
COMP <- list(
  coarse = case_when(is_kn ~ "kneel", is_pen ~ "pen", is_st ~ "st", f_int | f_lost ~ "to",
                     pt == "pass" ~ "pass", TRUE ~ "rush"),
  v2 = case_when(is_kn ~ "kneel", is_pen ~ "pen", is_st ~ "st", garb ~ "garb", f_int | f_lost ~ "to", goal ~ "goal",
                 f_sack ~ "sack", pt == "pass" & !f_comp ~ "inc", pt == "pass" ~ "comp", TRUE ~ "rush"))
print(table(COMP$v2))

comp_mat <- function(S, cid, lv) {
  lvl <- sort(unique(cid))
  o <- sapply(lvl, \(c) fe_season(S, lv$v_off * (cid == c), NULL)$off)
  d <- sapply(lvl, \(c) fe_season(S, lv$v_def * (cid == c), NULL)$def)
  m <- cbind(o, d); colnames(m) <- c(paste0("o_", lvl), paste0("d_", lvl)); rownames(m) <- S$teams
  m
}
sub_S <- function(S, mask) { D <- S$D[mask, ]; list(rows = S$rows[mask], nt = S$nt, D = D, DtD = crossprod(D), teams = S$teams) }
gfeat <- function(M, hi, ai) { x <- M[hi, , drop = FALSE] - M[ai, , drop = FALSE]; dc <- startsWith(colnames(M), "d_"); x[, dc] <- -x[, dc]; x }
odd <- P$week %% 2 == 1
VARS <- expand_grid(luck = c("none", "all", "all_p6"), cs = names(COMP)) |> mutate(v = paste(luck, cs, sep = "_"))

CM <- pmap(VARS, function(luck, cs, v) map(SS |> set_names(), function(s) {
  SA <- H$A[[s]]; lv <- LV[[luck]]; cid <- COMP[[cs]]
  list(full = comp_mat(SA, cid, lv), viewB = comp_mat(H$B[[s]], cid, lv),
       odd = comp_mat(sub_S(SA, odd[SA$rows]), cid, lv), even = comp_mat(sub_S(SA, !odd[SA$rows]), cid, lv))
})) |> set_names(VARS$v)
chk <- CM$all_v2[["2005"]]$full; ref <- RL$all$A[["2005"]]
stopifnot(max(abs(rowSums(chk[, startsWith(colnames(chk), "o_")]) - rowSums(chk[, startsWith(colnames(chk), "d_")]) - ref)) < 1e-8)
cli::cli_alert_success("Component ratings built (sum check passed)")

trg <- sched |> filter(game_id %in% train_games("A"))
rows_direct <- function(v, s) { S <- H$A[[s]]; list(X = gfeat(CM[[v]][[s]]$full, S$g$hi, S$g$ai), y = S$g$margin, home = as.numeric(!S$g$neutral)) }
rows_split <- function(v, s) { S <- H$A[[s]]
  d <- trg |> filter(season == as.integer(s)); hi <- match(d$home_team, S$teams); ai <- match(d$away_team, S$teams); ow <- d$week %% 2 == 1
  list(X = rbind(gfeat(CM[[v]][[s]]$even, hi[ow], ai[ow]), gfeat(CM[[v]][[s]]$odd, hi[!ow], ai[!ow])),
       y = c(d$result[ow], d$result[!ow]), home = as.numeric(d$location != "Neutral")[c(which(ow), which(!ow))]) }
SPLIT <- map(VARS$v |> set_names(), \(v) map(SS |> set_names(), \(s) rows_split(v, s)))
DIRECT <- map(VARS$v |> set_names(), \(v) map(SS |> set_names(), \(s) rows_direct(v, s)))
fit_beta <- function(rl, lam) {
  X <- do.call(rbind, map(rl, "X")); y <- unlist(map(rl, "y")); h <- unlist(map(rl, "home")); k <- ncol(X); Z <- cbind(X, h)
  Pen <- matrix(0, k + 1, k + 1); Pen[1:k, 1:k] <- lam * mean(diag(crossprod(X))) * (diag(k) - 1 / k)
  setNames(solve(crossprod(Z) + Pen, crossprod(Z, y))[1:k], colnames(X))
}
LAMS <- c(0, 0.01, 0.03, 0.1, 0.3, 1, 3, 10, 1e6)
outer <- map(SS |> set_names(), function(s) {
  tr <- setdiff(SS, s)
  inner <- map_dfr(VARS$v, \(v) map_dfr(LAMS, \(lam) tibble(v, lam, r_inner = mean(map_dbl(tr, \(i) {
    d <- DIRECT[[v]][[i]]; cor(as.vector(d$X %*% fit_beta(SPLIT[[v]][setdiff(tr, i)], lam)), d$y) })))))
  best <- inner |> group_by(v) |> slice_max(r_inner, n = 1, with_ties = FALSE) |> ungroup()
  fits <- map(seq_len(nrow(best)), \(j) list(v = best$v[j], lam = best$lam[j], r_inner = best$r_inner[j],
                                              b = fit_beta(SPLIT[[best$v[j]]][tr], best$lam[j]))) |> set_names(best$v)
  list(fits = fits, pick = best$v[which.max(best$r_inner)])
})
cli::cli_alert_success("Nested LOSO done")
xepa_team <- function(M, b) { o <- startsWith(colnames(M), "o_"); setNames(as.vector(M[, o, drop = FALSE] %*% b[o] - M[, !o, drop = FALSE] %*% b[!o]), rownames(M)) }
xr <- function(vsel) {
  get <- \(s, w) { f <- outer[[s]]$fits[[if (vsel == "nested") outer[[s]]$pick else vsel]]; xepa_team(CM[[f$v]][[s]][[w]], f$b) }
  list(A = map(SS |> set_names(), \(s) get(s, "full")), B = map(SS |> set_names(), \(s) get(s, "viewB")))
}
X <- map(c(VARS$v, "nested") |> set_names(), xr)

wepa_raw <- function(v) map(H[[v]], \(S) { i <- S$rows
  o <- tapply(BASES$nfelo$v_off[i], factor(P$posteam[i], S$teams), sum); d <- tapply(BASES$nfelo$v_def[i], factor(P$defteam[i], S$teams), sum)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct); setNames(as.vector((o - d) / ng), S$teams) })
REF <- list(plain = rb$plain, wepa_raw = list(A = wepa_raw("A"), B = wepa_raw("B")), wepa_adj = rb$nfelo,
            luck_all = RL$all)
res <- map_dfr(names(X), \(n) map_dfr(names(REF), \(rn) compare(H, X[[n]]$A, X[[n]]$B, REF[[rn]]$A, REF[[rn]]$B) |> mutate(xepa = n, vs = rn, .before = 1)))
qf <- map(c(A = "A", B = "B"), \(v) qb_game_feats2(v, 400, TRUE, TRUE, TRUE))
with_qb <- function(r) map(c(A = "A", B = "B"), \(v) loso_games(game_rows(r[[v]], v, gfeat = qf[[v]], gcols = c("qbv", "qbc")), c("qbv", "qbc")) |> map(game_pred))
qx <- with_qb(X$nested); qn <- with_qb(rb$nfelo); qp <- with_qb(rb$plain)
res <- bind_rows(res,
  compare(H, qx$A, qx$B, qp$A, qp$B) |> mutate(xepa = "nested + QB", vs = "plain + QB", .before = 1),
  compare(H, qx$A, qx$B, qn$A, qn$B) |> mutate(xepa = "nested + QB", vs = "wepa_adj + QB", .before = 1))

W <- imap_dfr(outer, \(o, s) imap_dfr(o$fits, \(f, v) tibble(season = s, v, lam = f$lam, comp = names(f$b), b = f$b))) |>
  group_by(season, v) |> mutate(rel = b / mean(b)) |> ungroup()
picks <- tibble(season = SS, pick = map_chr(outer, "pick"), lam = map_dbl(outer, \(o) o$fits[[o$pick]]$lam))
cli::cli_h1("Stage 2: xEPA v2")
print(picks, n = Inf)
print(W |> filter(v %in% unique(picks$pick)) |> group_by(v, comp) |>
        summarise(cell = sprintf("%.2f [%.2f,%.2f]", mean(rel), min(rel), max(rel)), .groups = "drop") |>
        pivot_wider(names_from = v, values_from = cell), n = Inf, width = 200)
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 200)
write_parquet(luck_res, file.path(PROJ_ROOT, "data", "processed", "xepa_v2_luck_dev.parquet"))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "xepa_v2_dev.parquet"))
write_parquet(W, file.path(PROJ_ROOT, "data", "processed", "xepa_v2_weights_dev.parquet"))
cli::cli_alert_success("Wrote xepa_v2_luck_dev.parquet, xepa_v2_dev.parquet, xepa_v2_weights_dev.parquet")
