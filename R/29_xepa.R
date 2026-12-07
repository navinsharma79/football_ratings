# =============================================================================
# 29_xepa.R
# xEPA: a predictive per-play metric built on plain EPA with our opponent
# adjustment (not on wEPA). Target: future margin. DEV only.
#
# Decomposition. The FE solve (harness fe_season) is linear in the play values,
# so with v_c = epa · 1[play in component c] the plain rating splits exactly:
#   plain = Σ_c off_c − Σ_c def_c
# xEPA = Σ_c a_c·off_c − Σ_c b_c·def_c, with one weight per component and side.
# Equal weights = plain EPA (≈ opponent-adjusted margin, since EPA over all
# plays telescopes to the score).
#
# Component sets:
#   coarse  pass, rush, turnover (INT / fumble lost), special teams (kickoff,
#           punt, FG, PAT), penalty (no_play), kneel/spike          (12 weights)
#   fine    as coarse, with pass and rush split into early (1st–2nd) and late
#           (3rd–4th) downs                                           (16 weights)
#
# Fitting (per outer held-out season s, other 14 seasons only):
#   margin = Σ β·x + h·home, x = home − away component ratings, ridge penalty
#   λ·Σ(β − mean β)² (λ → ∞ gives plain EPA, so plain is nested).
#   Two fit targets:
#     direct  holdout games (view A) of the other seasons, features from their
#             train games
#     split   train games of the other seasons: odd-week games predicted from
#             even-week ratings and vice versa (more rows, no holdout use)
#   λ and the variant (set × target) are chosen jointly by inner LOSO over the
#   14 seasons, scored on holdout margin. The held-out season is never used.
# Scoring: game-level r with future margin (view A; view B for replication),
# vs plain EPA, opponent-adjusted wEPA, unaltered wEPA, SRS margin; and
# xEPA + per-game QB model vs nfelo EPA + QB model (the current best).
# Also: split-half reliability of each component (team level).
# Output: data/processed/xepa_dev.parquet, xepa_weights_dev.parquet
# =============================================================================

options(qb_game_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")

# --- components ------------------------------------------------------------------------------
pt <- P$play_type
is_to <- coalesce(P$interception, 0) == 1 | coalesce(P$fumble_lost, 0) == 1
is_kn <- pt %in% c("qb_kneel", "qb_spike")
is_st <- pt %in% c("kickoff", "punt", "field_goal", "extra_point")
is_pen <- pt == "no_play"
is_pass <- pt == "pass"; is_rush <- pt == "run"
late <- coalesce(P$down, 1) >= 3
COMP <- list(
  coarse = case_when(is_kn ~ "kneel", is_pen ~ "pen", is_st ~ "st", is_to ~ "to",
                     is_pass ~ "pass", is_rush ~ "rush", TRUE ~ "other"),
  fine = case_when(is_kn ~ "kneel", is_pen ~ "pen", is_st ~ "st", is_to ~ "to",
                   is_pass & !late ~ "pass_e", is_pass & late ~ "pass_l",
                   is_rush & !late ~ "rush_e", is_rush & late ~ "rush_l", TRUE ~ "other"))
for (cs in names(COMP)) print(table(COMP[[cs]]))
stopifnot(!any(COMP$coarse == "other"))

# component ratings for one S (rows, nt, D, DtD): matrix teams × (off_c…, def_c…)
comp_mat <- function(S, cid) {
  lv <- sort(unique(cid))
  r <- map(lv, \(c) fe_season(S, P$epa * (cid == c), NULL))
  m <- cbind(sapply(r, `[[`, "off"), sapply(r, `[[`, "def"))
  colnames(m) <- c(paste0("o_", lv), paste0("d_", lv)); rownames(m) <- S$teams
  m
}
sub_S <- function(S, mask) { D <- S$D[mask, ]; list(rows = S$rows[mask], nt = S$nt, D = D, DtD = crossprod(D), teams = S$teams) }
# game features: offense home − away; defense −(home − away) so every column adds to the rating diff
gfeat <- function(M, hi, ai) {
  x <- M[hi, , drop = FALSE] - M[ai, , drop = FALSE]
  x[, startsWith(colnames(M), "d_")] <- -x[, startsWith(colnames(M), "d_")]
  x
}
SS <- as.character(H_SEASONS)
odd <- P$week %% 2 == 1

CM <- map(names(COMP) |> set_names(), function(cs) {
  cid <- COMP[[cs]]
  map(SS |> set_names(), function(s) {
    SA <- H$A[[s]]; SB <- H$B[[s]]
    full <- comp_mat(SA, cid)
    stopifnot(max(abs(rowSums(full[, startsWith(colnames(full), "o_")]) - rowSums(full[, startsWith(colnames(full), "d_")]) -
                      (fe_season(SA, P$epa, NULL)$off - fe_season(SA, P$epa, NULL)$def))) < 1e-8)
    hA <- comp_mat(sub_S(SA, odd[SA$rows]), cid); hB <- comp_mat(sub_S(SA, !odd[SA$rows]), cid)
    list(full = full, viewB = comp_mat(SB, cid), odd = hA, even = hB)
  })
})
cli::cli_alert_success("Component ratings built (sum check passed)")

# rows for fitting --------------------------------------------------------------------------------
trg <- sched |> filter(game_id %in% train_games("A"))
rows_direct <- function(cs, s) { S <- H$A[[s]]; M <- CM[[cs]][[s]]$full
  list(X = gfeat(M, S$g$hi, S$g$ai), y = S$g$margin, home = as.numeric(!S$g$neutral)) }
rows_split <- function(cs, s) { S <- H$A[[s]]
  d <- trg |> filter(season == as.integer(s)); hi <- match(d$home_team, S$teams); ai <- match(d$away_team, S$teams)
  ow <- d$week %% 2 == 1
  X <- rbind(gfeat(CM[[cs]][[s]]$even, hi[ow], ai[ow]), gfeat(CM[[cs]][[s]]$odd, hi[!ow], ai[!ow]))
  list(X = X, y = c(d$result[ow], d$result[!ow]), home = as.numeric(d$location != "Neutral")[c(which(ow), which(!ow))]) }
ROWS <- map(names(COMP) |> set_names(), \(cs) list(direct = map(SS |> set_names(), \(s) rows_direct(cs, s)),
                                                    split  = map(SS |> set_names(), \(s) rows_split(cs, s))))

fit_beta <- function(rl, lam) {
  X <- do.call(rbind, map(rl, "X")); y <- unlist(map(rl, "y")); h <- unlist(map(rl, "home"))
  k <- ncol(X); Z <- cbind(X, h)
  Pen <- matrix(0, k + 1, k + 1); Pen[1:k, 1:k] <- lam * mean(diag(crossprod(X))) * (diag(k) - 1 / k)
  b <- solve(crossprod(Z) + Pen, crossprod(Z, y))[1:k]
  setNames(b, colnames(X))
}
r_season <- function(cs, b, s) { d <- rows_direct(cs, s); cor(as.vector(d$X %*% b), d$y) }

LAMS <- c(0, 0.01, 0.03, 0.1, 0.3, 1, 3, 10, 1e6)
VARS <- expand_grid(cs = names(COMP), tgt = c("direct", "split")) |> mutate(v = paste(cs, tgt, sep = "_"))

# --- nested LOSO ---------------------------------------------------------------------------------
outer <- map(SS |> set_names(), function(s) {
  tr <- setdiff(SS, s)
  inner <- pmap_dfr(VARS, function(cs, tgt, v) map_dfr(LAMS, function(lam) {
    r <- map_dbl(tr, \(i) r_season(cs, fit_beta(ROWS[[cs]][[tgt]][setdiff(tr, i)], lam), i))
    tibble(v, cs, tgt, lam, r_inner = mean(r))
  }))
  best_by_v <- inner |> group_by(v) |> slice_max(r_inner, n = 1, with_ties = FALSE) |> ungroup()
  fits <- pmap(best_by_v, function(v, cs, tgt, lam, r_inner) list(v = v, cs = cs, lam = lam, r_inner = r_inner,
                                                                  b = fit_beta(ROWS[[cs]][[tgt]][tr], lam)))
  list(fits = set_names(fits, best_by_v$v), pick = best_by_v$v[which.max(best_by_v$r_inner)], inner = inner)
})
cli::cli_alert_success("Nested LOSO done")

# team xEPA ratings from a fit (offense weights a_c, defense weights b_c)
xepa_team <- function(M, b) {
  off <- startsWith(colnames(M), "o_")
  setNames(as.vector(M[, off, drop = FALSE] %*% b[off] - M[, !off, drop = FALSE] %*% b[!off]), rownames(M))
}
xr <- function(vsel) {   # vsel: variant id, or "nested"
  A <- map(SS |> set_names(), \(s) { f <- outer[[s]]$fits[[if (vsel == "nested") outer[[s]]$pick else vsel]]; xepa_team(CM[[f$cs]][[s]]$full, f$b) })
  B <- map(SS |> set_names(), \(s) { f <- outer[[s]]$fits[[if (vsel == "nested") outer[[s]]$pick else vsel]]; xepa_team(CM[[f$cs]][[s]]$viewB, f$b) })
  list(A = A, B = B)
}
X <- map(c(VARS$v, "nested") |> set_names(), xr)

# --- references ------------------------------------------------------------------------------------
rb <- map(BASES, \(b) map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, b, v))))
wepa_raw <- function(v) map(H[[v]], \(S) {
  i <- S$rows
  o <- tapply(BASES$nfelo$v_off[i], factor(P$posteam[i], S$teams), sum)
  d <- tapply(BASES$nfelo$v_def[i], factor(P$defteam[i], S$teams), sum)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct)
  setNames(as.vector((o - d) / ng), S$teams) })
REF <- list(plain = rb$plain, wepa_adj = rb$nfelo, wepa_raw = list(A = wepa_raw("A"), B = wepa_raw("B")))

res <- map_dfr(names(X), \(n) map_dfr(names(REF), \(rn)
  compare(H, X[[n]]$A, X[[n]]$B, REF[[rn]]$A, REF[[rn]]$B) |> mutate(xepa = n, vs = rn, .before = 1)))

# full predictor: + per-game QB model (k 400, hist, oppadj, league dbpg, qbc), LOSO
qf <- map(c(A = "A", B = "B"), \(v) qb_game_feats2(v, 400, TRUE, TRUE, TRUE))
with_qb <- function(r) map(c(A = "A", B = "B"), \(v) loso_games(game_rows(r[[v]], v, gfeat = qf[[v]], gcols = c("qbv", "qbc")), c("qbv", "qbc")) |> map(game_pred))
qb_x <- with_qb(X$nested); qb_n <- with_qb(rb$nfelo); qb_p <- with_qb(rb$plain)
res_qb <- bind_rows(compare(H, qb_x$A, qb_x$B, qb_n$A, qb_n$B) |> mutate(xepa = "nested + QB", vs = "wepa_adj + QB", .before = 1),
                    compare(H, qb_x$A, qb_x$B, qb_p$A, qb_p$B) |> mutate(xepa = "nested + QB", vs = "plain + QB", .before = 1))

# --- weights and diagnostics ---------------------------------------------------------------------
W <- imap_dfr(outer, \(o, s) imap_dfr(o$fits, \(f, v) tibble(season = s, v, lam = f$lam, comp = names(f$b), b = f$b))) |>
  group_by(season, v) |> mutate(rel = b / mean(b)) |> ungroup()
wsum <- W |> group_by(v, comp) |> summarise(rel_mean = mean(rel), rel_lo = min(rel), rel_hi = max(rel), .groups = "drop")
picks <- tibble(season = SS, pick = map_chr(outer, "pick"), lam = map_dbl(outer, \(o) o$fits[[o$pick]]$lam))
# split-half reliability: team-level r(odd-week component, even-week component), mean over seasons
rel <- map_dfr(names(COMP), \(cs) map_dfr(SS, \(s) { m1 <- CM[[cs]][[s]]$odd; m2 <- CM[[cs]][[s]]$even
  sdf <- apply(CM[[cs]][[s]]$full, 2, sd)
  tibble(set = cs, season = s, comp = colnames(m1), r = map_dbl(seq_len(ncol(m1)), \(j) cor(m1[, j], m2[, j])), sd = sdf) })) |>
  group_by(set, comp) |> summarise(split_half_r = mean(r), sd_full = mean(sd), .groups = "drop")

cli::cli_h1("xEPA, DEV game-level (target: future margin)")
cli::cli_h2("Split-half reliability of each component (team level, odd vs even weeks)")
print(rel |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
cli::cli_h2("Nested picks per held-out season")
print(picks, n = Inf)
cli::cli_h2("Weights relative to the mean weight (1 = plain EPA); mean and range over the 15 folds")
print(wsum |> mutate(cell = sprintf("%.2f [%.2f,%.2f]", rel_mean, rel_lo, rel_hi)) |> select(v, comp, cell) |>
        pivot_wider(names_from = v, values_from = cell), n = Inf, width = 220)
cli::cli_h2("xEPA vs references (Δr = xEPA − vs)")
print(bind_rows(res, res_qb) |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |>
        mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 220)
write_parquet(bind_rows(res, res_qb), file.path(PROJ_ROOT, "data", "processed", "xepa_dev.parquet"))
write_parquet(W, file.path(PROJ_ROOT, "data", "processed", "xepa_weights_dev.parquet"))
write_parquet(rel, file.path(PROJ_ROOT, "data", "processed", "xepa_reliability_dev.parquet"))
cli::cli_alert_success("Wrote xepa_dev.parquet, xepa_weights_dev.parquet, xepa_reliability_dev.parquet")
