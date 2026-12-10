# =============================================================================
# 52_market_diagnostic.R
# Where does nfelo's early-season lead come from? (user, 2026-12-10)
# DIAGNOSTIC ONLY: nfelo / market values are never model inputs (user,
# 2026-12-09: no market inputs). DEV 2009-15 (nfelo seasons).
# nfelo's preseason rating blends last season with market win totals; its
# in-season Elo updates also lean on the market. Questions:
#   1. prior swap  our weekly blend (xEPA + QB + smooth fade) with nfelo's
#                  week-1 team Elo as the preseason rating: if weeks 2-4 reach
#                  nfelo, the gap is the prior (market information)
#   2. prior add   our two-season prior + nfelo's: does theirs know more?
#   3. updates     nfelo's in-season movement (current Elo − week-1 Elo) next
#                  to our blend: does nfelo update better than xEPA does?
#   4. encompass   margin ~ ours + nfelo_live, by bucket (LOSO): what is left
# Output: data/processed/market_diagnostic_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
NF <- read_csv(file.path(PROJ_ROOT, "data", "external", "nfelo", "nfelo_games.csv"), show_col_types = FALSE) |>
  mutate(game_id = str_replace_all(game_id, c("_LAR(?=_|$)" = "_STL", "_LAC(?=_|$)" = "_SD"))) |>
  select(game_id, elo_h = starting_nfelo_home, elo_a = starting_nfelo_away)

D <- G |> filter(season >= 2009) |> left_join(NF, by = "game_id")
stopifnot(!anyNA(D$elo_h), !anyNA(D$nfelo_live))
w1 <- D |> filter(week == min(week), .by = season)
ELO1 <- bind_rows(w1 |> transmute(season, team = home_team, elo1 = elo_h), w1 |> transmute(season, team = away_team, elo1 = elo_a))
stopifnot(!anyDuplicated(ELO1[c("season", "team")]), nrow(ELO1) == 32 * 7)
D <- D |> left_join(ELO1 |> rename(home_team = team, e1h = elo1), by = c("season", "home_team")) |>
  left_join(ELO1 |> rename(away_team = team, e1a = elo1), by = c("season", "away_team")) |>
  mutate(nf_pre = (e1h - e1a) / 25, nf_cur = (elo_h - elo_a) / 25, nf_upd = nf_cur - nf_pre)          # Elo/25 ≈ points
cat(sprintf("r(nfelo preseason, our preseason inputs), games 2009-15: p_xepa %.3f, two-season fit inputs p_xepa+p2 %.3f\n",
            cor(D$nf_pre, D$p_xepa), cor(D$nf_pre, D$p_xepa + 0.32 * D$p2_tot)))

# --- 1/2: preseason ratings (stage A LOSO over 2009-15) and the smooth-fade blend ---------------------------
G0 <- G; S0 <- SEAS; G <- D; SEAS <- sort(unique(D$season))
B2 <- c("p_xepa", "p2_tot", "qbp")
SPECS <- list(base = B2, nf = "nf_pre", nf_qb = c("nf_pre", "qbp"), both = c(B2, "nf_pre"))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients, 2009-15")
for (n in names(FA)) cat(sprintf("%-6s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
stopifnot(!any(c(names(SPECS), paste0("pre_", names(SPECS))) %in% names(D)))
for (n in names(SPECS)) { D[[paste0("pre_", n)]] <- FA[[n]]$pred; D[[n]] <- stageB_smooth(FA[[n]]$pred, D, SEAS) }
G <- G0; SEAS <- S0

# --- 3/4: add a term to a blend, per bucket, LOSO ------------------------------------------------------------
add_term <- function(base, extra) {
  pred <- numeric(nrow(D))
  for (bk in unique(D$bucket)) for (s in unique(D$season)) {
    tr <- D$bucket == bk & D$season != s; te <- D$bucket == bk & D$season == s
    X <- \(i) cbind(as.matrix(D[i, c(base, extra)]), home = D$home[i])
    cf <- lm.fit(X(tr), D$margin[tr])$coefficients; pred[te] <- X(te)[, c(base, extra), drop = FALSE] %*% cf[c(base, extra)] }
  pred
}
D$base_upd <- add_term("base", "nf_upd")            # our blend + nfelo's in-season movement
D$both_upd <- add_term("both", "nf_upd")
D$base_nfl <- add_term("base", "nfelo_live")        # our blend + nfelo itself
D$both_nfl <- add_term("both", "nfelo_live")
cf_tab <- map_dfr(c("1", "2-4", "5-8", "9-12", "13-17"), function(bk) { i <- D$bucket == bk
  z <- \(v) (D[[v]][i] - mean(D[[v]][i])) / sd(D[[v]][i]); m <- lm(D$margin[i] ~ z("base") + z("nfelo_live") + D$home[i])
  tibble(bucket = bk, games = sum(i), r_base_nfelo = cor(D$base[i], D$nfelo_live[i]),
         coef_base_per_sd = coef(m)[2], coef_nfelo_per_sd = coef(m)[3]) })
cli::cli_h2("Encompassing fit, all 2009-15 (points per sd)")
print(cf_tab |> mutate(across(where(is.double), \(x) round(x, 3))))

sc <- make_scorer(D, all_label = "1-17")
M <- c("pre_base", "pre_nf", "pre_nf_qb", "pre_both", "base", "nf", "nf_qb", "both", "base_upd", "both_upd", "base_nfl", "both_nfl", "nfelo_live", "spread_line")
cli::cli_h1("Market diagnostic, DEV 2009-15 (games {nrow(D)})")
print(sc$wide(map_dfr(M, sc$summ)), width = 200)
pairs <- bind_rows(sc$pair("nfelo_live", "base"), sc$pair("nf", "base"), sc$pair("nf_qb", "base"), sc$pair("both", "base"), sc$pair("nfelo_live", "both"),
                   sc$pair("base_upd", "base"), sc$pair("both_upd", "both"), sc$pair("base_nfl", "nfelo_live"), sc$pair("base_nfl", "base"))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
gap <- \(m, bk) { s <- sc$wide(map_dfr(c("base", m, "nfelo_live"), sc$summ)); (s[[bk]][2] - s[[bk]][1]) / (s[[bk]][3] - s[[bk]][1]) }
cat(sprintf("Share of the base→nfelo gap closed, weeks 2-4: prior swap nf_qb %.0f%%, prior add both %.0f%%, both + nfelo updates %.0f%%\n",
            100 * gap("nf_qb", "2-4"), 100 * gap("both", "2-4"), 100 * gap("both_upd", "2-4")))
cat(sprintf("Same, week 1: nf_qb %.0f%%, both %.0f%%\n", 100 * gap("nf_qb", "1"), 100 * gap("both", "1")))

# --- 5: split nfelo's prior: own carryover (end of s−1 Elo, no win totals) vs the week-1 rating ---------------
# End of s−1 = the starting Elo of each team's last game of s−1 (incl. playoffs; misses that game's update).
# nfelo rows start 2009, so this part runs on 2010-15. Only DEV seasons are read.
NFall <- read_csv(file.path(PROJ_ROOT, "data", "external", "nfelo", "nfelo_games.csv"), show_col_types = FALSE) |>
  mutate(season = as.integer(substr(game_id, 1, 4))) |> filter(season %in% 2009:2014) |>
  mutate(game_id = str_replace_all(game_id, c("_LAR(?=_|$)" = "_STL", "_LAC(?=_|$)" = "_SD")), wk = as.integer(substr(game_id, 6, 7)),
         away = str_split_i(game_id, "_", 3), home = str_split_i(game_id, "_", 4))
END <- bind_rows(NFall |> transmute(season, wk, t = home, elo = starting_nfelo_home), NFall |> transmute(season, wk, t = away, elo = starting_nfelo_away)) |>
  slice_max(wk, n = 1, by = c(season, t)) |> transmute(season = season + 1, t, elo_end = elo)
gid_t <- \(g, k) str_split_i(g, "_", k)
D10 <- D |> filter(season >= 2010) |> mutate(ht = gid_t(game_id, 4), at = gid_t(game_id, 3)) |>
  left_join(END |> rename(ht = t, eh = elo_end), by = c("season", "ht")) |> left_join(END |> rename(at = t, ea = elo_end), by = c("season", "at")) |>
  mutate(nf_end = (eh - ea) / 25)
stopifnot(!anyNA(D10$nf_end))
cat(sprintf("2010-15: r(nfelo week-1, nfelo end of last season) %.3f; r(nfelo end of last season, our p_xepa) %.3f; r(nfelo week-1, p_xepa) %.3f\n",
            cor(D10$nf_pre, D10$nf_end), cor(D10$nf_end, D10$p_xepa), cor(D10$nf_pre, D10$p_xepa)))
G0 <- G; S0 <- SEAS; G <- D10; SEAS <- sort(unique(D10$season))
SP5 <- list(base = B2, end_qb = c("nf_end", "qbp"), base_end = c(B2, "nf_end"), nf_qb = c("nf_pre", "qbp"), end_nf = c("nf_end", "nf_pre", "qbp"))
F5 <- map(SP5, stageA)
cli::cli_h2("Stage A coefficients, 2010-15")
for (n in names(F5)) cat(sprintf("%-9s %s\n", n, paste(names(F5[[n]]$coef), F5[[n]]$coef, sep = "=", collapse = " ")))
for (n in names(SP5)) { D10[[paste0("p5_", n)]] <- F5[[n]]$pred; D10[[paste0("b5_", n)]] <- stageB_smooth(F5[[n]]$pred, D10, SEAS) }
G <- G0; SEAS <- S0
sc5 <- make_scorer(D10, all_label = "1-17")
cli::cli_h1("nfelo prior split, DEV 2010-15 (games {nrow(D10)})")
print(sc5$wide(map_dfr(c(paste0("p5_", names(SP5)), paste0("b5_", names(SP5)), "nfelo_live"), sc5$summ)), width = 200)
print(bind_rows(sc5$pair("b5_end_qb", "b5_base"), sc5$pair("b5_base_end", "b5_base"), sc5$pair("b5_nf_qb", "b5_end_qb"), sc5$pair("b5_nf_qb", "b5_base_end")) |>
  filter(bucket %in% c("1", "2-4", "5-8", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)

# --- 6: what is left after the prior: nfelo's raw Elo vs its game-level terms ---------------------------------
# nfelo_live = Elo difference + game terms. hfa_mod is nfelo's whole home-field term (it already contains the
# bye, division, surface and time-zone pieces: fitting both is collinear); home_net_qb_mod is its QB term.
NFm <- read_csv(file.path(PROJ_ROOT, "data", "external", "nfelo", "nfelo_games.csv"), show_col_types = FALSE) |>
  mutate(game_id = str_replace_all(game_id, c("_LAR(?=_|$)" = "_STL", "_LAC(?=_|$)" = "_SD"))) |> select(game_id, nf_qbm = home_net_qb_mod, nf_hfa = hfa_mod)
D <- D |> left_join(NFm, by = "game_id") |> mutate(nf_cur = nf_pre + nf_upd)
stopifnot(!anyNA(D$nf_hfa))
loso0 <- function(X) { pred <- numeric(nrow(D))                         # per bucket, LOSO, no intercept (home carries it)
  for (bk in unique(D$bucket)) for (s in unique(D$season)) { tr <- D$bucket == bk & D$season != s; te <- D$bucket == bk & D$season == s
    M <- \(i) cbind(as.matrix(D[i, X]), home = D$home[i]); cf <- lm.fit(M(tr), D$margin[tr])$coefficients; pred[te] <- M(te)[, X, drop = FALSE] %*% cf[X] }
  pred }
for (v in list(c("elo_raw", "nf_cur"), c("elo_qb", "nf_cur", "nf_qbm"), c("elo_hfa", "nf_cur", "nf_hfa"), c("elo_qb_hfa", "nf_cur", "nf_qbm", "nf_hfa"),
               c("ours_qb", "base", "nf_qbm"), c("ours_hfa", "base", "nf_hfa"), c("nf_hfa_blend", "nf", "nf_hfa"))) D[[v[1]]] <- loso0(v[-1])
M6 <- c("nfelo_live", "elo_raw", "elo_qb", "elo_hfa", "elo_qb_hfa", "base", "ours_qb", "ours_hfa", "nf", "nf_hfa_blend")
cli::cli_h1("nfelo game-level terms, DEV 2009-15")
sc6 <- make_scorer(D, all_label = "1-17")
print(sc6$wide(map_dfr(M6, sc6$summ)), width = 200)
print(bind_rows(sc6$pair("ours_hfa", "base"), sc6$pair("elo_hfa", "elo_raw"), sc6$pair("nf_hfa_blend", "nf")) |>
  filter(bucket %in% c("1", "2-4", "5-8", "13-17", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)

write_parquet(D |> select(game_id, season, week, bucket, margin, home, nf_pre, nf_upd, nfelo_live, spread_line, all_of(M[!M %in% c("nfelo_live", "spread_line")])),
              file.path(PROJ_ROOT, "data", "processed", "market_diagnostic_dev.parquet"))
cli::cli_alert_success("Wrote market_diagnostic_dev.parquet")
