# =============================================================================
# 67_qb_prior_v2.R
# QB model, step 1 (backlog item 8, user 2026-12-11): the year-over-year QB
# prior (R/18), revisited. Test only; nothing adopted.
#
# Target: a QB's EPA per dropback in season s relative to the league (y_raw),
# and the same opponent-adjusted (y_adj = dropback EPA − the defense's mean
# dropback EPA allowed that season). QB-seasons with ≥ 50 dropbacks, 2002–15,
# weighted by dropbacks. Every variant is scored by leave-one-season-out
# predictions (coefficients and any tuned constant chosen without season s).
#
# Variants
#   V0 current   R/18 as is: decayed raw EPA/db history minus the league mean
#                of season s (not known before s), DECAY 0.75, KREL 300
#   V1 relative  history measured against each past season's own league mean
#   V2 adjusted  V1 on opponent-adjusted history
#   V3 tuned     V2 with DECAY × KREL picked by inner LOSO
#                (DECAY 0.4–1.0, KREL 100–1000)
#   V4 + extras  V3 plus one more history term at a time, each × reliability:
#                sack rate, INT rate, success rate (EPA > 0), scramble rate,
#                aDOT, and all five together
# Theory for the extras: sacks and scrambles are partly the QB's own style and
# repeat; INTs are partly luck (a high past INT rate may mean EPA/db was
# unluckily low); success rate is a steadier read of the same skill; aDOT is
# style (deep passers are more volatile, not necessarily better).
# Reads pbp_clean for DEV seasons only (≤ 2015).
# Library: options(qb_prior_v2_lib = TRUE) before sourcing gives db, qs, design() etc. only.
# Output: data/processed/qb_prior_v2_dev.parquet (LOSO predictions per variant),
#         data/processed/qb_prior_v3_all_dev.parquet (V3 y_adj prior for every QB-season, as a level)
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
SMAX <- max(DEV_SEASONS)

db <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
  filter(game_type == "REG", season <= !!SMAX, qb_dropback == 1) |>
  select(season, game_id, play_id, team = posteam, defteam, passer_player_id, rusher_player_id, epa, cpoe, sack, interception,
         qb_scramble, air_yards, pass_attempt) |>
  collect() |> filter(!is.na(epa), !is.na(team)) |>
  mutate(qb = coalesce(passer_player_id, rusher_player_id)) |> filter(!is.na(qb))
stopifnot(max(db$season) <= 2015)
dmean <- db |> group_by(season, defteam) |> summarise(dm = mean(epa), .groups = "drop")
db <- db |> left_join(dmean, by = c("season", "defteam")) |>
  mutate(adj = epa - dm, succ = as.numeric(epa > 0), att = pass_attempt == 1 & sack != 1 & !is.na(air_yards))
lgs <- db |> group_by(season) |>
  summarise(lg = mean(epa), lg_sk = mean(sack), lg_int = mean(interception), lg_scr = mean(qb_scramble),
            lg_succ = mean(succ), lg_adot = mean(air_yards[att]), .groups = "drop")

pl <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |>
  transmute(qb = gsis_id, birth = as.Date(birth_date), draft_pick)
qs <- db |> group_by(qb, season) |>
  summarise(n = n(), s_epa = sum(epa), s_adj = sum(adj), cp = mean(cpoe, na.rm = TRUE), n_cp = sum(!is.na(cpoe)),
            sk = sum(sack), int = sum(interception), scr = sum(qb_scramble), succ = sum(succ),
            adot = sum(air_yards[att]), n_att = sum(att), .groups = "drop") |>
  left_join(lgs, by = "season") |>
  mutate(r_epa = s_epa - lg * n, r_sk = sk - lg_sk * n, r_int = int - lg_int * n, r_scr = scr - lg_scr * n,
         r_succ = succ - lg_succ * n, r_adot = adot - lg_adot * n_att) |>
  left_join(pl, by = "qb") |>
  mutate(age = as.numeric(as.Date(sprintf("%d-12-01", season)) - birth) / 365.25, lpick = log(coalesce(as.numeric(draft_pick), 260)))

hist_feats <- function(decay) {                        # decayed history before each season, per QB
  qs |> select(qb, cur = season) |>
    inner_join(qs, by = "qb", relationship = "many-to-many") |> filter(season < cur) |>
    mutate(w = decay^(cur - season - 1)) |>
    group_by(qb, season = cur) |>
    summarise(pn = sum(w * n), pe_lvl = sum(w * s_epa) / pn, pe = sum(w * r_epa) / pn, pa = sum(w * s_adj) / pn,
              pcp = ifelse(sum(w * n_cp) > 0, sum(w * coalesce(cp, 0) * n_cp) / sum(w * n_cp), 0),
              psk = sum(w * r_sk) / pn, pint = sum(w * r_int) / pn, pscr = sum(w * r_scr) / pn,
              psucc = sum(w * r_succ) / pn, padot = ifelse(sum(w * n_att) > 0, sum(w * r_adot) / sum(w * n_att), 0), .groups = "drop")
}
DECAYS <- c(0.4, 0.55, 0.75, 0.9, 1.0); KRELS <- c(100, 200, 300, 500, 1000)
H <- map(set_names(DECAYS), hist_feats)
design <- function(decay, krel, min_n = 50) {
  qs |> filter(season >= 2002, n >= min_n) |> left_join(H[[as.character(decay)]], by = c("qb", "season")) |>
    mutate(rel = coalesce(pn, 0) / (coalesce(pn, 0) + krel),
           x_pe0 = rel * (coalesce(pe_lvl, 0) - lg),     # V0: past level minus this season's league mean
           x_pe = rel * coalesce(pe, 0), x_pa = rel * coalesce(pa, 0), x_rel = rel, x_cp = rel * coalesce(pcp, 0) / 100,
           x_sk = rel * coalesce(psk, 0), x_int = rel * coalesce(pint, 0), x_scr = rel * coalesce(pscr, 0),
           x_succ = rel * coalesce(psucc, 0), x_adot = rel * coalesce(padot, 0) / 10,
           age_c = coalesce(age, 28) - 28, x_age = age_c, x_age2 = age_c^2, x_lpick = lpick, x_rookie = as.numeric(is.na(pn)),
           y_raw = s_epa / n - lg, y_adj = s_adj / n)
}
BASE <- c("x_rel", "x_cp", "x_age", "x_age2", "x_lpick", "x_rookie")
SPECS <- list(V0 = c("x_pe0", BASE), V1 = c("x_pe", BASE), V2 = c("x_pa", BASE))
EXTRAS <- list(sack = "x_sk", int = "x_int", success = "x_succ", scramble = "x_scr", adot = "x_adot",
               all5 = c("x_sk", "x_int", "x_succ", "x_scr", "x_adot"))
SEAS <- 2002:SMAX

wfit <- function(d, X, yv) { m <- lm.wfit(cbind(1, as.matrix(d[, X])), d[[yv]], d$n); m$coefficients }
wpred <- function(d, X, cf) as.vector(cbind(1, as.matrix(d[, X])) %*% cf)
wmse <- function(p, y, w) sum(w * (y - p)^2) / sum(w)
loso <- function(d, X, yv) { p <- numeric(nrow(d))
  for (s in SEAS) { tr <- d$season != s; p[!tr] <- wpred(d[!tr, ], X, wfit(d[tr, ], X, yv)) }; p }
# nested: pick (decay, krel) on the other seasons, then fit and predict season s
nested <- function(X, yv) {
  grid <- expand_grid(decay = DECAYS, krel = KRELS); D <- map2(grid$decay, grid$krel, design)
  ref <- D[[1]] |> select(qb, season); p <- numeric(nrow(ref)); pick <- character(0)
  A <- design(DECAYS[1], KRELS[1], min_n = 1) |> select(qb, season); pa <- numeric(nrow(A))   # every QB-season, for the game model
  for (s in SEAS) {
    inner <- map_dbl(D, function(d) { tr <- d$season != s; dd <- d[tr, ]
      mean(map_dbl(setdiff(SEAS, s), \(i) { a <- dd$season != i; b <- dd$season == i
        wmse(wpred(dd[b, ], X, wfit(dd[a, ], X, yv)), dd[[yv]][b], dd$n[b]) })) })
    j <- which.min(inner); d <- D[[j]]; tr <- d$season != s
    cf <- wfit(d[tr, ], X, yv); p[!tr] <- wpred(d[!tr, ], X, cf); pick <- c(pick, paste(grid$decay[j], grid$krel[j], sep = "/"))
    da <- design(grid$decay[j], grid$krel[j], min_n = 1); ia <- da$season == s; pa[A$season == s] <- wpred(da[ia, ], X, cf)
  }
  list(p = p, pick = table(pick), all = A |> mutate(p = pa))
}

if (!isTRUE(getOption("qb_prior_v2_lib"))) {        # options(qb_prior_v2_lib = TRUE): data and functions only (R/70)
d0 <- design(0.75, 300)
score <- function(p, yv, d = d0, keep = rep(TRUE, nrow(d))) {
  y <- d[[yv]][keep]; w <- d$n[keep]; p <- p[keep]
  tibble(r = cov.wt(cbind(p, y), wt = w, cor = TRUE)$cor[1, 2], mse = wmse(p, y, w), skill = 1 - wmse(p, y, w) / wmse(0, y, w))
}
res <- list(); ALL <- list(); preds <- d0 |> select(qb, season, n, y_raw, y_adj, rookie = x_rookie)
for (yv in c("y_adj", "y_raw")) {
  for (v in names(SPECS)) { p <- loso(d0, SPECS[[v]], yv); preds[[paste(v, yv, sep = "_")]] <- p
    res[[length(res) + 1]] <- score(p, yv) |> mutate(variant = v, target = yv, picks = "0.75/300") }
  nv <- nested(SPECS$V2, yv); preds[[paste("V3", yv, sep = "_")]] <- nv$p; ALL[[yv]] <- nv$all
  res[[length(res) + 1]] <- score(nv$p, yv) |> mutate(variant = "V3 tuned", target = yv, picks = paste(names(nv$pick), nv$pick, sep = "×", collapse = " "))
  for (e in names(EXTRAS)) { ne <- nested(c(SPECS$V2, EXTRAS[[e]]), yv); preds[[paste("V4", e, yv, sep = "_")]] <- ne$p
    res[[length(res) + 1]] <- score(ne$p, yv) |> mutate(variant = paste("V4 +", e), target = yv, picks = paste(names(ne$pick), ne$pick, sep = "×", collapse = " ")) }
}
res <- bind_rows(res)
cli::cli_h2("QB-season EPA/db vs league, 2002–15 (n ≥ 50, weighted by dropbacks), LOSO")
cat(sprintf("QB-seasons %d (with history %d, rookies %d)\n", nrow(d0), sum(d0$x_rookie == 0), sum(d0$x_rookie == 1)))
print(res |> select(target, variant, r, mse, skill, picks) |> mutate(across(c(r, skill), \(x) round(x, 4)), mse = signif(mse, 4)), n = Inf, width = 200)
cli::cli_h2("Veterans only (with history), y_adj")
vet <- d0$x_rookie == 0
print(map_dfr(c("V0_y_adj", "V1_y_adj", "V2_y_adj", "V3_y_adj", grep("^V4_.*_y_adj$", names(preds), value = TRUE)),
              \(v) score(preds[[v]], "y_adj", keep = vet) |> mutate(variant = v)) |> mutate(across(c(r, skill), \(x) round(x, 4)), mse = signif(mse, 4)))
# coefficients of the tuned + extras model, all seasons, modal constants
cf_show <- function(X, yv, decay, krel) { d <- design(decay, krel); round(wfit(d, X, yv), 4) }
cat("V2 coefficients at 0.75/300, y_adj:\n"); print(cf_show(SPECS$V2, "y_adj", 0.75, 300))
cat("V4 all5 coefficients at 0.75/300, y_adj:\n"); print(cf_show(c(SPECS$V2, EXTRAS$all5), "y_adj", 0.75, 300))
write_parquet(preds, file.path(PROJ_ROOT, "data", "processed", "qb_prior_v2_dev.parquet"))
# V3 prior for every QB-season (any dropbacks), as a level: + that season's league mean, like R/18's priors.
# Used by the game-model test (R/69) through options(qb_prior_file).
write_parquet(ALL$y_adj |> left_join(lgs |> select(season, lg), by = "season") |> transmute(qb, season, prior = p + lg),
              file.path(PROJ_ROOT, "data", "processed", "qb_prior_v3_all_dev.parquet"))
}
