# =============================================================================
# 24_qb_change_defs.R
# Which "QB change" flag, with the chosen per-game QB value (23_qb_game_model.R:
# k 400, current-season history, opponent-adjusted, league dropbacks/game)?
#   primary    starter ≠ the QB with the most train dropbacks (current)
#   prev       starter ≠ previous game's starter
#   new_season starter's first start of the season
# DEV, game-level metric, views A and B; Δ vs primary.
# =============================================================================
src <- readLines(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "23_qb_game_model.R"))
eval(parse(text = src[1:(grep("^feat_cache", src) - 1)]))
prev <- function(v) {
  st <- TG |> select(season, game_id, team, game_num) |> left_join(starters, by = c("season", "game_id", "team")) |>
    arrange(season, team, game_num) |> group_by(season, team) |>
    mutate(prev_qb = lag(qb), n_starts_before = map_int(seq_along(qb), \(i) sum(qb[seq_len(i - 1)] == qb[i], na.rm = TRUE))) |> ungroup()
  st |> transmute(season, game_id, team, qbc_prev = as.numeric(is.na(qb) | is.na(prev_qb) | qb != prev_qb),
                  new_starter = as.numeric(n_starts_before == 0))
}
for (v in c("A", "B")) assign(paste0("f", v), qb_game_feats2(v, 400, TRUE, TRUE, TRUE) |> left_join(prev(v), by = c("season", "game_id", "team")))
cat("share qbc (vs primary)", round(mean(fA$qbc), 3), " qbc_prev", round(mean(fA$qbc_prev), 3), " new_starter (first start this season)", round(mean(fA$new_starter), 3), "\n")
SP <- list(primary = "qbc", prev = "qbc_prev", new_season = "new_starter", prev_new = c("qbc_prev", "new_starter"), primary_prev = c("qbc", "qbc_prev"))
for (bn in names(BASES)) {
  r <- map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, BASES[[bn]], v)))
  fits <- map(SP, \(fl) map(c(A = "A", B = "B"), \(v) loso_games(game_rows(r[[v]], v, gfeat = get(paste0("f", v)), gcols = c("qbv", fl)), c("qbv", fl))))
  for (sn in names(SP)) { cm <- compare(H, fits[[sn]]$A, fits[[sn]]$B, fits$primary$A, fits$primary$B)
    cat(sprintf("%s %-13s rA %.3f  Δ vs primary %+.3f [%+.3f, %+.3f]  h1 %+.3f h2 %+.3f  rB %.3f dB %+.3f  coef %s\n", bn, sn, cm$rA, cm$dA, cm$dA_lo, cm$dA_hi, cm$dA_h1, cm$dA_h2, cm$rB, cm$dB,
                paste(names(attr(fits[[sn]]$A, "coef")), attr(fits[[sn]]$A, "coef"), sep = "=", collapse = " "))) }
}
