# =============================================================================
# 22_qb_leak_check.R
# Does a holdout-average QB feature carry future information? Adds to the
# per-game QB terms (21_game_metric.R) a flag that is only known after the
# game: "the next holdout game's starter differs from this game's" (or any
# later one). A gain means a QB change revealed in later games (in-game
# injury, benching) predicts this game: averages over the holdout leak it.
# DEV, view A, game-level metric.
# =============================================================================
options(game_metric_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "21_game_metric.R"))
qg <- qb_game_features("A", K)
nxt <- VIEW$A$tgt |> left_join(starters, by = c("season", "game_id", "team")) |>
  left_join(TG |> select(game_id, team, game_num), by = c("game_id", "team")) |>
  arrange(season, team, game_num) |> group_by(season, team) |>
  mutate(next_diff = as.numeric(!is.na(lead(qb)) & lead(qb) != qb),
         later_any = rev(cummax(rev(as.numeric(!is.na(lead(qb)) & lead(qb) != qb))))) |> ungroup() |>
  select(season, game_id, team, next_diff, later_any)
qg <- qg |> left_join(nxt, by = c("season", "game_id", "team")) |> mutate(across(c(next_diff, later_any), \(x) coalesce(x, 0)))
cat("share of team-holdout-games where next game's starter differs:", round(mean(qg$next_diff), 3), "\n")
for (bn in c("plain", "nfelo")) {
  r <- ratings_named(rate(H, BASES[[bn]], "A"))
  base <- loso_games(game_rows(r, "A", gfeat = qg, gcols = c("qbv", "qbc")), c("qbv", "qbc"))
  for (extra in c("next_diff", "later_any")) {
    cols <- c("qbv", "qbc", extra)
    f <- loso_games(game_rows(r, "A", gfeat = qg, gcols = cols), cols)
    a <- score(H, f, "A"); b <- score(H, base, "A"); d <- rowMeans(a$boot) - rowMeans(b$boot)
    cat(bn, extra, ": r", round(mean(a$r), 3), "vs qb_game", round(mean(b$r), 3), " Δ", round(mean(a$r) - mean(b$r), 3),
        "[", round(quantile(d, .025), 3), round(quantile(d, .975), 3), "]  coef", attr(f, "coef")[extra], "\n")
  }
}
