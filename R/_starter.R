# =============================================================================
# _starter.R
# The game's starting QB (user, 2026-12-11): the passer on the team's first
# dropback, skipping trick plays. A first-dropback passer is skipped when he
# is not listed at QB in nflverse players AND took < 25% of the team's
# dropbacks in the game (WR/RB/punter passes: Fitzgerald 2004, Randle El 2009,
# McAfee 2014, … 11 DEV games). The share test keeps real starters whose
# listed position changed later (Terrelle Pryor, listed WR, 10 starts in 2013).
# The rule uses only the game's own plays, like the first-dropback rule.
# Agreement with nflverse's schedule QB, DEV 2001–15: 99.5% before the fix;
# the rest are mostly week-17 starters who played a series and sat.
#
# pick_starters(d): d has game_id, team, play_id, qb (one row per dropback,
# any other columns kept from the starter's row as given); returns one row per
# game_id × team with the starter's row.
# =============================================================================
.QB_LISTED <- arrow::read_parquet(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"),
                                            "data", "external", "nflverse", "players.parquet"), col_select = c("gsis_id", "position")) |>
  dplyr::filter(position == "QB") |> dplyr::pull(gsis_id)
pick_starters <- function(d) {
  d |> dplyr::arrange(game_id, play_id) |> dplyr::group_by(game_id, team) |>
    dplyr::mutate(.share = ave(seq_along(qb), qb, FUN = length) / dplyr::n(),
                  .ok = qb %in% .QB_LISTED | .share >= 0.25) |>
    dplyr::slice(if (any(.ok)) which(.ok)[1] else 1L) |> dplyr::ungroup() |> dplyr::select(-.share, -.ok)
}
