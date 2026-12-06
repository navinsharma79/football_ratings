# =============================================================================
# 16_hyp_nested.R
# Idea-level screen with the parameter choice priced in.
#
# The play-level registry has ~685 variants of ~75 ideas (grids over k, masks
# on off/def, value vs weight). Testing each variant separately makes BH need
# z > 3.6. Here each idea is one test:
#   for each held-out season s: pick the idea's variant with the best mean r on
#   view A over the other 14 seasons; use that variant's rating for season s.
# The assembled ratings (and the same choices applied on view B) are compared
# with the base like any hypothesis. Team-level tests (14_hyp_team.R) are
# already one idea each with LOSO-fit coefficients and join the BH pool.
#
# Screen: BH q < 0.10 over all ideas on a base (p from bootstrap SE), Δ > 0 in
# both DEV halves, Δ > 0 on view B.
#
# Metric: harness H_METRIC (game-level by default; H_METRIC=team reproduces the
# original run, which also pools the team-level tests).
# Output: data/processed/hyp_nested_results[_game].parquet, console summary
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_harness.R"))
source(file.path(PROJ_ROOT, "R", "_hyp_play.R"))

H <- harness_load()
X <- hyp_features(H$P)
BASES <- list(plain = list(v_off = H$P$epa, v_def = H$P$epa), nfelo = nfelo_values(H$P))
H$P <- H$P |> select(season, game_id, posteam, defteam, inA, inB)
gc(verbose = FALSE)

idea_of <- function(id) {
  if (startsWith(id, "mask_")) return(sub("_(v|w|off|def)[-0-9.]+$", "", id))
  sub("_[a-z]*-?[0-9.]+(_-?[0-9.]+)?$", "", id)
}
ideas <- split(names(HYP), map_chr(names(HYP), idea_of))
cli::cli_alert_info("{length(HYP)} variants → {length(ideas)} ideas")

ratings_h <- function(h, view, seasons) {
  if (!is.null(h$custom)) return(h$custom(H, view, seasons))
  ratings_of(rate(H, h, view, seasons, def_scale = h$def_scale %||% 1))
}
season_r <- function(rl, view) map2_dbl(rl, H[[view]][names(rl)], \(x, S)
  if (H_METRIC == "game") cor(game_diff(x, S), S$g$margin) else cor(x[S$ok], S$y[S$ok]))

res <- list()
for (bn in names(BASES)) {
  b <- BASES[[bn]]
  ref <- list(A = ratings_of(rate(H, b, "A")), B = ratings_of(rate(H, b, "B")))
  for (iname in names(ideas)) {
    vars <- ideas[[iname]]
    ss <- as.character(HYP[[vars[1]]]$seasons)
    RA <- list(); RB <- list(); rmat <- NULL
    for (v in vars) {
      h <- HYP[[v]]$fn(X, b)
      RA[[v]] <- ratings_h(h, "A", HYP[[v]]$seasons)
      RB[[v]] <- ratings_h(h, "B", HYP[[v]]$seasons)
      rmat <- rbind(rmat, season_r(RA[[v]], "A"))
    }
    rownames(rmat) <- vars
    pick <- map_chr(ss, \(s) vars[which.max(rowMeans(rmat[, setdiff(ss, s), drop = FALSE]))])
    names(pick) <- ss
    nA <- map(ss, \(s) RA[[pick[[s]]]][[s]]) |> set_names(ss)
    nB <- map(ss, \(s) RB[[pick[[s]]]][[s]]) |> set_names(ss)
    res[[paste(bn, iname)]] <- compare(H, nA, nB, ref$A[ss], ref$B[ss]) |>
      mutate(idea = iname, base = bn, n_variants = length(vars),
             modal_pick = names(which.max(table(pick))), pick_share = max(table(pick)) / length(pick),
             family = HYP[[vars[1]]]$family, source = HYP[[vars[1]]]$source, .before = 1)
  }
  cli::cli_alert_info("base {bn} done")
}
play <- bind_rows(res)

# team-level tests were scored under the team metric; under the game metric the
# team-level add-ons are in 21_game_metric.R instead
team <- if (H_METRIC == "game") NULL else read_parquet(file.path(PROJ_ROOT, "data", "processed", "hyp_team_results.parquet")) |>
  transmute(idea = id, base, n_variants = 1L, modal_pick = coefs, pick_share = 1, family = "team feature",
            source = NA_character_, n_seasons, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB)
all <- bind_rows(play, team) |>
  group_by(base) |>
  mutate(se = (dA_hi - dA_lo) / 3.92, p_z = pnorm(-dA / se), q = p.adjust(p_z, "BH")) |>
  ungroup() |>
  mutate(survives = q < 0.10 & dA_h1 > 0 & dA_h2 > 0 & dB > 0)

write_parquet(all, file.path(PROJ_ROOT, "data", "processed",
                             if (H_METRIC == "game") "hyp_nested_results_game.parquet" else "hyp_nested_results.parquet"))
cat(sprintf("\n%d idea-level tests per base\n", n_distinct(all$idea)))
print(all |> count(base, survives))
show <- function(d) print(d |> select(idea, base, n_variants, modal_pick, pick_share, rA, dA, dA_lo, dA_hi, q, dA_h1, dA_h2, dB) |>
                            mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 250)
cat("\n== Survivors ==\n"); show(all |> filter(survives) |> arrange(base, desc(dA)))
cat("\n== Top 20 per base by Δ ==\n"); show(all |> group_by(base) |> slice_max(dA, n = 20) |> ungroup())
