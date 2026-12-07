# =============================================================================
# 31_wepa_ablation.R
# Which of nfelo's wEPA factors carry its edge over plain EPA? (DEV, game
# level, future margin; every variant through our opponent-adjustment solve.)
#
#   drop one  full wEPA with one factor's weight set to 0, vs full wEPA (0.422)
#   add one   plain EPA with only that factor (cap off), vs plain EPA (0.404)
#   bundles   offense factors only, defense factors only, cap only
# Factors (_wepa.R, nfelo "best_guesses_all_time"; multiplier = 1 + weight):
#   offense  qb_rush 1.15, n2d_rush 1.30 (failed 2nd-down runs, between the
#            20s), inc_depth −0.69, nonsack_fum −0.60, int −0.15, goalline −1.00,
#            wp_scale −0.55 (close games up, blowouts down)
#   defense  d_qb_rush 1.17, d_n2d_rush 1.49, d_inc_depth −1.00, d_sack_fum
#            −0.90, d_int −0.75, d_fg −0.85, d_third_pos −0.45 (3rd-down plays
#            the defense allows that gain EPA), d_adj −0.20 (all defense × 0.8)
#   cap      play value clipped at ±10
# Output: data/processed/wepa_ablation_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_harness.R"))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")
H <- harness_load()
P <- H$P
ratings_named <- function(rl) map(rl, \(x) setNames(x$rating, x$teams))

base_pbp <- P |> select(all_of(WEPA_PBP_COLS))
wepa_vals <- function(W = WEPA_W, cap = WEPA_CAP) {
  f <- add_wepa_factors(base_pbp, W)
  off <- P$epa * Reduce(`*`, f[paste0("f_", WEPA_OFF_FEATURES)])
  def <- P$epa * Reduce(`*`, f[paste0("g_", WEPA_DEF_FEATURES)])
  list(v_off = pmin(pmax(off, -cap), cap), v_def = pmin(pmax(def, -cap), cap))
}
rate2 <- function(h) map(c(A = "A", B = "B"), \(v) ratings_named(rate(H, h, v)))
zero <- WEPA_W; zero[] <- 0
OFFW <- c("qb_rush", "n2d_rush", "inc_depth", "nonsack_fum", "int", "goalline", "wp_scale")
DEFW <- c("d_qb_rush", "d_n2d_rush", "d_inc_depth", "d_sack_fum", "d_int", "d_fg", "d_third_pos", "d_adj")
stopifnot(setequal(c(OFFW, DEFW), names(WEPA_W)))

full <- rate2(wepa_vals()); plain <- rate2(list(v_off = P$epa, v_def = P$epa))
cmp <- function(x, ref, what, factor) compare(H, x$A, x$B, ref$A, ref$B) |> mutate(what, factor, .before = 1)

res <- list()
for (w in names(WEPA_W)) {
  Wd <- WEPA_W; Wd[[w]] <- 0
  res[[paste("drop", w)]] <- cmp(rate2(wepa_vals(Wd)), full, "drop one (vs full wEPA)", w)
  Wa <- zero; Wa[[w]] <- WEPA_W[[w]]
  res[[paste("add", w)]] <- cmp(rate2(wepa_vals(Wa, cap = Inf)), plain, "add one (vs plain)", w)
  cli::cli_alert_info("{w} done")
}
res$drop_cap <- cmp(rate2(wepa_vals(cap = Inf)), full, "drop one (vs full wEPA)", "cap")
res$add_cap <- cmp(rate2(wepa_vals(zero)), plain, "add one (vs plain)", "cap")
Wo <- zero; Wo[OFFW] <- WEPA_W[OFFW]; Wd <- zero; Wd[DEFW] <- WEPA_W[DEFW]
res$off <- cmp(rate2(wepa_vals(Wo)), plain, "bundle (vs plain)", "offense factors + cap")
res$def <- cmp(rate2(wepa_vals(Wd)), plain, "bundle (vs plain)", "defense factors + cap")
res$full <- cmp(full, plain, "bundle (vs plain)", "full wEPA")
res <- bind_rows(res)

cli::cli_h1("wEPA ablation, DEV game-level, future margin (opponent-adjusted throughout)")
print(res |> select(what, factor, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, dB) |>
        mutate(across(where(is.double), \(x) round(x, 4))) |> arrange(what, dA), n = Inf, width = 200)
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "wepa_ablation_dev.parquet"))
cli::cli_alert_success("Wrote wepa_ablation_dev.parquet")
