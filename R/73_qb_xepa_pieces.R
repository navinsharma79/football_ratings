# =============================================================================
# 73_qb_xepa_pieces.R
# Which xEPA play-value pieces carry team context at the QB level? (user,
# 2026-12-11; follow-up to R/72). Diagnostic only; nothing adopted.
#
# R/72: full QB xEPA is the steadiest QB measure within a season (split-half
# 0.546) but EPA with only the expected-INT replacement carries best across
# seasons (0.518 vs 0.498), and the play-value pieces without the INT change
# lose stability across seasons (−0.027). Here each piece is added on its own
# to the R/72 winner across seasons, ri_adj (raw EPA, opponent-adjusted with
# the plain FE, expected INTs):
#   +fum     fumble recovery luck removed by type (bv$vo − epa off INT plays)
#   +third   third-down conversion luck, regressed to the team's early-down
#            success (third_adj, per team, on the half's own plays)
#   +ten     inside-10 goal-to-go on the 1st & 10 scale (league constants)
#   +gs      game script: the game state's within-team effect added back
#   +oppx    ri_adj with the opponent coefficient from the xEPA defense FE
#            instead of the plain FE
#   all      every piece (= R/72 xi_adj up to blocked kicks; checked)
# and each piece is dropped on its own from all. Same halves (odd/even weeks,
# each half on its own plays), filters and weights as R/72.
# DEV 2001–2015 only.
# Output: data/processed/qb_xepa_pieces_dev.parquet
# =============================================================================

options(weekly_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "35_weekly_harness.R"))
qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)
PIECES <- c("fum", "third", "ten", "gs")

qb_means <- function(S, s, part) {
  sc <- as.character(s); r <- S$rows
  xv <- xepa_values(r, sc)
  shift <- int_model_vd(bv$vd, bv$vo, r, sc, idelta, history = TRUE) - bv$vd
  pc <- list(fum = ifelse(f_int, 0, bv$vo - P$epa), third = third_adj(r, sc)$off, ten = TEN_SHIFT[[sc]], gs = GS_SHIFT[[sc]]$vo)
  defp <- setNames(fe(S, P$epa)$def, S$teams); defx <- setNames(fe(S, xv$vd)$def, S$teams)
  d <- tibble(i = r, qb = qbid[r], dt = P$defteam[r]) |> filter(!is.na(qb), !is.na(P$epa[i])) |>
    mutate(raw_adj = P$epa[i] - defp[dt],
           ri = ifelse(f_int[i], bv$vd[i] - defp[dt], raw_adj) + shift[i],           # expected INTs
           xi = xv$vo[i] - defx[dt] + shift[i])                                       # R/72 xi_adj
  for (p in PIECES) d[[paste0("+", p)]] <- d$ri + pc[[p]][d$i]
  d$`+oppx` <- d$ri + defp[d$dt] - defx[d$dt]
  d$all <- d$ri + Reduce(`+`, map(PIECES, \(p) pc[[p]][d$i])) + defp[d$dt] - defx[d$dt]
  for (p in PIECES) d[[paste0("all-", p)]] <- d$all - pc[[p]][d$i]
  d$`all-oppx` <- d$all + defx[d$dt] - defp[d$dt]
  M <- setdiff(names(d), c("i", "qb", "dt"))
  d |> group_by(qb) |> summarise(n = n(), across(all_of(M), mean), .groups = "drop") |> mutate(season = s, part = part)
}
Q <- map_dfr(SS, function(sc) { s <- as.integer(sc); S <- week_S(s, 99); o <- odd[S$rows]
  bind_rows(qb_means(S, s, "full"), qb_means(sub_S(S, o), s, "odd"), qb_means(sub_S(S, !o), s, "even")) })
stopifnot(max(Q$season) <= 2015)
MEAS <- c("raw_adj", "ri", paste0("+", c(PIECES, "oppx")), "all", paste0("all-", c(PIECES, "oppx")), "xi")
cat(sprintf("Check: max |all − xi| over QB-season means = %.4f (blocked kicks only)\n", max(abs(Q$all - Q$xi))))

wcor <- function(a, b, w) cov.wt(cbind(a, b), wt = w, cor = TRUE)$cor[1, 2]
H2 <- Q |> filter(part == "odd") |> inner_join(Q |> filter(part == "even"), by = c("qb", "season"), suffix = c("_o", "_e")) |>
  filter(n_o >= 75, n_e >= 75) |> mutate(w = 2 / (1 / n_o + 1 / n_e))
Y <- Q |> filter(part == "full") |> inner_join(Q |> filter(part == "full") |> mutate(season = season - 1), by = c("qb", "season"), suffix = c("_a", "_b")) |>
  filter(n_a >= 150, n_b >= 150) |> mutate(w = 2 / (1 / n_a + 1 / n_b))
stats <- function(H2, Y) map_dfr(MEAS, \(m) tibble(measure = m,
  split_half = wcor(H2[[paste0(m, "_o")]], H2[[paste0(m, "_e")]], H2$w),
  yoy = wcor(Y[[paste0(m, "_a")]], Y[[paste0(m, "_b")]], Y$w),
  yoy_to_ri = wcor(Y[[paste0(m, "_a")]], Y$ri_b, Y$w), yoy_to_raw = wcor(Y[[paste0(m, "_a")]], Y$raw_adj_b, Y$w)))
st <- stats(H2, Y)
set.seed(11)
B <- replicate(1000, { i <- sample(nrow(H2), replace = TRUE); j <- sample(nrow(Y), replace = TRUE); x <- stats(H2[i, ], Y[j, ])
  c(x$split_half - x$split_half[x$measure == "ri"], x$yoy - x$yoy[x$measure == "ri"]) })
k <- length(MEAS)
ci <- function(rows) apply(B[rows, , drop = FALSE], 1, \(v) sprintf("%+.3f [%+.3f, %+.3f]", median(v), quantile(v, .025), quantile(v, .975)))
st <- st |> mutate(d_split_vs_ri = ci(1:k), d_yoy_vs_ri = ci(k + 1:k))
cli::cli_h2("QB measures: {nrow(H2)} QB-seasons split-half, {nrow(Y)} year-over-year pairs")
print(st |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf, width = 220)
write_parquet(Q, file.path(PROJ_ROOT, "data", "processed", "qb_xepa_pieces_dev.parquet"))
