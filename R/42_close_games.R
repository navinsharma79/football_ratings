# =============================================================================
# 42_close_games.R
# #8, close games over blowouts (user, 2026-12-07: one scaling factor, shared
# by offense and defense). Current xEPA already has one shared, fitted
# win-probability column (wp = Σ v·wpb, wpb = nfelo's bell: +0.49 at a coin
# flip, 0 at 25/75%, −0.49 at a certain result). Its fitted weight is
# negative: slightly MORE weight on blowout plays. Test the theory directly.
#
# 1. Information per play by game state (split-half, odd vs even weeks):
#    do lopsided / blowout plays predict a team's later close-game play at the
#    rate equal per-play information implies?
# 2. Variants (offense and defense alike; all keep sack, incd; λ nested):
#      current    fitted wp column (as in xEPA)
#      equal      no wp column: every play counts the same
#      close_x1.2 values × (1 + 0.4·wpb): close plays 1.2×, blowouts 0.8×
#      close_x1.4 values × (1 + 0.8·wpb): 1.4× / 0.6×
#      drop_05    plays with wp < 5% or > 95% get zero weight
#      drop_10    the same at 10% / 90%
#      drop_10q4  the same, 4th quarter only (classic garbage time)
#      buckets    diagnostic: fitted shared weights for lopsided (wp 10–25%,
#                 75–90%) and blowout (< 10%, > 90%) plays vs close
# Output: data/processed/close_games_dev.parquet
# =============================================================================

options(xepa_game_script = FALSE, xepa_blocks = FALSE)                     # built on the 2026-12-08 xEPA (before the game-script decision)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
wpv <- coalesce(P$wp, 0.5)
gs <- case_when(wpv < 0.10 | wpv > 0.90 ~ "blowout", wpv < 0.25 | wpv > 0.75 ~ "lopsided", TRUE ~ "close")
qtr <- coalesce(P$qtr, 1)
okp <- is_scrim & has_pos & !is.na(P$epa)
cat("Share of scrimmage plays: "); print(round(prop.table(table(gs[okp])), 3))

# --- 1. information per play -------------------------------------------------------------------------
rel <- map_dfr(SS, function(s) { i <- H$A[[s]]$rows; i <- i[okp[i]]
  map_dfr(c(offense = "posteam", defense = "defteam"), function(col) {
    g <- function(m) tibble(tm = P[[col]][i], z = gs[i], e = P$epa[i], o = m[i]) |> filter(o) |> group_by(tm, z) |> summarise(n = n(), epa = mean(e), .groups = "drop")
    j <- inner_join(g(odd), g(!odd), by = c("tm", "z"))
    ce <- j |> filter(z == "close") |> select(tm, close_even = epa.y)
    j |> left_join(ce, by = "tm") |> group_by(z) |>
      summarise(n_half = mean((n.x + n.y) / 2), r_self = cor(epa.x, epa.y), r_to_close = cor(epa.x, close_even), .groups = "drop")
  }, .id = "side") |> mutate(season = s) })
info <- rel |> group_by(side, z) |> summarise(across(c(n_half, r_self, r_to_close), mean), .groups = "drop") |>
  group_by(side) |> mutate(rho = { rc <- r_self[z == "close"]; nc <- n_half[z == "close"]; rc / (nc - (nc - 1) * rc) },
                           expected_to_close = sqrt((n_half * rho / (1 + (n_half - 1) * rho)) * r_self[z == "close"])) |> ungroup() |> select(-rho)
cli::cli_h2("1. Does a play's game state change how much it tells you? (odd-week EPA/play by state -> even-week close-game EPA/play)")
print(info |> mutate(across(where(is.double), \(x) round(x, 3))))

# --- 2. variants ----------------------------------------------------------------------------------------
cols_v <- function(S, s, mult = NULL, keep = NULL, wpcol = FALSE, buckets = FALSE) {
  x <- xepa_values(S$rows, s); vo <- x$vo; vd <- x$vd
  if (!is.null(mult)) { vo <- vo * mult; vd <- vd * mult }
  w <- bv$w * if (is.null(keep)) 1 else as.numeric(keep)
  Q <- prep_S(S, w); of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc))
  if (wpcol) m <- cbind(m, wp = of(vo * wpb) + df(vd * wpb))
  if (buckets) { L <- gs == "lopsided"; B <- gs == "blowout"
    m <- cbind(m, lop = of(vo * L) + df(vd * L), blow = of(vo * B) + df(vd * B)) }
  rownames(m) <- S$teams; m
}
VAR <- list(current = list(wpcol = TRUE), equal = list(),
            close_x1.2 = list(mult = 1 + 0.4 * wpb), close_x1.4 = list(mult = 1 + 0.8 * wpb),
            drop_05 = list(keep = wpv >= 0.05 & wpv <= 0.95), drop_10 = list(keep = wpv >= 0.10 & wpv <= 0.90),
            drop_10q4 = list(keep = !(qtr >= 4 & (wpv < 0.10 | wpv > 0.90))), buckets = list(buckets = TRUE))
FV <- imap(VAR, function(a, n) {
  cli::cli_alert_info("building {n}")
  Tn <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) do.call(cols_v, c(list(S = S, s = s), a)))))
  cols <- setdiff(colnames(Tn[[1]]$full), "TOT")
  f <- nested(list(x = Tn), \(v) cols); list(fits = f, r = as_AB(f, list(x = Tn)))
})
stopifnot(abs(mean(score(H, FV$current$r$A, "A")$r) - mean(score(H, XEPA_R$A, "A")$r)) < 1e-6)
res <- bind_rows(imap_dfr(FV[-1], \(f, n) cmp(f$r, FV$current$r, n, "current xEPA (fitted wp)")),
                 cmp(FV$equal$r, rb$nfelo, "equal", "wepa_adj"))
cli::cli_h1("#8 close games vs blowouts, DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
ps <- \(x) score(H, x, "A")$r
cat("Seasons beating current:", paste(names(FV)[-1], map_int(FV[-1], \(f) sum(ps(f$r$A) > ps(FV$current$r$A))), collapse = "; "), "(of 15)\n")
w <- map_dfr(FV$current$fits, \(x) as_tibble(as.list(x$b)))
cat(sprintf("Current fitted wp factor, as a multiplier on a play: offense close %.2f / blowout %.2f; defense close %.2f / blowout %.2f (wpb = +0.49 / -0.49; median over folds)\n",
            median(1 + 0.49 * w$wp / w$OFF), median(1 - 0.49 * w$wp / w$OFF), median(1 + 0.49 * w$wp / w$DEF), median(1 - 0.49 * w$wp / w$DEF)))
wb <- map_dfr(FV$buckets$fits, \(x) as_tibble(as.list(x$b)))
q <- \(x) sprintf("%.2f [%.2f, %.2f]", median(x), min(x), max(x))
cat(sprintf("Buckets (weight vs a close-game play, median [min, max] over folds): offense lopsided %s, blowout %s | defense lopsided %s, blowout %s\n",
            q((wb$OFF + wb$lop) / wb$OFF), q((wb$OFF + wb$blow) / wb$OFF), q((wb$DEF + wb$lop) / wb$DEF), q((wb$DEF + wb$blow) / wb$DEF)))
cat(sprintf("Defense / offense weight (#9), current: median %.2f [%.2f, %.2f]\n", median(w$DEF / w$OFF), min(w$DEF / w$OFF), max(w$DEF / w$OFF)))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "close_games_dev.parquet"))
cli::cli_alert_success("Wrote close_games_dev.parquet")
