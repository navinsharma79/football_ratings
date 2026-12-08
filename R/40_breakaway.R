# =============================================================================
# 40_breakaway.R
# Breakaway luck (user #14, 2026-12-07): "How much better is a 90-yard TD than
# a 70-yard one? It's luck that the breakaway started at a specific yard
# line." A long play's EPA depends on where it started and whether the runner
# was caught from behind. The skill is breaking the long play; how long it
# ends up being and whether it finishes in the end zone may be largely luck.
#
# Breakaway = scrimmage run or pass (not a turnover) gaining ≥ 20 yards.
# 1. Repeatability (split-half, odd vs even weeks, within season; per side):
#    breakaway rate (per scrimmage play) vs EPA per breakaway; and for the
#    long TDs, start position.
# 2. Variants on top of the current xEPA (v3 + third-down c, fitted
#    columns), offense and defense treated the same (user #8); targets from
#    the other DEV seasons, by run / pass:
#      td_start   offensive TDs of ≥ 40 yards: EPA → mean EPA of such TDs
#                 (removes start-position luck only)
#      bk_full    every breakaway: EPA → mean EPA of breakaways (credits the
#                 breakaway, not its length or finish)
#      bk_half    halfway between
#      bk_len     every breakaway: EPA → EPA of the same play had it gained
#                 exactly 20 yards (EP lookup), plus the league-mean extra
#                 EPA of breakaways (length credited at the league average)
# Diagnostic and candidate; nothing enters xEPA without a theory discussion.
# Output: data/processed/breakaway_dev.parquet
# =============================================================================

options(rz_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "39_red_zone.R"))

bk <- is_scrim & !f_lost & !f_int & yg >= 20 & has_pos
ltd <- bk & z(P$touchdown) & yg >= 40
kind <- if_else(f_pa | f_sack, "pass", "run")
cli::cli_alert_info("Breakaways in DEV: {sum(bk)} ({round(100 * sum(bk) / sum(is_scrim), 1)}% of scrimmage plays), mean EPA {round(mean(P$epa[bk]), 2)}; long TDs {sum(ltd)}, mean EPA {round(mean(P$epa[ltd]), 2)}")

# --- 1. repeatability ------------------------------------------------------------------------------------
rep1 <- map_dfr(SS, function(s) { S <- H$A[[s]]; i <- S$rows
  map_dfr(c(offense = "posteam", defense = "defteam"), function(col) {
    f <- function(mask) { sc <- i[is_scrim[i] & mask[i]]; b <- sc[bk[sc]]
      a <- tibble(tm = P[[col]][sc], b = bk[sc]) |> group_by(tm) |> summarise(rate = mean(b))
      e <- tibble(tm = P[[col]][b], e = P$epa[b], y = P$yardline_100[b]) |> group_by(tm) |> summarise(epa_bk = mean(e), start = mean(y))
      left_join(a, e, by = "tm") }
    j <- inner_join(f(odd), f(!odd), by = "tm")
    tibble(season = s, side = col, rate = cor(j$rate.x, j$rate.y), epa_per_bk = cor(j$epa_bk.x, j$epa_bk.y, use = "complete"),
           start_yardline = cor(j$start.x, j$start.y, use = "complete")) }, .id = "side_name") })
cli::cli_h2("1. Split-half repeatability (odd vs even weeks), mean over seasons")
print(rep1 |> group_by(side_name) |> summarise(across(c(rate, epa_per_bk, start_yardline), \(x) round(mean(x), 3))))

# --- 2. variants ---------------------------------------------------------------------------------------
y20 <- pmax(P$yardline_100 - 20, 1)
ep20 <- ifelse(y20 <= 0, 7, ep_at(y20))                    # EP at 1st & 10 after a 20-yard gain
dv_of <- function(mask, how) {
  cache <- list()
  function(s) {
    if (!is.null(cache[[s]])) return(cache[[s]])
    k <- which(seas != as.integer(s) & mask); i <- which(seas == as.integer(s) & mask)
    tg <- tapply(bv$vo[k], kind[k], mean)
    d <- numeric(nrow(P))
    d[i] <- switch(how,
      full = tg[kind[i]] - bv$vo[i],
      half = 0.5 * (tg[kind[i]] - bv$vo[i]),
      len  = { ex <- tapply(bv$vo[k] - (ep20[k] - P$ep[k]), kind[k], mean)       # league-mean EPA beyond a 20-yard gain
               (ep20[i] - P$ep[i]) + ex[kind[i]] - bv$vo[i] })
    cache[[s]] <<- d
    d
  }
}
V <- list(td_start = dv_of(ltd, "full"), bk_full = dv_of(bk, "full"), bk_half = dv_of(bk, "half"), bk_len = dv_of(bk, "len"))
base_r <- fit_x(build_x(FALSE, TRUE), TRUE)$r
FV <- map(V, \(f) fit_x(build_x(FALSE, TRUE, f), TRUE)$r)
res <- bind_rows(imap_dfr(FV, \(r, n) cmp(r, base_r, n, "current xEPA")),
                 imap_dfr(FV, \(r, n) cmp(r, rb$nfelo, n, "wepa_adj")))
cli::cli_h1("Breakaway luck, DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
ps <- \(x) score(H, x, "A")$r
cat("Seasons beating current xEPA:", paste(names(FV), map_int(FV, \(r) sum(ps(r$A) > ps(base_r$A))), sep = " ", collapse = "; "), "(of 15)\n")
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "breakaway_dev.parquet"))
cli::cli_alert_success("Wrote breakaway_dev.parquet")
