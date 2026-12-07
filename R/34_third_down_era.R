# =============================================================================
# 34_third_down_era.R
# Why does third-down option (c) gain in 2001–08 and lose in 2009–15?
#   1. noise: per-season Δr of (c) vs (a) no third-down handling and vs the
#      fitted split; a break between eras or scattered seasons?
#   2. repeatability: third-down skill beyond early downs (c, σu, B) by era,
#      and split-half reliability (odd vs even weeks) of third-down conversion
#      over expected, by era and side
#   3. what a third down is worth: 4th-down go rate, 3rd-down conversion rate,
#      and the convert-vs-fail EPA gap by era
#   4. (c) with constants from same-era seasons only (still excluding the
#      season being rated)
# Diagnostic; sources 33_third_down.R (which reruns its comparison).
# Output: data/processed/third_down_era_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "33_third_down.R"))
era <- \(s) if (as.integer(s) <= 2008) "2001-08" else "2009-15"
era_v <- ifelse(seas <= 2008, "2001-08", "2009-15")               # per play

# --- 1. per-season gains -------------------------------------------------------------------------
ps <- function(x) score(H, x, "A")$r
per <- tibble(season = SS, era = map_chr(SS, era),
              r_c = ps(fitd$c$r$A), r_a = ps(fitd$nosplit$r$A), r_split = ps(fitd$split$r$A), r_plain = ps(rb$plain$A)) |>
  mutate(c_vs_a = r_c - r_a, c_vs_split = r_c - r_split, c_vs_plain = r_c - r_plain)
cli::cli_h2("1. Per-season r and gains of (c)")
print(per |> mutate(across(where(is.double), \(x) round(x, 3))), n = Inf)
print(per |> group_by(era) |> summarise(across(c(c_vs_a, c_vs_split, c_vs_plain), list(mean = mean, n_pos = \(x) sum(x > 0))), n = n()) |>
        mutate(across(where(is.double), \(x) round(x, 4))))
# era difference with a season-level permutation test
perm_p <- function(x, g) { obs <- diff(tapply(x, g, mean)); sims <- replicate(10000, diff(tapply(x, sample(g), mean))); mean(abs(sims) >= abs(obs)) }
cat(sprintf("Era difference in (c) − (a): %.4f, permutation p = %.3f (seasons as units)\n",
            diff(tapply(per$c_vs_a, per$era, mean)), perm_p(per$c_vs_a, per$era)))

# --- 2. repeatability by era -----------------------------------------------------------------------
td_team <- function(rows, team, s) tibble(tm = team, x = conv[rows] - p_lg[rows]) |> group_by(tm) |> summarise(n = n(), r = mean(x))
rel <- map_dfr(SS, function(s) {
  S <- H$A[[s]]; r3 <- S$rows[td3[S$rows]]; o <- odd[r3]
  map_dfr(c(off = "posteam", def = "defteam"), function(col) {
    a <- td_team(r3[o], P[[col]][r3[o]], s); b <- td_team(r3[!o], P[[col]][r3[!o]], s)
    j <- inner_join(a, b, by = "tm")
    tibble(season = s, side = col, split_half_r = cor(j$r.x, j$r.y))
  })
}) |> mutate(era = map_chr(season, era), side = if_else(side == "posteam", "offense", "defense"))
const_era <- function(eras) {          # c, σu, B pooled within an era (all its seasons)
  k <- which(seas %in% H_SEASONS[map_chr(SS, era) %in% eras] & td3)
  d <- tibble(conv = conv[k], ly = log(ytg[k]), zone = zone[k], se = seas[k], o = P$posteam[k], dt = P$defteam[k])
  d$p <- fitted(glm(conv ~ ns(ly, 3) + zone, binomial, d))
  ke <- which(seas %in% unique(d$se) & early)
  map_dfr(c(offense = "o", defense = "dt"), function(col) {
    tm_e <- if (col == "o") P$posteam[ke] else P$defteam[ke]
    t3 <- d |> group_by(se, tm = .data[[col]]) |> summarise(n = n(), r = mean(conv - p), pv = mean(p * (1 - p)), .groups = "drop")
    te <- tibble(se = seas[ke], tm = tm_e, sc = succ[ke]) |> group_by(se) |> mutate(sc = sc - mean(sc)) |> group_by(se, tm) |> summarise(sre = mean(sc), .groups = "drop")
    x <- t3 |> inner_join(te, by = c("se", "tm")); f <- lm(r ~ 0 + sre, x, weights = n)
    s2u <- max(weighted.mean(residuals(f)^2, x$n) - mean(x$pv / x$n), 1e-6)
    tibble(c = unname(coef(f)), sd_u = sqrt(s2u), B_full_season = s2u / (s2u + mean(x$pv) / median(x$n)))
  }, .id = "side")
}
cli::cli_h2("2. Repeatability of third-down skill, by era")
print(bind_rows(const_era("2001-08") |> mutate(era = "2001-08"), const_era("2009-15") |> mutate(era = "2009-15")) |>
        mutate(across(where(is.double), \(x) round(x, 3))))
print(rel |> group_by(era, side) |> summarise(split_half_r = round(mean(split_half_r), 3), .groups = "drop"))

# --- 3. what a third down is worth, by era -----------------------------------------------------------
e_of <- era_v
fourth <- dn == 4 & coalesce(P$yardline_100, 99) < 100
worth <- tibble(era = e_of, td3, conv, ybin, zone, e = P$epa, fourth, go = fourth & is_scrim, kick = fourth & pt %in% c("punt", "field_goal"))
cli::cli_h2("3. Third-down value by era")
print(worth |> group_by(era) |> summarise(conv_rate_3rd = mean(conv[td3]), go_rate_4th = sum(go) / sum(go | kick),
                                          gap_3rd = mean(e[td3 & conv]) - mean(e[td3 & !conv]), fail_epa_3rd = mean(e[td3 & !conv]),
                                          n_3rd = sum(td3)) |> mutate(across(where(is.double), \(x) round(x, 3))))
print(worth |> filter(td3) |> group_by(era, ybin) |> summarise(gap = mean(e[conv]) - mean(e[!conv]), conv = mean(conv), .groups = "drop") |>
        pivot_wider(names_from = era, values_from = c(gap, conv)) |> mutate(across(where(is.double), \(x) round(x, 2))))

# --- 4. (c) with same-era constants ----------------------------------------------------------------
# rebuild p_lg, delta and TDC from other seasons in the same era, then refit
for (s in SS) {
  k <- which(seas != as.integer(s) & era_v == era(s) & td3)
  i <- which(seas == as.integer(s) & td3)
  d <- tibble(conv = conv[k], ly = log(ytg[k]), zone = zone[k], ybin = ybin[k], e = P$epa[k], se = seas[k], o = P$posteam[k], dt = P$defteam[k])
  m <- glm(conv ~ ns(ly, 3) + zone, binomial, d); d$p <- fitted(m)
  p_lg[i] <- predict(m, tibble(ly = log(ytg[i]), zone = zone[i]), type = "response")
  cell <- d |> group_by(ybin, zone) |> summarise(nc = sum(conv), nf = sum(!conv), dl = mean(e[conv]) - mean(e[!conv]), .groups = "drop") |>
    left_join(d |> group_by(ybin) |> summarise(dm = mean(e[conv]) - mean(e[!conv])), by = "ybin") |> mutate(dl = if_else(nc < 30 | nf < 30, dm, dl))
  delta[i] <- cell$dl[match(paste(ybin[i], zone[i]), paste(cell$ybin, cell$zone))]
  ke <- which(seas != as.integer(s) & era_v == era(s) & early)
  side <- function(team_k, team_e) {
    t3 <- d |> mutate(tm = team_k) |> group_by(se, tm) |> summarise(n = n(), r = mean(conv - p), pv = mean(p * (1 - p)), .groups = "drop")
    te <- tibble(se = seas[ke], tm = team_e, sc = succ[ke]) |> group_by(se) |> mutate(sc = sc - mean(sc)) |> group_by(se, tm) |> summarise(sre = mean(sc), .groups = "drop")
    x <- t3 |> inner_join(te, by = c("se", "tm")); f <- lm(r ~ 0 + sre, x, weights = n)
    list(c = unname(coef(f)), s2u = max(weighted.mean(residuals(f)^2, x$n) - mean(x$pv / x$n), 1e-6), n_med = median(x$n), pv = mean(x$pv))
  }
  TDC[[s]] <- list(off = side(d$o, P$posteam[ke]), def = side(d$dt, P$defteam[ke]))
}
stopifnot(!anyNA(delta[td3]))
T_ce <- build_td(TRUE, FALSE)
f_ce <- nested(list(x = T_ce), \(v) COLS$c); r_ce <- as_AB(f_ce, list(x = T_ce))
res4 <- bind_rows(cmp(r_ce, fitd$c$r, "c, same-era constants", "c, all-DEV constants"),
                  cmp(r_ce, fitd$nosplit$r, "c, same-era constants", "no 3rd-down handling (a)"),
                  cmp(r_ce, rb$plain, "c, same-era constants", "plain"))
cli::cli_h2("4. (c) with same-era constants")
print(res4 |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
per$r_c_era <- ps(r_ce$A)
print(per |> mutate(ce_vs_a = r_c_era - r_a) |> group_by(era) |> summarise(ce_vs_a = round(mean(ce_vs_a), 4), n_pos = sum(ce_vs_a > 0)))
write_parquet(per, file.path(PROJ_ROOT, "data", "processed", "third_down_era_dev.parquet"))
cli::cli_alert_success("Wrote third_down_era_dev.parquet")
