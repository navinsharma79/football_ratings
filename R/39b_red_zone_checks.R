# =============================================================================
# 39b_red_zone_checks.R
# Checks behind the red-zone finding (39_red_zone.R): adjustment size,
# split-half repeatability, sanity (B = 1 reproduces no adjustment), offense-
# or defense-only, half strength, and removing all TD luck vs the league rate.
# Diagnostic only; no output files.
# =============================================================================

options(rz_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "39_red_zone.R"))
rz_adj0 <- rz_adj
mk <- function(sides, Bforce = NA, mult = 1) function(rows, s) {
  C <- RZC[[s]]; re <- rows[rz_entry[rows]]; rn <- rows[non_rz[rows]]
  side <- function(tmr, tmn, CC) {
    sro <- tibble(tm = tmn, sc = succ[rn]) |> mutate(sc = sc - mean(sc)) |> group_by(tm) |> summarise(sro = mean(sc))
    t <- tibble(tm = tmr, x = tdt[re] - p_rz[re]) |> group_by(tm) |> summarise(n = n(), r = mean(x)) |>
      left_join(sro, by = "tm") |> mutate(sro = coalesce(sro, 0), B = if (is.na(Bforce)) CC$s2u / (CC$s2u + CC$pv / n) else Bforce,
                                          th = CC$c * sro + B * (r - CC$c * sro))
    -mult * (tdt[re] - (p_rz[re] + t$th[match(tmr, t$tm)])) * d_rz[re]
  }
  ao <- numeric(nrow(P)); ad <- numeric(nrow(P))
  if ("off" %in% sides) ao[re] <- side(P$posteam[re], P$posteam[rn], C$off)
  if ("def" %in% sides) ad[re] <- side(P$defteam[re], P$defteam[rn], C$def)
  list(off = ao, def = ad)
}
none <- fit_x(build_x(FALSE, FALSE), FALSE)$r
V <- list(B1_sanity = mk(c("off", "def"), Bforce = 1), off_only = mk("off"), def_only = mk("def"), half = mk(c("off", "def"), mult = 0.5),
          to_league = mk(c("off", "def"), Bforce = 0))   # B=0 still keeps c*SRo
res <- imap_dfr(V, function(f, n) { rz_adj <<- f; r <- fit_x(build_x(TRUE, FALSE), FALSE)$r; cmp(r, none, n, "rz_none") })
print(res |> select(xepa, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
# simplest form: no skill model at all, just remove (td - p_lg) * delta
rz_adj <<- function(rows, s) { re <- rows[rz_entry[rows]]; a <- numeric(nrow(P)); a[re] <- -(tdt[re] - p_rz[re]) * d_rz[re]; list(off = a, def = a) }
r <- fit_x(build_x(TRUE, FALSE), FALSE)$r
print(cmp(r, none, "remove all TD-over-league luck", "rz_none") |> select(xepa, rA, dA, dA_lo, dA_hi, pA, dB) |> mutate(across(where(is.double), \(x) round(x, 4))))

# --- size and repeatability ---
# 1. size of the adjustment per team-season (points per game), vs spread of the team rating
sz <- map_dfr(SS, function(s) { S <- H$A[[s]]; a <- rz_adj(S$rows, s); i <- S$rows
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct)
  tibble(season = s, team = S$teams, off = as.vector(tapply(a$off[i], factor(P$posteam[i], S$teams), sum) / ng),
         def = as.vector(tapply(a$def[i], factor(P$defteam[i], S$teams), sum) / ng),
         epa = as.vector((tapply(P$epa[i], factor(P$posteam[i], S$teams), sum) - tapply(P$epa[i], factor(P$defteam[i], S$teams), sum)) / ng)) })
cat(sprintf("sd per game: RZ adj off %.2f, def %.2f, net %.2f; net EPA margin %.2f; cor(adj net, EPA net) %.2f\n",
            sd(sz$off), sd(sz$def), sd(sz$off - sz$def), sd(sz$epa), cor(sz$off - sz$def, sz$epa)))
# 2. split-half: raw RZ TD over expected (td - p), odd vs even weeks, and residual after non-RZ SR
sh <- map_dfr(SS, function(s) { S <- H$A[[s]]; i <- S$rows
  f <- function(mask, col) { re <- i[rz_entry[i] & mask[i]]; rn <- i[non_rz[i] & mask[i]]
    a <- tibble(tm = P[[col]][re], x = tdt[re] - p_rz[re]) |> group_by(tm) |> summarise(r = mean(x), n = n())
    b <- tibble(tm = P[[col]][rn], sc = succ[rn]) |> mutate(sc = sc - mean(sc)) |> group_by(tm) |> summarise(sro = mean(sc))
    left_join(a, b, by = "tm") }
  map_dfr(c(off = "posteam", def = "defteam"), function(col) {
    o <- f(odd, col); e <- f(!odd, col); j <- inner_join(o, e, by = "tm")
    cc <- RZC[[s]][[if (col == "posteam") "off" else "def"]]$c
    tibble(season = s, side = col, r_raw = cor(j$r.x, j$r.y), r_resid = cor(j$r.x - cc * j$sro.x, j$r.y - cc * j$sro.y),
           r_odd_rz_even_sr = cor(j$r.x, j$sro.y)) }) })
print(sh |> group_by(side) |> summarise(across(starts_with("r_"), \(x) round(mean(x), 3))))
