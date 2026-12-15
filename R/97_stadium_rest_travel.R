# =============================================================================
# 97_stadium_rest_travel.R
# User, 2026-12-15, after R/96:
#  1. every stadium's home edge over 2001-15, noisy ones pulled toward 0
#  2. rest as bye / extra few days (mini-bye) / short week, not points per day
#  3. longer travel (cross-country, international), on offense and on defense
#
# 1. Mixed model on all DEV games (rest games out):
#      margin = league home edge (by season) + team-season strength (home - away)
#               + stadium edge + fixed game terms + noise
#    Team-season strengths are effectively fixed effects (a diffuse prior), so an edge
#    comes only from the same team's home vs road results. (With shrunken strengths,
#    lasting good and bad teams leak into their stadiums: NE raw -0.5 came out +1.4.)
#    Stadium edges are random effects; REML estimates how much stadiums truly differ, and each edge is pulled toward 0 by
#      variance / (variance + noise/n), so few games or a noisy record = stronger pull.
#    Unit = team x stadium (Jets and Giants separate). Held-out use: season s gets
#    edges estimated without s, added to the blend at full weight (no extra fitting).
# 2-3. Terms on the blend as in R/96 (ridge, inner/outer LOSO).
#    Offense/defense: game EPA per play (runs and passes), with team-season offense
#    and defense fixed effects, on the traveling side's miles, rest and time zones.
# Output: data/processed/stadium_edges_dev.parquet, stadium_rest_travel_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
G$pre <- stageA(c("p_xepa", "p2_tot", "qbp"))$pred; G <- tibble::as_tibble(as.data.frame(unclass(G)))
LOC <- read.csv(text = "id,lat,lon,tz
ATL00,33.76,-84.40,0\nBAL00,39.28,-76.62,0\nBOS00,42.09,-71.26,0\nBOS99,42.09,-71.26,0\nBRG00,30.41,-91.18,-1\nBUF00,42.77,-78.79,0\nBUF01,43.64,-79.39,0
CAR00,35.23,-80.85,0\nCHI98,41.86,-87.62,-1\nCHI99,40.10,-88.24,-1\nCIN00,39.10,-84.52,0\nCLE00,41.51,-81.70,0\nDAL00,32.75,-97.09,-1\nDAL99,32.84,-96.91,-1
DEN00,39.74,-105.02,-2\nDET00,42.34,-83.05,0\nDET99,42.65,-83.25,0\nGNB00,44.50,-88.06,-1\nHOU00,29.68,-95.41,-1\nIND00,39.76,-86.16,0\nIND99,39.76,-86.16,0
JAX00,30.32,-81.64,0\nKAN00,39.05,-94.48,-1\nLON00,51.56,-0.28,5\nMEX00,19.30,-99.15,-1\nMIA00,25.96,-80.24,0\nMIN00,44.97,-93.26,-1\nMIN98,44.98,-93.22,-1
NAS00,36.17,-86.77,-1\nNOR00,29.95,-90.08,-1\nNYC00,40.81,-74.07,0\nNYC01,40.81,-74.07,0\nOAK00,37.75,-122.20,-3\nPHI00,39.90,-75.17,0\nPHI99,39.90,-75.17,0
PHO00,33.53,-112.26,-2\nPHO99,33.43,-111.93,-2\nPIT00,40.45,-80.02,0\nSAN00,29.42,-98.48,-1\nSDG00,32.78,-117.12,-3\nSEA00,47.60,-122.33,-3\nSEA99,47.65,-122.30,-3
SFO00,37.71,-122.39,-3\nSFO01,37.40,-121.97,-3\nSTL00,38.63,-90.19,-1\nTAM00,27.98,-82.50,0\nWAS00,38.91,-76.86,0")
SCH <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "schedules", "games_all.parquet")) |> as.data.frame() |> unclass() |> as.data.frame() |> as_tibble() |>
  filter(season %in% DEV_SEASONS, game_type == "REG") |>
  transmute(game_id, season, week, ht = home_team, at = away_team, margin = result, stadium_id, stadium, location, month = as.integer(substr(gameday, 6, 7)),
            hr = as.integer(substr(gametime, 1, 2)), roof, temp, home_rest, away_rest, div = div_game)
stopifnot(all(SCH$stadium_id %in% LOC$id))
BASE <- SCH |> filter(location == "Home") |> count(season, team = ht, stadium_id) |> group_by(season, team) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |> select(-n)
BASE$stadium_id[BASE$season == 2005 & BASE$team == "NO"] <- "SAN00"       # Katrina season: based in San Antonio
tzf <- function(id, month) LOC$tz[match(id, LOC$id)] - (id %in% c("PHO00", "PHO99") & month %in% 9:10)   # Arizona has no daylight time
hav <- function(a, b) { p <- pi / 180; i <- match(a, LOC$id); j <- match(b, LOC$id)
  h <- sin((LOC$lat[j] - LOC$lat[i]) * p / 2)^2 + cos(LOC$lat[i] * p) * cos(LOC$lat[j] * p) * sin((LOC$lon[j] - LOC$lon[i]) * p / 2)^2; 2 * 3959 * asin(sqrt(h)) }
bs <- \(s, t) BASE$stadium_id[match(paste(s, t), paste(BASE$season, BASE$team))]
SCH <- SCH |> mutate(hm = as.numeric(location == "Home"), hb = bs(season, ht), ab = bs(season, at),
  mi_h = hav(hb, stadium_id) / 1000, mi_a = hav(ab, stadium_id) / 1000, tz_h = tzf(stadium_id, month) - tzf(hb, month), tz_a = tzf(stadium_id, month) - tzf(ab, month),
  unit = ifelse(hm == 1, paste(ht, stadium_id), NA))
kind <- \(r, w) case_when(w == 1 ~ "normal", r <= 5 ~ "short", r == 6 ~ "six", r <= 8 ~ "normal", r <= 11 ~ "mini", TRUE ~ "bye")
SCH <- SCH |> mutate(kh = kind(home_rest, week), ka = kind(away_rest, week))
indoor <- SCH |> group_by(stadium_id, season) |> summarise(ind = mean(roof %in% c("dome", "closed")) > .5, .groups = "drop")
SCH <- SCH |> left_join(indoor, by = c("stadium_id", "season"))
nt <- function(s, st, m) { o <- SCH |> filter(season != s, roof %in% c("outdoors", "open"), month == m, !is.na(temp)); x <- o$temp[o$stadium_id == st]; if (length(x) >= 3) mean(x) else mean(o$temp) }
ky <- SCH |> filter(!ind, hm == 1) |> distinct(season, stadium_id, month) |> mutate(ntemp = pmap_dbl(list(season, stadium_id, month), nt))
SCH <- SCH |> left_join(ky, by = c("season", "stadium_id", "month")) |> mutate(
  rest = hm * pmax(pmin(home_rest - away_rest, 7), -7) * (week >= 2), bye = (kh == "bye") - (ka == "bye"), mini = (kh == "mini") - (ka == "mini"),
  short = (kh == "short") - (ka == "short"), six = (kh == "six") - (ka == "six"), cold = coalesce((60 - ntemp) / 10, 0), div = hm * div,
  west = as.numeric(hm == 1 & tzf(ab, month) == -3 & tzf(stadium_id, month) >= -1 & hr <= 13 & !(ab %in% c("PHO00", "PHO99"))),
  miles = mi_a - mi_h, long = (mi_a > 2) - (mi_h > 2), east2 = (tz_a >= 2) - (tz_h >= 2), west2 = (tz_a <= -2) - (tz_h <= -2))
SCH <- SCH |> filter(!(game_id %in% REST_GAMES))
cat(sprintf("games %d; trips over 2,000 miles %d; visitor bye %d, home bye %d; mini %d/%d; short %d/%d, one side only %d; London/Mexico %d\n", nrow(SCH), sum(SCH$mi_a > 2),
            sum(SCH$ka == "bye"), sum(SCH$kh == "bye"), sum(SCH$ka == "mini"), sum(SCH$kh == "mini"), sum(SCH$ka == "short"), sum(SCH$kh == "short"), sum(SCH$short != 0), sum(SCH$stadium_id %in% c("LON00", "MEX00"))))

# --- 1. every stadium, shrunk ---------------------------------------------------------------------------------------
mix <- function(D, fx = character(0), unit = "unit") {
  ts <- unique(c(paste(D$season, D$ht), paste(D$season, D$at))); u <- sort(unique(na.omit(D[[unit]]))); n <- nrow(D); q1 <- length(ts); q2 <- length(u); nu_ <- as.vector(table(D[[unit]])[u])
  X <- cbind(model.matrix(~ 0 + factor(season), D) * D$hm, as.matrix(D[, fx])); p <- ncol(X); w <- which(!is.na(D[[unit]]))
  Z <- matrix(0, n, q1 + q2); Z[cbind(1:n, match(paste(D$season, D$ht), ts))] <- 1; Z[cbind(1:n, match(paste(D$season, D$at), ts))] <- -1
  Z[cbind(w, q1 + match(D[[unit]][w], u))] <- 1
  W <- cbind(X, Z); C0 <- crossprod(W); r <- crossprod(W, D$margin); yy <- sum(D$margin^2)
  ev <- function(th, full = FALSE) { g <- exp(th); C <- C0; i1 <- p + 1:q1; i2 <- p + q1 + 1:q2
    diag(C)[i1] <- diag(C)[i1] + 1 / g[1]; diag(C)[i2] <- diag(C)[i2] + 1 / g[2]
    L <- chol(C); b <- backsolve(L, forwardsolve(t(L), r)); s2 <- (yy - sum(b * r)) / (n - p)
    dev <- 2 * sum(log(diag(L))) + q1 * th[1] + q2 * th[2] + (n - p) * log(s2)
    if (!full) return(dev); V <- chol2inv(L) * s2
    list(dev = dev, s2 = s2, sd_team = sqrt(g[1] * s2), sd_stad = sqrt(g[2] * s2), fx = setNames(b[1:p], colnames(X)), fx_se = sqrt(diag(V)[1:p]),
         st = tibble(unit = u, n = nu_, edge = b[i2], se = sqrt(diag(V)[i2]))) }
  DIF <- log(1e3); o <- optimize(\(a) ev(c(DIF, a)), c(log(1e-6), log(.5)), tol = 1e-4); f <- ev(c(DIF, o$minimum), TRUE)
  f$p_stad <- .5 * pchisq(max(0, ev(c(DIF, log(1e-6))) - f$dev), 1, lower.tail = FALSE); f }
SCH$fran <- ifelse(SCH$hm == 1, SCH$ht, NA)
FXT <- c("bye", "west", "cold", "div")
M0 <- mix(SCH); M1 <- mix(SCH, FXT); MF <- mix(SCH, unit = "fran")
cli::cli_h2("How much do home edges truly differ? (REML, 2001-15)")
for (m in list(list("stadium", M0), list("stadium, after bye/west/cold/div", M1), list("franchise (all its stadiums)", MF)))
  cat(sprintf("%-36s true sd %.2f points (p %.3f); game noise sd %.2f\n", m[[1]], m[[2]]$sd_stad, m[[2]]$p_stad, sqrt(m[[2]]$s2)))
raw <- SCH |> filter(hm == 1) |> group_by(season, ht) |> mutate() |> ungroup()
tg <- bind_rows(SCH |> transmute(season, team = ht, unit, m = margin, h = hm), SCH |> transmute(season, team = at, unit = NA, m = -margin, h = 0)) |> group_by(season, team) |>
  summarise(d = (mean(m[h == 1]) - mean(m[h == 0])) / 2, unit = names(which.max(table(unit))), .groups = "drop") |> group_by(season) |> mutate(d = d - mean(d)) |> group_by(unit) |> summarise(raw = mean(d))
NMS <- SCH |> filter(hm == 1) |> arrange(season) |> group_by(unit) |> summarise(stadium = last(stadium), yrs = paste0(min(season), "-", max(season)))
ST <- M0$st |> left_join(M1$st |> select(unit, edge_adj = edge), by = "unit") |> left_join(tg, by = "unit") |> left_join(NMS, by = "unit") |> arrange(-edge)
cli::cli_h2("Every stadium: raw edge and edge after the pull toward 0 (points vs league)")
print(ST |> transmute(unit, stadium, yrs, n, raw = round(raw, 1), edge = round(edge, 2), se = round(se, 2), edge_adj = round(edge_adj, 2)), n = Inf, width = 160)
write_parquet(ST, file.path(PROJ_ROOT, "data", "processed", "stadium_edges_dev.parquet"))
LO <- map(SEAS |> set_names(), \(s) { D <- SCH |> filter(season != s); list(st = mix(D), stx = mix(D, FXT), fr = mix(D, unit = "fran")) })
cat("true stadium sd, leaving each season out:", round(map_dbl(LO, \(x) x$st$sd_stad), 2), "\n")
nu <- match(G$game_id, SCH$game_id); stopifnot(!anyNA(nu))
edge_for <- function(s, w, un) { m <- LO[[as.character(s)]][[w]]$st; coalesce(m$edge[match(SCH[[un]][nu], m$unit)], 0) }   # new stadium: 0

# --- 2-3. terms on the blend -------------------------------------------------------------------------------------------
TV <- c("rest", "bye", "mini", "short", "six", "west", "cold", "div", "miles", "long", "east2", "west2"); for (v in TV) G[[v]] <- as.numeric(SCH[[v]][nu])
xb <- function(K) { h <- K / (K + G$n); cbind(pre = G$pre, pre_h = G$pre * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
KP <- map_dbl(SEAS |> set_names(), \(s) { tr <- G$season != s
  FADE_KS[which.max(map_dbl(FADE_KS, \(K) { X <- xb(K); mean(map_dbl(setdiff(SEAS, s), \(i) { a <- tr & G$season != i; b <- G$season == i
    cor(X[b, ] %*% lm.fit(X[a, ], G$margin[a])$coefficients, G$margin[b]) })) }))] })
XBK <- map(FADE_KS |> set_names(), xb); SDT <- map_dbl(TV |> set_names(), \(v) sd(G[[v]])); XT <- sapply(TV, \(v) G[[v]] / SDT[[v]])
LAM <- c(0, 30, 100, 300, 1000, 3000, 1e4, 1e5)
rfit <- function(X, y, np, lam) { A <- crossprod(X); as.vector(solve(A + diag(c(rep(0, ncol(X) - np), rep(lam, np)), ncol(X)), crossprod(X, y))) }
run <- function(tv, w = NULL) { np <- length(tv); pred <- full <- numeric(nrow(G)); cf <- list(); lm <- c()
  for (s in SEAS) { X <- cbind(XBK[[as.character(KP[[as.character(s)]])]], XT[, tv, drop = FALSE]); k <- colnames(X) != "home"
    e <- if (is.null(w)) 0 * G$home else edge_for(s, w, if (w == "fr") "fran" else "unit"); y <- G$margin - e
    l <- if (np) LAM[which.min(map_dbl(LAM, \(l) mean(map_dbl(setdiff(SEAS, s), \(i) { a <- !(G$season %in% c(s, i)); b <- G$season == i; mean((y[b] - X[b, ] %*% rfit(X[a, ], y[a], np, l))^2) }))))] else 0
    tr <- G$season != s; b <- rfit(X[tr, ], y[tr], np, l); pred[!tr] <- (X[, k] %*% b[k] + e)[!tr]; full[!tr] <- (X %*% b + e)[!tr]; cf[[as.character(s)]] <- setNames(b, colnames(X)); lm <- c(lm, l) }
  list(pred = pred, full = full, cf = do.call(rbind, cf), lam = lm) }
VAR <- list(base = list(character(0)), stad = list(character(0), "st"), fran = list(character(0), "fr"),
  rest_day = list("rest"), bye = list("bye"), bye_mini = list(c("bye", "mini")), miles = list("miles"), long = list("long"), zones = list(c("east2", "west2")), west = list("west"),
  four_day = list(c("rest", "west", "cold", "div")), four_bye = list(c("bye", "west", "cold", "div")), four_bye_miles = list(c("bye", "west", "cold", "div", "miles")),
  four_bye_stad = list(c("bye", "west", "cold", "div"), "stx"))
RS <- map(VAR, \(v) do.call(run, v)); stopifnot(max(abs(RS$base$pred - stageB_smooth(G$pre))) < 1e-6)
stopifnot(max(abs(RS$four_bye$pred - stageB_smooth(G$pre, terms = HOME_TERMS))) < 1e-6)      # the adopted code gives this variant exactly
for (v in names(VAR)) G[[paste0("p_", v)]] <- RS[[v]]$pred
cli::cli_h2("Weights in points per unit (median over folds)")
for (v in names(VAR)) if (length(VAR[[v]][[1]])) { m <- apply(RS[[v]]$cf, 2, median); t <- VAR[[v]][[1]]; cat(sprintf("%-15s home %.2f | %s | lambda %g\n", v, m["home"], paste(t, sprintf("%+.2f", m[t] / SDT[t]), collapse = "  "), median(RS[[v]]$lam))) }
cli::cli_h2("Unpenalized, all seasons: each block on top of the blend (points)")
for (b in list(c("bye", "mini", "six"), "rest", "miles", "long", c("east2", "west2"), c("bye", "mini", "west", "cold", "div", "miles"))) {
  z <- summary(lm(G$margin ~ 0 + XBK[["16"]] + as.matrix(G[, b])))$coefficients; z <- z[-(1:7), , drop = FALSE]
  cat(paste(sprintf("%s %+.2f (se %.2f, t %.1f, n %d)", b, z[, 1], z[, 2], z[, 3], map_int(b, \(v) sum(G[[v]] != 0))), collapse = "; "), "\n") }
# is loud3 (R/96) a home edge, or teams the blend underrates everywhere? add the same teams home or away, then every franchise
L3 <- c("PIT", "GB", "SEA"); G$loud3 <- SCH$hm[nu] * (SCH$ht[nu] %in% L3); G$l3_any <- (SCH$ht[nu] %in% L3) - (SCH$at[nu] %in% L3)
FR <- sapply(setdiff(sort(unique(SCH$ht)), "ATL"), \(t) (SCH$ht[nu] == t) - (SCH$at[nu] == t)); TT <- c("bye", "west", "cold", "div", "loud3")
cli::cli_h2("Are the terms home/road effects, or team quality the blend misses?")
Tm <- as.matrix(G[, TT]); pr2 <- \(lab, X, v) { m <- summary(lm(G$margin ~ 0 + X))$coefficients; rownames(m) <- sub("^X", "", rownames(m)); cat(lab, paste(sprintf("%s %+.2f (se %.2f)", v, m[v, 1], m[v, 2]), collapse = "; "), "\n") }
pr2("as in R/96:           ", cbind(XBK[["16"]], Tm), TT)
pr2("+ those 3 teams anywhere:", cbind(XBK[["16"]], Tm, l3_any = G$l3_any), c(TT, "l3_any"))
pr2("+ every franchise:    ", cbind(XBK[["16"]], Tm, FR), TT)
sc <- make_scorer(G, all_label = "1-17"); pv <- paste0("p_", names(VAR))
cli::cli_h2("Held-out r, 2003-15"); print(sc$wide(bind_rows(map_dfr(pv, sc$summ), sc$summ("spread_line"))), n = Inf, width = 200)
cli::cli_h2("2009-15"); print(sc$wide(bind_rows(map_dfr(pv, \(v) sc$summ(v, nf_seasons, v)), sc$summ("nfelo_live", nf_seasons, "nfelo"))), n = Inf, width = 200)
PR <- bind_rows(map(setdiff(pv, "p_base"), \(v) sc$pair(v, "p_base")), sc$pair("p_four_bye_stad", "p_four_bye"), sc$pair("p_four_bye", "p_four_day"), sc$pair("p_four_bye_miles", "p_four_bye"))
cli::cli_h2("Change in r, weeks 1-17"); print(PR |> filter(bucket == "1-17") |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("Squared error vs the blend (negative = better)")
for (v in names(VAR)[-1]) { d <- tapply((G$margin - RS[[v]]$full)^2 - (G$margin - RS$base$full)^2, G$season, mean); cat(sprintf("%-15s %+.3f (se %.3f), better in %d of 13\n", v, mean(d), sd(d) / sqrt(13), sum(d < 0))) }
write_parquet(PR, file.path(PROJ_ROOT, "data", "processed", "stadium_rest_travel_dev.parquet"))

# --- 3b. offense and defense separately (EPA per play, runs and passes, 2001-15) ---------------------------------------
E <- P |> select(game_id, posteam, home_team, season, epa, pass_attempt, rush_attempt) |> filter(!is.na(epa), pass_attempt == 1 | rush_attempt == 1) |>
  group_by(game_id, season, posteam, home = posteam == home_team) |> summarise(n = n(), y = mean(epa), .groups = "drop") |> inner_join(SCH |> select(-season), by = "game_id") |>
  mutate(off = paste(season, ifelse(home, ht, at)), def = paste(season, ifelse(home, at, ht)), off_home = as.numeric(home) * hm)
sd_ <- \(h, a) list(o = ifelse(E$home, h, a), d = ifelse(E$home, a, h))
for (v in list(c("mi", "mi_h", "mi_a"), c("tzh", "tz_h", "tz_a"))) { z <- sd_(E[[v[2]]], E[[v[3]]]); E[[paste0(v[1], "_o")]] <- z$o; E[[paste0(v[1], "_d")]] <- z$d }
k <- sd_(E$kh, E$ka); for (x in c("bye", "mini", "short")) { E[[paste0(x, "_o")]] <- as.numeric(k$o == x); E[[paste0(x, "_d")]] <- as.numeric(k$d == x) }
E <- E |> mutate(long_o = as.numeric(mi_o > 2), long_d = as.numeric(mi_d > 2), east_o = as.numeric(tzh_o >= 2), east_d = as.numeric(tzh_d >= 2), westw_o = as.numeric(tzh_o <= -2), westw_d = as.numeric(tzh_d <= -2),
  early_o = west * !home, early_d = west * home, abroad = as.numeric(stadium_id %in% c("LON00", "MEX00")))
cat(sprintf("\nruns and passes per team-game: %.1f, so 0.01 EPA per play = %.2f points\n", mean(E$n), mean(E$n) * .01))
cli::cli_h2("EPA per play: _o = on the offense making the trip / with the rest; _d = scored against that defense (positive = defense worse)")
for (b in list(c("mi_o", "mi_d"), c("long_o", "long_d"), c("east_o", "east_d", "westw_o", "westw_d"), c("early_o", "early_d"), c("bye_o", "bye_d", "mini_o", "mini_d", "short_o", "short_d"))) {
  EE <- if (grepl("^(mi|long|east)", b[1])) E |> filter(abroad == 0) else E
  f <- fixest::feols(as.formula(paste("y ~ off_home +", paste(b, collapse = "+"), "| off + def")), EE, weights = ~n, cluster = ~game_id, notes = FALSE); print(round(f$coeftable[, 1:3], 4)) }
f <- fixest::feols(y ~ off_home + abroad | off + def, E, weights = ~n, cluster = ~game_id, notes = FALSE); cat("games abroad (both teams' offenses), games:", sum(E$abroad) / 2, "\n"); print(round(f$coeftable[, 1:3], 4))
ab <- G |> filter(SCH$stadium_id[nu] %in% c("LON00", "MEX00")) |> mutate(r = margin - p_base, dm = miles); cat("abroad: r(extra miles for visitor, our miss):", round(cor(ab$dm, ab$r), 2), "n", nrow(ab), "\n")
