# =============================================================================
# 38_drives_consistency.R
# User questions (2026-12-07): how important are drive-based stats versus
# xEPA, and is consistency predictive ("3 yards every play scores a TD every
# drive even though its EPA/play is lower")? Diagnostic only: nothing enters
# xEPA from here without a theory discussion.
#
# Team-season columns, opponent-adjusted by the same two-way FE (offense vs
# defense, home term), each side, on the harness train games (views A and B):
#   epa_play   plain EPA per scrimmage play (reference)
#   epa_drive  EPA summed over a drive, per drive (drive-level FE)
#   pts_drive  points per drive (TD 7, FG 3, safety −2, opp TD −7; end-of-half
#              drives dropped)
#   plays_dr   plays per drive (ball control / sustained drives)
#   sr         success rate, epa > 0 on scrimmage plays
#   dsr        series success (nflfastR series_success: the series earned a
#              first down or TD; kneel and end-of-half series dropped)
#   sd_epa     sd of play EPA on scrimmage (raw, not opponent-adjusted)
# Tests (game level, future margin, LOSO over seasons):
#   1. each column alone as a team rating (net = offense − defense)
#   2. on top of xEPA (v3 + third-down c): margin ~ ΔxEPA + ΔX + home,
#      X z-scored within season; per side and net
#   3. same season, descriptive: does consistency (sr) explain points per
#      drive beyond EPA/play? (team-seasons, offense, all plays)
# Output: data/processed/drives_consistency_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "33_third_down.R"))

raw <- map_dfr(H_SEASONS, \(s) read_parquet(file.path(PROJ_ROOT, "data", "raw", sprintf("pbp_%d.parquet", s)),
                                            col_select = c("game_id", "play_id", "fixed_drive_result", "series_success", "series_result")))
ix <- match(paste(P$game_id, P$play_id), paste(raw$game_id, raw$play_id))
stopifnot(mean(is.na(ix)) < 0.001)
dres <- raw$fixed_drive_result[ix]; ssucc <- raw$series_success[ix]; sres <- raw$series_result[ix]
pts_of <- c(Touchdown = 7, `Field goal` = 3, Safety = -2, `Opp touchdown` = -7)

has_pos <- !is.na(P$posteam) & !is.na(P$defteam)
dkey <- paste(P$game_id, P$fixed_drive)
skey <- paste(P$game_id, P$fixed_drive, P$series)
first_of <- function(key, ok) { f <- !duplicated(key) & ok; f }   # P is in game/play order
d_first <- first_of(dkey, has_pos & !is.na(P$fixed_drive) & !is.na(dres) & dres != "End of half")
s_first <- first_of(skey, has_pos & !is.na(P$series) & !is.na(ssucc) & !sres %in% c("QB kneel", "End of half"))
# per-drive values placed on the drive's first row
d_epa <- tapply(coalesce(P$epa, 0), dkey, sum)
v_epa_drive <- ifelse(d_first, d_epa[dkey], 0)
v_pts_drive <- ifelse(d_first, coalesce(pts_of[dres], 0), 0)
d_n <- tapply(is_scrim, dkey, sum)
v_plays_dr <- ifelse(d_first, d_n[dkey], 0)
stopifnot(all(P$game_id[which(d_first)] == P$game_id[which(d_first)]))

ones <- rep(1, nrow(P))
cols_for <- function(S) {
  net <- \(Q, v) { f <- fe2(Q, v); setNames(f$off - f$def, S$teams) }
  side <- \(Q, v) { f <- fe2(Q, v); list(off = setNames(f$off, S$teams), def = setNames(-f$def, S$teams)) }   # def: higher = better
  Qs <- prep_S(sub_S(S, is_scrim[S$rows]), ones); Qd <- prep_S(sub_S(S, d_first[S$rows]), ones); Qr <- prep_S(sub_S(S, s_first[S$rows]), ones)
  sdo <- tapply(P$epa[S$rows][is_scrim[S$rows]], factor(P$posteam[S$rows][is_scrim[S$rows]], S$teams), sd)
  sdd <- tapply(P$epa[S$rows][is_scrim[S$rows]], factor(P$defteam[S$rows][is_scrim[S$rows]], S$teams), sd)
  out <- list(epa_play = side(Qs, P$epa), epa_drive = side(Qd, v_epa_drive), pts_drive = side(Qd, v_pts_drive),
              plays_dr = side(Qd, v_plays_dr), sr = side(Qs, as.numeric(succ)), dsr = side(Qr, as.numeric(z(ssucc))),
              sd_epa = list(off = setNames(as.vector(sdo), S$teams), def = setNames(-as.vector(sdd), S$teams)))
  out
}
C <- map(c(A = "A", B = "B"), \(v) map(H[[v]], cols_for))
ftab <- function(v) imap_dfr(C[[v]], \(x, s) {
  tb <- tibble(season = as.integer(s), team = names(x$epa_play$off))
  for (n in names(x)) { tb[[paste0(n, "_off")]] <- x[[n]]$off; tb[[paste0(n, "_def")]] <- x[[n]]$def; tb[[paste0(n, "_net")]] <- x[[n]]$off + x[[n]]$def }
  tb })
FT <- map(c(A = "A", B = "B"), ftab)
MEAS <- c("epa_play", "epa_drive", "pts_drive", "plays_dr", "sr", "dsr", "sd_epa")

# --- 1. alone -------------------------------------------------------------------------------------
xr <- fitd$c$r
alone <- map_dfr(MEAS, function(m) {
  r <- map(c(A = "A", B = "B"), \(v) map(set_names(names(C[[v]])), \(s) { x <- FT[[v]] |> filter(season == as.integer(s)); setNames(x[[paste0(m, "_net")]], x$team) }))
  cmp(r, xr, m, "xEPA")
})
cli::cli_h2("1. Each stat alone as a team rating (net), vs xEPA")
print(alone |> select(xepa, rA, dA, dA_lo, dA_hi, pA, rB, dB) |> rename(stat = xepa) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)

# --- 2. on top of xEPA ------------------------------------------------------------------------------
gp <- function(cols) map(c(A = "A", B = "B"), \(v) loso_games(game_rows(xr[[v]], v, FT[[v]], cols), cols) |> map(game_pred))
ref <- gp(character(0))
SETS <- c(map(set_names(MEAS[-1]), \(m) paste0(m, c("_off", "_def"))),
          list(sr_net = "sr_net", dsr_net = "dsr_net", pts_drive_net = "pts_drive_net", epa_drive_net = "epa_drive_net",
               consistency = c("sr_off", "sr_def", "sd_epa_off", "sd_epa_def"), drives = c("pts_drive_net", "plays_dr_net")))
add <- imap_dfr(SETS, function(cols, n) {
  g <- gp(cols)
  cmp(g, ref, paste("xEPA +", n), "xEPA") |>
    mutate(coefs = paste(names(attr(loso_games(game_rows(xr$A, "A", FT$A, cols), cols), "coef")),
                         attr(loso_games(game_rows(xr$A, "A", FT$A, cols), cols), "coef"), sep = "=", collapse = " "))
})
cli::cli_h2("2. Added to xEPA (game-level LOSO; X z-scored within season)")
print(add |> select(xepa, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, dB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
print(add |> select(xepa, coefs), n = Inf, width = 250)

# --- 3. same season: does consistency explain scoring beyond EPA/play? -------------------------------
cur <- imap_dfr(split(seq_len(nrow(P)), P$season), function(i, s) {
  sc <- i[is_scrim[i] & has_pos[i]]; di <- i[d_first[i]]
  a <- tibble(team = P$posteam[sc], epa = P$epa[sc], sr = succ[sc]) |> group_by(team) |> summarise(epa_play = mean(epa), sr = mean(sr), sd = sd(epa))
  b <- tibble(team = P$posteam[di], pts = v_pts_drive[di], pl = v_plays_dr[di]) |> group_by(team) |> summarise(pts_drive = mean(pts), plays_dr = mean(pl))
  inner_join(a, b, by = "team") |> mutate(season = as.integer(s))
}) |> group_by(season) |> mutate(across(c(epa_play, sr, sd, pts_drive, plays_dr), \(x) (x - mean(x)) / sd(x))) |> ungroup()
cli::cli_h2("3. Same season, offense: points per drive ~ EPA/play + success rate (z-scored within season)")
print(summary(lm(pts_drive ~ epa_play, cur))$r.squared |> round(3))
print(round(coef(summary(lm(pts_drive ~ epa_play + sr, cur))), 3)); print(summary(lm(pts_drive ~ epa_play + sr, cur))$r.squared |> round(3))
print(round(coef(summary(lm(pts_drive ~ epa_play + sr + plays_dr, cur))), 3))
cat(sprintf("cor(sr, epa_play) = %.2f; cor(sd, epa_play) = %.2f; year-over-year: see test 1\n", cor(cur$sr, cur$epa_play), cor(cur$sd, cur$epa_play)))

write_parquet(bind_rows(alone, add |> select(-coefs)), file.path(PROJ_ROOT, "data", "processed", "drives_consistency_dev.parquet"))
cli::cli_alert_success("Wrote drives_consistency_dev.parquet")
