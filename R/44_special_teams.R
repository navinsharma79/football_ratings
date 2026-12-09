# =============================================================================
# 44_special_teams.R
# Special-teams luck (user, 2026-12-09). Earlier work (R/26_special_teams.R):
# ST plays belong pooled in the rating; separate ST weights / components and
# a multi-season kicker value add nothing. Here: league-level luck events,
# like the fumble and pick-six adjustments, each a value shift on the play
# (offense value vo and defense value vd), constants from the other seasons.
#   ret_td   a punt or kick returned for a TD is valued as a long return that
#            did not score: league mean EPA of non-TD returns of ≥ 40 yards
#            of that kick type (keeps return skill, drops the finish)
#   blocks   a blocked punt / FG / XP is valued as the league-average result
#            of that kick unblocked: punts by 10-yard field-position bucket,
#            FGs by distance bucket, XPs overall (user #4: blocks are fluky)
#   kick     the kicking team's own FG and XP makes at the expected rate
#            (FG model by distance and dome, also used for XP distance);
#            xEPA already does this for the defense on FGs; XPs added for both
#   kick_half  half of the kick shift (shrink instead of remove)
#   all      ret_td + blocks + kick
# Base: xEPA with game script, without blocks (R/xepa.R, xepa_blocks = FALSE). Weights: none added.
# Output: data/processed/special_teams_luck_dev.parquet
# =============================================================================

options(xepa_blocks = FALSE)                          # base = xEPA before the blocked-kick decision
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
e <- coalesce(P$epa, 0); tdz <- z(P$touchdown); ry <- coalesce(P$return_yards, 0)
xp <- pt == "extra_point" & !is.na(P$extra_point_result); pu <- pt == "punt"; ko <- pt == "kickoff"
blk_fg <- fg & P$field_goal_result == "blocked"; blk_pu <- pu & z(P$punt_blocked); blk_xp <- xp & P$extra_point_result == "blocked"
blk <- blk_fg | blk_pu | blk_xp
pr_td <- pu & tdz & e < -3 & !blk_pu
kr_td <- ko & tdz & e > 3
xp_made <- xp & P$extra_point_result == "good"
kd <- coalesce(P$kick_distance, ifelse(seas >= 2015, 33, 20))
pbk <- cut(coalesce(P$yardline_100, 60), seq(0, 100, 10))
cat(sprintf("DEV: return TDs %d (punt %d, kick %d), blocked kicks %d (punt %d, FG %d, XP %d), FG %d, XP %d\n",
            sum(pr_td | kr_td), sum(pr_td), sum(kr_td), sum(blk), sum(blk_pu), sum(blk_fg), sum(blk_xp), sum(fg), sum(xp)))

SHIFT <- map(SS |> set_names(), function(s) {
  other <- seas != as.integer(s); this <- seas == as.integer(s)
  out <- list(ret_vo = numeric(nrow(P)), blk_vo = numeric(nrow(P)), blk_vd = numeric(nrow(P)), fg_vo = numeric(nrow(P)), xp_v = numeric(nrow(P)))
  # return TDs -> long non-TD return of that kick type
  tg_pu <- mean(e[other & pu & !tdz & !blk_pu & ry >= 40]); tg_ko <- mean(e[other & ko & !tdz & ry >= 40])
  i <- which(this & pr_td); out$ret_vo[i] <- tg_pu - e[i]
  i <- which(this & kr_td); out$ret_vo[i] <- tg_ko - e[i]
  # blocks -> unblocked average of that kick
  m_pu <- tapply(e[other & pu & !blk_pu & !pr_td], pbk[other & pu & !blk_pu & !pr_td], mean)
  m_fg <- tapply(e[other & fg & !blk_fg], fg_bin[other & fg & !blk_fg], mean)
  m_xp <- mean(e[other & xp & !blk_xp])
  i <- which(this & blk_pu); out$blk_vo[i] <- coalesce(m_pu[as.character(pbk[i])], mean(m_pu, na.rm = TRUE)) - e[i]
  i <- which(this & blk_fg); out$blk_vo[i] <- coalesce(m_fg[as.character(fg_bin[i])], mean(m_fg, na.rm = TRUE)) - e[i]
  i <- which(this & blk_xp); out$blk_vo[i] <- m_xp - e[i]
  out$blk_vd <- ifelse(blk_fg, 0, out$blk_vo)                     # defense FGs already priced at the expected make rate
  # kicking luck: FG model (distance, dome) from the other seasons, also for XP distance
  k <- which(other & fg)
  mdl <- glm(made ~ ns(dist, 4) + dome, binomial, tibble(made = fg_made[k], dist = P$kick_distance[k], dome = fg_dome[k]))
  i <- which(this & fg)
  p <- predict(mdl, tibble(dist = P$kick_distance[i], dome = fg_dome[i]), type = "response")
  dl <- tibble(bin = fg_bin[k], made = fg_made[k], e = e[k]) |> group_by(bin) |> summarise(dd = mean(e[made]) - mean(e[!made]))
  out$fg_vo[i] <- coalesce(-(fg_made[i] - p) * dl$dd[match(fg_bin[i], dl$bin)], 0)
  kx <- which(other & xp); ix <- which(this & xp)
  pxp <- predict(mdl, tibble(dist = kd[ix], dome = fg_dome[ix]), type = "response")
  ddx <- mean(e[kx][xp_made[kx]]) - mean(e[kx][!xp_made[kx]])
  out$xp_v[ix] <- -(xp_made[ix] - pxp) * ddx
  out
})
cat(sprintf("Long non-TD return EPA (all DEV): punt %.2f, kick %.2f; return TD EPA: punt %.2f, kick %.2f\n",
            mean(e[pu & !tdz & !blk_pu & ry >= 40]), mean(e[ko & !tdz & ry >= 40]), mean(e[pr_td]), mean(e[kr_td])))

shift_vals <- function(s, which, half = FALSE) {
  S_ <- SHIFT[[s]]; vo <- numeric(nrow(P)); vd <- numeric(nrow(P))
  if ("ret" %in% which) { vo <- vo + S_$ret_vo; vd <- vd + S_$ret_vo }
  if ("blk" %in% which) { vo <- vo + S_$blk_vo; vd <- vd + S_$blk_vd }
  if ("kick" %in% which) { f <- if (half) 0.5 else 1
    fgv <- if ("blk" %in% which) ifelse(blk_fg, 0, S_$fg_vo) else S_$fg_vo        # blocked FGs already handled by blk
    vo <- vo + f * (fgv + S_$xp_v); vd <- vd + f * S_$xp_v }
  list(vo = vo, vd = vd)
}
cols_st <- function(S, s, which = character(0), half = FALSE) {
  x <- xepa_values(S$rows, s); sh <- shift_vals(s, which, half); vo <- x$vo + sh$vo; vd <- x$vd + sh$vd
  Q <- prep_S(S, bv$w); of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc)); rownames(m) <- S$teams; m
}
VAR <- list(current = list(), ret_td = list(which = "ret"), blocks = list(which = "blk"), kick = list(which = "kick"),
            kick_half = list(which = "kick", half = TRUE), all = list(which = c("ret", "blk", "kick")))
FV <- imap(VAR, function(a, n) {
  cli::cli_alert_info("building {n}")
  Tn <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) do.call(cols_st, c(list(S = S, s = s), a)))))
  f <- nested(list(x = Tn), \(v) XCOLS); list(fits = f, r = as_AB(f, list(x = Tn)))
})
stopifnot(abs(mean(score(H, FV$current$r$A, "A")$r) - mean(score(H, XEPA_R$A, "A")$r)) < 1e-6)
res <- bind_rows(imap_dfr(FV[-1], \(f, n) cmp(f$r, FV$current$r, n, "current xEPA")),
                 cmp(with_qb(FV$all$r), with_qb(FV$current$r), "all + QB", "current + QB"))
cli::cli_h1("Special-teams luck, DEV game level, future margin")
print(res |> select(xepa, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
ps <- \(x) score(H, x, "A")$r
cat("Seasons beating current:", paste(names(FV)[-1], map_int(FV[-1], \(f) sum(ps(f$r$A) > ps(FV$current$r$A))), collapse = "; "), "(of 15)\n")
sz <- map_dfr(c("ret", "blk", "kick"), function(w) map_dfr(SS, function(s) { S <- H$A[[s]]; i <- S$rows; sh <- shift_vals(s, w)
  ng <- tapply(P$game_id[i], factor(P$posteam[i], S$teams), n_distinct)
  tibble(piece = w, net = as.vector((tapply(sh$vo[i], factor(P$posteam[i], S$teams), sum) - tapply(sh$vd[i], factor(P$defteam[i], S$teams), sum)) / ng)) }))
print(sz |> group_by(piece) |> summarise(sd_pts_per_game = round(sd(net), 2), max_abs = round(max(abs(net)), 2)))
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "special_teams_luck_dev.parquet"))
cli::cli_alert_success("Wrote special_teams_luck_dev.parquet")
