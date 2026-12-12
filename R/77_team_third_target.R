# =============================================================================
# 77_team_third_target.R
# The team third-down piece of xEPA (R/33), tested at the team level (user,
# 2026-12-11; after R/75–76 showed third-down conversion on dropbacks is
# mostly the QB's). Two questions:
#   pull    how hard to regress a team's third-down conversion over expected
#           (r) toward its target: θ̂ = target + B_m·(r − target),
#           B_m = σu² / (σu² + m·p̄(1 − p̄)/n); m = 1 is the empirical-Bayes
#           estimate, m = 0 no pull (B = 1), m = ∞ full pull (B = 0)
#   target  what to pull toward:
#             team  c·SRe, the team's early-down success rate (current)
#             qb    c·QBP, the projected quality of the team's QBs: the R/74
#                   preseason prior of the QB on each 3rd-down dropback
#                   (fold s: fit without season s), averaged over the team's
#                   3rd-down dropbacks
#             both  c1·SRe + c2·QBP
# Constants (c's, σu²) at the team-season level from the other seasons, with
# the fold-s QB priors. Offense side only; the defense side keeps R/33's
# piece. 'none' = no offense third-down piece; 'cur' = R/33 as adopted.
# Every variant: canonical xEPA otherwise (R/xepa.R), weights by nested LOSO.
# Scored on DEV 2002–15 (the QB prior starts in 2002), views A and B,
# paired bootstrap vs cur.
# Output: data/processed/team_third_target_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
PR <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "qb_model_x_prior_dev.parquet"))
SE <- as.character(2002:2015)
qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)
q3 <- td3 & !is.na(qbid)
# QB prior on every 3rd-down dropback, per fold: QBPF[[fold]][row]
QBPF <- map(set_names(SE), function(f) { k <- PR |> filter(fold == as.integer(f))
  v <- rep(NA_real_, nrow(P)); i <- which(q3); v[i] <- k$prior[match(paste(qbid[i], seas[i]), paste(k$qb, k$season))]; v })
cat(sprintf("QB prior coverage on 3rd-down dropbacks (fold = season): %.4f\n",
  mean(map_dbl(SE, \(f) mean(!is.na(QBPF[[f]][q3 & seas == as.integer(f)]))))))

team_feats <- function(rows, qbp) {                 # per team in a play sample: n, r, pv, SRe, QBP (centered)
  r3 <- rows[td3[rows] & !is.na(p_lg[rows])]; re <- rows[early[rows]]; rq <- r3[q3[r3] & !is.na(qbp[r3])]
  sre <- tibble(tm = P$posteam[re], sc = succ[re]) |> mutate(sc = sc - mean(sc, na.rm = TRUE)) |> group_by(tm) |> summarise(sre = mean(sc, na.rm = TRUE))
  qp <- tibble(tm = P$posteam[rq], p = qbp[rq]) |> mutate(p = p - mean(p)) |> group_by(tm) |> summarise(qbp = mean(p))
  tibble(tm = P$posteam[r3], x = conv[r3] - p_lg[r3], pv = p_lg[r3] * (1 - p_lg[r3])) |> group_by(tm) |>
    summarise(n = n(), r = mean(x), pv = mean(pv)) |> left_join(sre, by = "tm") |> left_join(qp, by = "tm") |>
    mutate(sre = coalesce(sre, 0), qbp = coalesce(qbp, 0))
}
TARGETS <- list(team = "sre", qb = "qbp", both = c("sre", "qbp"))
# constants for season s: team-seasons of the other scored seasons, QB priors from fold s
CONST <- map(set_names(SS), function(s) {
  f <- if (s %in% SE) s else SE[1]
  x <- map_dfr(setdiff(SE, s), \(t) team_feats(which(seas == as.integer(t)), QBPF[[f]]) |> mutate(se = t))
  map(TARGETS, function(X) { m <- lm(reformulate(X, "r", intercept = FALSE), x, weights = n)
    list(b = coef(m), s2u = max((sum(x$n * residuals(m)^2) - sum(x$pv)) / sum(x$n), 1e-6), pv = weighted.mean(x$pv, x$n)) })
})
cli::cli_h2("Team-level third-down constants (median over folds)")
for (tg in names(TARGETS)) { b <- map(CONST, \(C) C[[tg]]$b); s2u <- map_dbl(CONST, \(C) C[[tg]]$s2u); pv <- map_dbl(CONST, \(C) C[[tg]]$pv)
  cat(sprintf("  %-5s coef %s; sd of skill beyond target %.4f; B at a full season (n 200) %.2f\n", tg,
    paste(names(b[[1]]), round(apply(do.call(rbind, b), 2, median), 3), collapse = " "), median(sqrt(s2u)), median(s2u / (s2u + pv / 200)))) }

third_off <- function(rows, s, tg, m) {             # offense piece for target tg, pull m
  s <- as.character(s); C <- CONST[[s]][[tg]]
  qbp <- if (s %in% SE) QBPF[[s]] else rep(NA_real_, nrow(P))
  t3 <- team_feats(rows, qbp) |> mutate(tgt = as.vector(as.matrix(pick(all_of(names(C$b)))) %*% C$b),
                                        B = if (is.infinite(m)) 0 else C$s2u / (C$s2u + m * C$pv / n), th = tgt + B * (r - tgt))
  r3 <- rows[td3[rows] & !is.na(p_lg[rows])]
  a <- numeric(nrow(P)); a[r3] <- -(conv[r3] - (p_lg[r3] + t3$th[match(P$posteam[r3], t3$tm)])) * delta[r3]; a
}
cols_var <- function(S, s, off3) {                  # xepa_cols with the offense third-down piece swapped
  s <- as.character(s); vo <- bv$vo; vd <- int_model_vd(bv$vd, vo, S$rows, s, idelta)
  a <- third_adj(S$rows, s); vd <- vd + a$def; vo <- vo + if (is.null(off3)) a$off else off3(S$rows, s)
  d <- TEN_SHIFT[[s]]; vo <- vo + d; vd <- vd + d
  g <- GS_SHIFT[[s]]; vo <- vo + g$vo; vd <- vd + g$vd
  b <- BLK_SHIFT[[s]]; vo <- vo + b$vo; vd <- vd + b$vd
  Q <- prep_S(S, bv$w); of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(OFF = of(vo), DEF = df(vd), sack = df(vd * f_sack), incd = df(P$epa * depth * f_inc)); rownames(m) <- S$teams; m
}
VARS <- c(list(cur = NULL, none = \(rows, s) numeric(nrow(P))),
          map(c(`team_m0` = 0, `team_m0.5` = 0.5, `team_m1` = 1, `team_m2` = 2, `team_m4` = 4, `team_mInf` = Inf), \(m) \(rows, s) third_off(rows, s, "team", m)),
          map(c(`qb_m1` = 1, `qb_mInf` = Inf), \(m) \(rows, s) third_off(rows, s, "qb", m)),
          map(c(`both_m0.5` = 0.5, `both_m1` = 1, `both_m2` = 2, `both_mInf` = Inf), \(m) \(rows, s) third_off(rows, s, "both", m)))
RT <- list()
for (v in names(VARS)) {
  T <- add_tot(map(SS |> set_names(), \(s) map(subsets(s), \(S) cols_var(S, s, VARS[[v]]))))
  RT[[v]] <- as_AB(nested(list(x = T), \(x) XCOLS), list(x = T))
  cli::cli_alert_info("{v}: view A r (2002-15) {round(mean(score(H, RT[[v]]$A[SE], 'A')$r), 4)}")
}
cat(sprintf("Check: cur vs canonical XEPA_R, max |Δ rating| %.2e\n", max(abs(unlist(RT$cur$A) - unlist(XEPA_R$A)))))
res <- imap_dfr(RT, \(x, v) compare(H, x$A[SE], x$B[SE], RT$cur$A[SE], RT$cur$B[SE]) |> mutate(variant = v, .before = 1))
cli::cli_h1("Team third-down piece: target × pull, DEV 2002–15, game-level future margin (Δ vs cur)")
print(res |> select(variant, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(res, file.path(PROJ_ROOT, "data", "processed", "team_third_target_dev.parquet"))
