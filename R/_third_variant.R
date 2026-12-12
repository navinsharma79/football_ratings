# =============================================================================
# _third_variant.R
# Offense third-down piece of xEPA. Sourced by R/xepa.R.
# ADOPTED (user, 2026-12-11; R/77–79): target = the team's early-down success
# (c·SRe), pull m = 0.5:
#   θ̂ = target + B_m·(r − target),  B_m = σu² / (σu² + m·p̄(1 − p̄)/n)
# i.e. half the empirical-Bayes pull of R/33. Constants at the team-season
# level from the other seasons (2002–15). The defense side keeps R/33.
# Test options (set before sourcing):
#   options(xepa_third_off = list(target = "qb" | "both" | "team", m = ...))
#     qb = c·QBP (R/74 preseason QB prior, fold s, averaged over the team's
#     3rd-down dropbacks; needs qb_model_x_prior_dev.parquet), both = c1·SRe +
#     c2·QBP. QB targets break the in-season-only definition of xEPA (user,
#     2026-12-11): tests only.
#   options(xepa_third_off = "r33")  R/33's piece as adopted 2026-12-07 to
#     2026-12-11 (reproduces earlier results).
# =============================================================================
THIRD_OFF <- NULL
.t3 <- getOption("xepa_third_off", list(target = "team", m = 0.5))
if (!identical(.t3, "r33")) {
  local({
    SE <- as.character(2002:2015)
    PR <- if (.t3$target == "team") tibble(fold = integer(), qb = character(), season = integer(), prior = numeric()) else
      arrow::read_parquet(file.path(PROJ_ROOT, "data", "processed", "qb_model_x_prior_dev.parquet"))
    qbid <- ifelse(coalesce(P$qb_dropback, 0) == 1, coalesce(P$passer_player_id, P$rusher_player_id), NA_character_)
    q3 <- td3 & !is.na(qbid)
    QBPF <- map(set_names(SE), function(f) { k <- PR |> filter(fold == as.integer(f))
      v <- rep(NA_real_, nrow(P)); i <- which(q3); v[i] <- k$prior[match(paste(qbid[i], seas[i]), paste(k$qb, k$season))]; v })
    team_feats <- function(rows, qbp) {
      r3 <- rows[td3[rows] & !is.na(p_lg[rows])]; re <- rows[early[rows]]; rq <- r3[q3[r3] & !is.na(qbp[r3])]
      sre <- tibble(tm = P$posteam[re], sc = succ[re]) |> mutate(sc = sc - mean(sc, na.rm = TRUE)) |> group_by(tm) |> summarise(sre = mean(sc, na.rm = TRUE))
      qp <- tibble(tm = P$posteam[rq], p = qbp[rq]) |> mutate(p = p - mean(p)) |> group_by(tm) |> summarise(qbp = mean(p))
      tibble(tm = P$posteam[r3], x = conv[r3] - p_lg[r3], pv = p_lg[r3] * (1 - p_lg[r3])) |> group_by(tm) |>
        summarise(n = n(), r = mean(x), pv = mean(pv)) |> left_join(sre, by = "tm") |> left_join(qp, by = "tm") |>
        mutate(sre = coalesce(sre, 0), qbp = coalesce(qbp, 0))
    }
    X <- switch(.t3$target, team = "sre", qb = "qbp", both = c("sre", "qbp"))
    CONST <- map(set_names(SS), function(s) {
      f <- if (s %in% SE) s else SE[1]
      x <- map_dfr(setdiff(SE, s), \(t) team_feats(which(seas == as.integer(t)), QBPF[[f]]))
      m <- lm(reformulate(X, "r", intercept = FALSE), x, weights = n)
      list(b = coef(m), s2u = max((sum(x$n * residuals(m)^2) - sum(x$pv)) / sum(x$n), 1e-6), pv = weighted.mean(x$pv, x$n))
    })
    m <- .t3$m
    THIRD_OFF <<- function(rows, s) {
      s <- as.character(s); C <- CONST[[s]]
      qbp <- if (s %in% SE) QBPF[[s]] else rep(NA_real_, nrow(P))
      t3 <- team_feats(rows, qbp) |> mutate(tgt = as.vector(as.matrix(pick(all_of(names(C$b)))) %*% C$b),
                                            B = if (is.infinite(m)) 0 else C$s2u / (C$s2u + m * C$pv / n), th = tgt + B * (r - tgt))
      r3 <- rows[td3[rows] & !is.na(p_lg[rows])]
      a <- numeric(nrow(P)); a[r3] <- -(conv[r3] - (p_lg[r3] + t3$th[match(P$posteam[r3], t3$tm)])) * delta[r3]; a
    }
  })
  if (!identical(.t3, list(target = "team", m = 0.5))) message(sprintf("! xEPA offense third-down piece swapped: target %s, pull m %s", .t3$target, .t3$m))
}
if (identical(.t3, "r33")) message("! xEPA offense third-down piece: R/33 (pre-2026-12-11)")
rm(.t3)
