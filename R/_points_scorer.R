# =============================================================================
# _points_scorer.R
# Game-weighted scoring (user, 2026-12-19): the R/46 scorer averages r over
# season × week-bucket cells with equal weight, so week 1 (16 games) counts as
# much as weeks 13–17 (~78). This scorer counts every game once:
#   rmse  root mean squared error, in points, of the method calibrated to a
#         predicted home margin: margin ~ 0 + home + x, fit per week bucket on the
#         other seasons of the same game set (LOSO; no intercept, so neutral-site
#         games get no home edge). Methods in `raw` are used as quoted (the
#         closing spread), not calibrated.
#   r_w   r within season × bucket cells, averaged with weights = games per cell
#         (scale-free, so DVOA or EPA are not penalized for a scale that shifts
#         through the season)
# A cell counts for a method if the method has no NA there and is not constant
# (week 1 for in-season ratings). Paired bootstrap: games resampled within each
# cell, the same draws for every method (seed 42, 1000 draws).
# dat needs: season, bucket, home, margin and the method columns.
# make_scorer_pts(dat)$summ(m, keep) / $pair(a, b, keep); keep(list(season = s))
# =============================================================================

make_scorer_pts <- function(dat, raw = "spread_quoted", B = 1000) {
  set.seed(42)
  dat <- dat |> mutate(bucket = as.character(bucket))
  cells <- split(seq_len(nrow(dat)), paste(dat$season, dat$bucket))
  BOOT <- map(cells, \(ix) matrix(sample(length(ix), B * length(ix), replace = TRUE), B))
  calib <- function(m) {
    if (m == "home_only") x <- rep(0, nrow(dat)) else x <- dat[[m]]
    if (m %in% raw) return(x)
    p <- rep(NA_real_, nrow(dat))
    for (bk in unique(dat$bucket)) for (s in unique(dat$season)) {
      te <- which(dat$bucket == bk & dat$season == s & !is.na(x)); if (!length(te)) next
      tr <- which(dat$bucket == bk & dat$season != s & !is.na(x))
      if (m == "home_only") { a <- sum(dat$home[tr] * dat$margin[tr]) / sum(dat$home[tr]^2); p[te] <- a * dat$home[te]; next }
      cf <- lm.fit(cbind(dat$home[tr], x[tr]), dat$margin[tr])$coefficients
      p[te] <- cf[1] * dat$home[te] + cf[2] * x[te]
    }
    p
  }
  CACHE <- new.env()
  stat <- function(m) {
    if (!is.null(CACHE[[m]])) return(CACHE[[m]])
    p <- calib(m); e2 <- (dat$margin - p)^2; x0 <- if (m == "home_only") NULL else dat[[m]]
    out <- map2(cells, BOOT, function(ix, Bm) {
      if (is.null(x0)) { x <- NULL; if (anyNA(p[ix])) return(NULL) } else {
        x <- x0[ix]; if (anyNA(x) || anyNA(p[ix]) || sd(x) == 0) return(NULL) }
      list(season = dat$season[ix[1]], bucket = dat$bucket[ix[1]], n = length(ix), sse = sum(e2[ix]),
           sse_b = rowSums(matrix(e2[ix][Bm], B)),
           r = if (is.null(x)) NA_real_ else cor(x, dat$margin[ix]),
           r_b = if (is.null(x)) rep(NA_real_, B) else boot_cor_xy(x, dat$margin[ix], Bm))
    }) |> compact()
    assign(m, out, envir = CACHE); out
  }
  sel <- function(cr, keep, u) {
    cr <- Filter(\(z) keep(list(season = z$season)), cr)
    if (u == "1-17") cr else if (u == "2-17") Filter(\(z) z$bucket != "1", cr) else Filter(\(z) z$bucket == u, cr)
  }
  agg <- function(cr) { n <- map_dbl(cr, "n")
    list(rmse = sqrt(sum(map_dbl(cr, "sse")) / sum(n)), r_w = sum(n * map_dbl(cr, "r")) / sum(n), games = sum(n),
         rmse_b = sqrt(Reduce(`+`, map(cr, "sse_b")) / sum(n)), r_w_b = Reduce(`+`, map2(cr, n, \(z, k) k * z$r_b)) / sum(n)) }
  U <- c("1", "2-4", "5-8", "9-12", "13-17", "2-17", "1-17")
  summ <- function(m, keep = \(d) TRUE, label = m) {
    cr <- stat(m)
    map_dfr(U, function(u) { s <- sel(cr, keep, u); if (!length(s)) return(NULL)
      if (u == "1-17" && !any(map_chr(s, "bucket") == "1")) return(NULL)
      a <- agg(s); tibble(method = label, bucket = u, rmse = a$rmse, r_w = a$r_w, games = a$games) })
  }
  pair <- function(a, b, keep = \(d) TRUE) {
    A <- stat(a); B2 <- stat(b); ka <- map_chr(A, \(z) paste(z$season, z$bucket)); kb <- map_chr(B2, \(z) paste(z$season, z$bucket))
    k <- intersect(ka, kb); A <- A[match(k, ka)]; B2 <- B2[match(k, kb)]
    map_dfr(U, function(u) {
      sa <- sel(A, keep, u); sb <- sel(B2, keep, u); if (!length(sa)) return(NULL)
      if (u == "1-17" && !any(map_chr(sa, "bucket") == "1")) return(NULL)
      x <- agg(sa); y <- agg(sb); dr <- x$rmse_b - y$rmse_b; dw <- x$r_w_b - y$r_w_b
      tibble(a, b, bucket = u, games = x$games, d_rmse = x$rmse - y$rmse, rmse_lo = quantile(dr, .025), rmse_hi = quantile(dr, .975),
             d_rw = x$r_w - y$r_w, rw_lo = quantile(dw, .025, na.rm = TRUE), rw_hi = quantile(dw, .975, na.rm = TRUE))
    })
  }
  wide <- function(tab, v) tab |> select(method, bucket, all_of(v)) |> mutate(across(all_of(v), \(x) round(x, if (v == "rmse") 2 else 3))) |>
    pivot_wider(names_from = bucket, values_from = all_of(v)) |> select(method, any_of(U))
  list(summ = summ, pair = pair, wide = wide)
}
