# =============================================================================
# 82_fade_separate.R
# Separate fade speeds (walkthrough-doc thread, user 2026-12-11/12): the
# adopted fade (R/49) uses one K for both terms,
#   margin ~ pre + pre·h + xepa + xepa·h + qbv + qbc + home, h = K/(K + n)
# Variants (each K by inner LOSO over the other seasons, outer LOSO 2003–15):
#   adopted   one K, grid {1, 2, 4, 8, 16}
#   sepK      pre fades with h_p = Kp/(Kp + n), xEPA grows with h_x = Kx/(Kx + n);
#             Kp, Kx each from {2, 4, 8, 16, 32, 64}
#   qbfade    adopted + qbv·h + qbc·h (QB weights may change with games played)
#   sepK_qb   sepK + qbv·h_x + qbc·h_x
# Football logic: the preseason rating loses information at one speed (how fast
# this season's evidence replaces last season's), xEPA becomes reliable at
# another (sample size). Early in the season the preseason rating still holds
# the old starter's qbp at high weight, so a week-2 starter change may need a
# different qbv weight than a week-14 one.
# Output: data/processed/fade_separate_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A$pred
KG <- c(2, 4, 8, 16, 32, 64)
X_of <- function(Kp, Kx, qb = FALSE) {
  hp <- Kp / (Kp + G$n); hx <- Kx / (Kx + G$n)
  X <- cbind(pre = G$pre, pre_h = G$pre * hp, xepa = G$xepa, xepa_h = G$xepa * hx, qbv = G$qbv, qbc = G$qbc, home = G$home)
  if (qb) X <- cbind(X, qbv_h = G$qbv * hx, qbc_h = G$qbc * hx)
  X }
XC <- list()
Xc <- function(Kp, Kx, qb) { k <- paste(Kp, Kx, qb); if (is.null(XC[[k]])) XC[[k]] <<- X_of(Kp, Kx, qb); XC[[k]] }
inner_r <- function(X, s) { tr <- G$season != s
  mean(map_dbl(setdiff(SEAS, s), function(i) { a <- tr & G$season != i; b <- G$season == i
    cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) }
CANDS <- list(adopted = tibble(Kp = FADE_KS, Kx = FADE_KS, qb = FALSE),
              sepK = expand_grid(Kp = KG, Kx = KG) |> mutate(qb = FALSE),
              qbfade = tibble(Kp = FADE_KS, Kx = FADE_KS, qb = TRUE),
              sepK_qb = expand_grid(Kp = KG, Kx = KG) |> mutate(qb = TRUE))
ALLC <- bind_rows(CANDS) |> distinct()
IR <- expand_grid(ALLC, s = SEAS) |> mutate(r = pmap_dbl(list(Kp, Kx, qb, s), \(Kp, Kx, qb, s) inner_r(Xc(Kp, Kx, qb), s)))
picks <- list(); for (v in names(CANDS)) { G[[v]] <- 0
  for (s in SEAS) { ir <- IR |> semi_join(CANDS[[v]], by = c("Kp", "Kx", "qb")) |> filter(s == !!s); b <- ir[which.max(ir$r), ]
    picks[[v]] <- c(picks[[v]], sprintf("%g/%g", b$Kp, b$Kx))
    X <- Xc(b$Kp, b$Kx, b$qb); tr <- G$season != s; cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; keep <- colnames(X) != "home"
    G[[v]][!tr] <- X[!tr, keep] %*% cf[keep] } }
stopifnot(max(abs(G$adopted - stageB_smooth(G$pre))) < 1e-9)
cli::cli_h2("K picked per held-out season (Kp/Kx)")
for (v in names(CANDS)) cat(sprintf("%-8s %s\n", v, paste(picks[[v]], collapse = " ")))
cli::cli_h2("Inner-LOSO r, sepK surface (mean over the 13 outer folds; rows Kp, columns Kx)")
print(IR |> filter(!qb) |> group_by(Kp, Kx) |> summarise(r = round(mean(r), 4), .groups = "drop") |> pivot_wider(names_from = Kx, values_from = r))
modal <- function(v) { m <- names(which.max(table(picks[[v]]))); as.numeric(strsplit(m, "/")[[1]]) }
cli::cli_h2("Full-data coefficients at each variant's modal K")
for (v in names(CANDS)) { k <- modal(v); cf <- lm.fit(Xc(k[1], k[2], grepl("qb", v)), G$margin)$coefficients
  cat(sprintf("%-8s Kp %g Kx %g: %s\n", v, k[1], k[2], paste(names(cf), round(cf, 3), collapse = " ")))
  n <- c(0, 1, 4, 8, 16); hp <- k[1] / (k[1] + n); hx <- k[2] / (k[2] + n)
  cat(sprintf("         pre weight at n = 0/1/4/8/16: %s; xEPA: %s%s\n", paste(round(cf["pre"] + cf["pre_h"] * hp, 2), collapse = "/"),
              paste(round(cf["xepa"] + cf["xepa_h"] * hx, 2), collapse = "/"),
              if ("qbv_h" %in% names(cf)) sprintf("; qbv: %s; qbc: %s", paste(round(cf["qbv"] + cf["qbv_h"] * hx, 2), collapse = "/"),
                                                 paste(round(cf["qbc"] + cf["qbc_h"] * hx, 2), collapse = "/")) else "")) }
sc <- make_scorer(G, all_label = "1-17")
cli::cli_h2("Held-out scores, DEV 2003–15, rest games out")
print(sc$wide(bind_rows(map_dfr(names(CANDS), sc$summ), sc$summ("spread_line"))), width = 200)
cli::cli_h2("DEV 2009–15 (nfelo seasons)")
print(sc$wide(bind_rows(map_dfr(names(CANDS), \(v) sc$summ(v, nf_seasons, v)), sc$summ("nfelo_live", nf_seasons, "nfelo"), sc$summ("spread_line", nf_seasons, "spread"))), width = 200)
cli::cli_h2("Paired differences vs adopted")
print(bind_rows(map(setdiff(names(CANDS), "adopted"), \(v) sc$pair(v, "adopted"))) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
d <- G |> group_by(season, bucket) |> summarise(across(all_of(names(CANDS)), \(x) cor(x, margin)), .groups = "drop") |> group_by(season) |>
  summarise(across(setdiff(names(CANDS), "adopted"), \(x) mean(x - adopted)))
for (v in setdiff(names(CANDS), "adopted")) { x <- d[[v]]; cat(sprintf("%-8s seasons > 0: %d of %d\n", v, sum(x > 0), length(x))) }
write_parquet(IR, file.path(PROJ_ROOT, "data", "processed", "fade_separate_dev.parquet"))
