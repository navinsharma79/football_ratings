# =============================================================================
# 81_fade_refit.R
# The smooth fade (R/49, adopted 2026-12-09) refit with the current xEPA
# (third-down piece at half pull, INT model without career history; user,
# 2026-12-12). The fade's weights are refit on every R/46 run; this checks
# the choice of K, which was last examined on the R/49 xEPA.
#   margin ~ pre + pre·h + xepa + xepa·h + qbv + qbc + home, h = K/(K + n)
# 1. K picked per held-out season by inner LOSO, on the adopted grid
#    {1, 2, 4, 8, 16} and on a wider grid up to 64 (16 is the adopted grid's edge)
# 2. inner-LOSO r by K (averaged over the 13 outer folds)
# 3. held-out scores of the blend with each grid, DEV 2003–15, rest games out
# Output: data/processed/fade_refit_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
A <- stageA(c("p_xepa", "p2_tot", "qbp")); G$pre <- A$pred
X_of <- function(K) { h <- K / (K + G$n); cbind(pre = G$pre, pre_h = G$pre * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
KS <- c(1, 2, 4, 8, 12, 16, 24, 32, 48, 64)
inner_r <- function(K, s) { X <- X_of(K); tr <- G$season != s
  mean(map_dbl(setdiff(SEAS, s), function(i) { a <- tr & G$season != i; b <- G$season == i
    cf <- lm.fit(X[a, ], G$margin[a])$coefficients; cor(X[b, ] %*% cf, G$margin[b]) })) }
IR <- expand_grid(s = SEAS, K = KS) |> mutate(r = map2_dbl(K, s, inner_r))
fit_grid <- function(grid) {
  pred <- numeric(nrow(G)); ks <- integer(0)
  for (s in SEAS) { ir <- IR |> filter(s == !!s, K %in% grid); K <- ir$K[which.max(ir$r)]; ks <- c(ks, K)
    X <- X_of(K); tr <- G$season != s; te <- !tr; cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients
    pred[te] <- X[te, colnames(X) != "home"] %*% cf[colnames(X) != "home"] }
  list(pred = pred, K = ks) }
F16 <- fit_grid(FADE_KS); F64 <- fit_grid(KS)
stopifnot(max(abs(F16$pred - stageB_smooth(G$pre))) < 1e-9)
cat("K picked per held-out season, adopted grid {1..16}:", paste(F16$K, collapse = " "), "\n")
cat("K picked per held-out season, grid to 64:        ", paste(F64$K, collapse = " "), "\n")
cli::cli_h2("Inner-LOSO r by K (mean over the 13 outer folds; Δ vs K 16)")
ir <- IR |> group_by(K) |> summarise(r = mean(r)) |> mutate(d16 = r - r[K == 16])
print(ir |> mutate(across(c(r, d16), \(x) round(x, 4))), n = Inf)
cli::cli_h2("Full-data coefficients by K")
print(map_dfr(c(8, 16, 32, 64), \(K) as_tibble(as.list(round(lm.fit(X_of(K), G$margin)$coefficients, 3))) |> mutate(K = K, .before = 1)))
eff <- function(K) { cf <- lm.fit(X_of(K), G$margin)$coefficients; n <- c(0, 1, 4, 8, 16); h <- K / (K + n)
  tibble(K = K, n = n, pre = cf["pre"] + cf["pre_h"] * h, xepa = cf["xepa"] + cf["xepa_h"] * h) }
cli::cli_h2("Effective weights by games played")
print(bind_rows(map(c(16, 32, 64), eff)) |> mutate(across(c(pre, xepa), \(x) round(x, 2))) |>
        pivot_wider(names_from = n, values_from = c(pre, xepa), names_sep = "_n"), width = 200)
G$blend16 <- F16$pred; G$blend64 <- F64$pred
for (K in c(32, 64)) { X <- X_of(K); p <- numeric(nrow(G))
  for (s in SEAS) { tr <- G$season != s; cf <- lm.fit(X[tr, ], G$margin[tr])$coefficients; p[!tr] <- X[!tr, colnames(X) != "home"] %*% cf[colnames(X) != "home"] }
  G[[paste0("blendK", K)]] <- p }
sc <- make_scorer(G, all_label = "1-17")
cli::cli_h2("Held-out scores, DEV 2003–15, rest games out")
print(sc$wide(bind_rows(map_dfr(c("blend16", "blend64", "blendK32", "blendK64"), sc$summ), sc$summ("spread_line"))), width = 200)
print(bind_rows(sc$pair("blend64", "blend16"), sc$pair("blendK32", "blend16"), sc$pair("blendK64", "blend16")) |>
        mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
write_parquet(IR, file.path(PROJ_ROOT, "data", "processed", "fade_refit_dev.parquet"))
