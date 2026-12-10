# =============================================================================
# 55_cpoe_columns.R
# Pass accuracy in xEPA (user, 2026-12-10; option 3). DEV 2006-15 only:
# CPOE and expected YAC need air yards, which nflverse has from 2006.
# New team columns, same convention as sack / incd (per-play contributions
# through the FE solve, ridge-penalized, λ nested):
#   cpoe_off  CPOE on the offense's pass attempts (completion over expected,
#             nflfastR cp model). Theory: accuracy is a stable QB/offense trait
#             that EPA measures noisily (completions are worth very different
#             amounts), so it should predict beyond EPA.
#   cpoe_def  CPOE allowed (coverage).
#   yac_off / yac_def  YAC over expected on completions (yards_after_catch −
#             xyac_mean_yardage, ÷10). Theory (Hermsmeyer): YAC is noisy, so
#             its fitted weight should be negative (EPA over-credits it).
# Every variant, base included, is refit on 2006-15 (nested LOSO over those
# 10 seasons) and scored on views A and B.
# Output: data/processed/cpoe_columns_dev.parquet
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "xepa.R"))
S6 <- as.character(2006:2015)
cp0 <- ifelse(f_pa & !is.na(P$cpoe), P$cpoe / 100, 0)
yac0 <- ifelse(f_comp & !f_sack & !is.na(P$yards_after_catch) & !is.na(P$xyac_mean_yardage), (P$yards_after_catch - P$xyac_mean_yardage) / 10, 0)
cat(sprintf("2006-15 pass attempts with CPOE: %.1f%%; completions with xYAC: %.1f%%\n",
            100 * mean(!is.na(P$cpoe[f_pa & seas >= 2006])), 100 * mean(!is.na(P$xyac_mean_yardage[f_comp & !f_sack & seas >= 2006]))))
extra <- function(S) { Q <- prep_S(S, bv$w); of <- \(v) fe2(Q, v)$off; df <- \(v) -fe2(Q, v)$def
  m <- cbind(cpoe_off = of(cp0), cpoe_def = df(cp0), yac_off = of(yac0), yac_def = df(yac0)); rownames(m) <- S$teams; m }
XT2 <- map(S6 |> set_names(), \(s) map2(XEPA_T[[s]], subsets(s), \(m, S) cbind(m, extra(S))))

# repeatability of the new columns (odd vs even weeks) next to OFF / DEF
rep_r <- map_dfr(S6, \(s) map_dfr(c("OFF", "DEF", "cpoe_off", "cpoe_def", "yac_off", "yac_def"), \(cn) tibble(season = s, col = cn, r = cor(XT2[[s]]$odd[, cn], XT2[[s]]$even[, cn]))))
cat("Split-half r (odd vs even weeks), mean over 2006-15:\n"); print(rep_r |> group_by(col) |> summarise(r = round(mean(r), 3)))
cat("Correlation with OFF / DEF (full season, pooled):\n")
pool <- do.call(rbind, map(S6, \(s) XT2[[s]]$full[, c("OFF", "DEF", "cpoe_off", "cpoe_def", "yac_off", "yac_def")])); print(round(cor(pool), 3))

SS_ALL <- SS; SS <- S6                                    # nested() / ratings_from() run over SS
SPECS <- list(base = XCOLS, cpoe_off = c(XCOLS, "cpoe_off"), cpoe = c(XCOLS, "cpoe_off", "cpoe_def"),
              yac = c(XCOLS, "yac_off", "yac_def"), all = c(XCOLS, "cpoe_off", "cpoe_def", "yac_off", "yac_def"))
FITS <- map(SPECS, \(cols) nested(list(x = XT2), \(v) cols))
R <- map(FITS, \(f) as_AB(f, list(x = XT2)))
res <- map_dfr(setdiff(names(SPECS), "base"), \(n) compare(H, R[[n]]$A, R[[n]]$B, R$base$A, R$base$B) |> mutate(spec = n, .before = 1))
cli::cli_h1("CPOE / YAC columns in xEPA, DEV 2006-15 (nested LOSO, 10 seasons)")
cat(sprintf("base (refit on 2006-15) view A r %.4f, view B %.4f\n", mean(score(H, R$base$A, "A")$r), mean(score(H, R$base$B, "B")$r)))
print(res |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
cli::cli_h2("Weights (median over folds) and λ picks")
for (n in names(FITS)) cat(sprintf("%-9s λ %s | %s\n", n, paste(sort(unique(map_dbl(FITS[[n]], "lam"))), collapse = "/"),
  paste(SPECS[[n]], round(map_dbl(SPECS[[n]], \(cn) median(map_dbl(FITS[[n]], \(f) f$b[cn]))), 2), sep = "=", collapse = " ")))
SS <- SS_ALL
write_parquet(rep_r, file.path(PROJ_ROOT, "data", "processed", "cpoe_columns_dev.parquet"))
cli::cli_alert_success("Wrote cpoe_columns_dev.parquet")
