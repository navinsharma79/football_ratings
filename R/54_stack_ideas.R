# =============================================================================
# 54_stack_ideas.R
# Stack the top play-level ideas (summary doc, candidate step 4; user
# 2026-12-07: on the plain EPA base, selection inside the LOSO folds).
# Pool: the play-level registry (R/_hyp_play.R), ideas that compose as play
# transforms on every DEV season (no custom raters, no ridge / no-opp-adjust
# switches, no 2006+-only ideas). For held-out season s:
#   1. each variant's Δr vs plain (view A, game metric) on the 14 other seasons
#   2. per idea, its best variant; ideas ranked by that training Δ (Δ > 0 only)
#   3. top k ideas (k = 1, 3, 5, 10) composed in rank order: values chained,
#      regression weights and def scales multiplied
#   4. the composition scored on s (view A; view B with the same choices)
# Compared with plain EPA and with canonical xEPA (saved by R/53).
# Output: data/processed/stack_ideas_dev.parquet (season × k picks)
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_harness.R"))
source(file.path(PROJ_ROOT, "R", "_hyp_play.R"))
stopifnot(H_SPLIT == "DEV", H_METRIC == "game")
t0 <- Sys.time()
H <- harness_load()
X <- hyp_features(H$P)
PLAIN <- list(v_off = H$P$epa, v_def = H$P$epa)
H$P <- H$P |> select(season, game_id, posteam, defteam, inA, inB); gc(verbose = FALSE)
SS <- as.character(DEV_SEASONS)

idea_of <- function(id) {
  if (startsWith(id, "mask_")) return(sub("_(v|w|off|def)[-0-9.]+$", "", id))
  sub("_[a-z]*-?[0-9.]+(_-?[0-9.]+)?$", "", id)
}
ok_h <- function(h) is.null(h$custom) && is.null(h$ridge) && !isTRUE(h$noadj)
pool <- keep(names(HYP), \(v) identical(as.integer(HYP[[v]]$seasons), as.integer(DEV_SEASONS)) && ok_h(HYP[[v]]$fn(X, PLAIN)))
cli::cli_alert_info("Pool: {length(pool)} variants of {n_distinct(map_chr(pool, idea_of))} ideas (of {length(HYP)} variants)")

season_r <- function(rl, view) map2_dbl(rl, H[[view]][names(rl)], \(x, S) cor(game_diff(x, S), S$g$margin))
rate1 <- function(h, view, seasons = DEV_SEASONS) ratings_of(rate(H, h, view, seasons, def_scale = h$def_scale %||% 1))
ref <- list(A = rate1(PLAIN, "A"), B = rate1(PLAIN, "B")); r0 <- season_r(ref$A, "A")

# 1. per-variant, per-season Δr (view A)
DM <- t(sapply(pool, \(v) season_r(rate1(HYP[[v]]$fn(X, PLAIN), "A"), "A") - r0))
cli::cli_alert_info("Variants scored ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")
IDEA <- map_chr(pool, idea_of)

compose <- function(vars) {
  b <- PLAIN; w_o <- rep(1, length(b$v_off)); w_d <- w_o; ds <- 1
  for (v in vars) { h <- HYP[[v]]$fn(X, b)
    if (!is.null(h$w_off)) { w_o <- w_o * h$w_off; w_d <- w_d * (if ("w_def" %in% names(h)) h$w_def else h$w_off) }
    ds <- ds * (h$def_scale %||% 1)
    b <- list(v_off = h$v_off, v_def = h$v_def %||% h$v_off) }
  list(v_off = b$v_off, v_def = b$v_def, w_off = w_o, w_def = w_d, def_scale = ds)
}
KS <- c(1, 3, 5, 10)
picks <- list(); RA <- map(set_names(paste0("k", KS)), \(x) list()); RB <- RA
for (s in SS) {
  tr <- setdiff(SS, s); m <- rowMeans(DM[, tr, drop = FALSE])
  best <- tibble(v = pool, idea = IDEA, d = m) |> group_by(idea) |> slice_max(d, n = 1, with_ties = FALSE) |> ungroup() |> filter(d > 0) |> arrange(desc(d))
  for (k in KS) { vars <- head(best$v, k); h <- compose(vars)
    RA[[paste0("k", k)]][[s]] <- rate1(h, "A", as.integer(s))[[1]]; RB[[paste0("k", k)]][[s]] <- rate1(h, "B", as.integer(s))[[1]]
    picks[[length(picks) + 1]] <- tibble(season = s, k = k, rank = seq_along(vars), v = vars, idea = best$idea[seq_along(vars)], train_d = best$d[seq_along(vars)]) }
}
PK <- bind_rows(picks)
cli::cli_alert_info("Stacks built ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")

XR <- readRDS(file.path(PROJ_ROOT, "data", "processed", "xepa_canonical_ratings_dev.rds"))
stopifnot(all(map2_lgl(XR$A[SS], H$A[SS], \(x, S) length(x) == S$nt && identical(names(x), S$teams))))
cat(sprintf("Plain EPA view A r %.4f; canonical xEPA %.4f\n", mean(r0), mean(season_r(XR$A[SS], "A"))))
res <- bind_rows(
  map_dfr(names(RA), \(k) compare(H, RA[[k]], RB[[k]], ref$A, ref$B) |> mutate(stack = k, vs = "plain")),
  map_dfr(names(RA), \(k) compare(H, RA[[k]], RB[[k]], XR$A[SS], XR$B[SS]) |> mutate(stack = k, vs = "xEPA")),
  compare(H, XR$A[SS], XR$B[SS], ref$A, ref$B) |> mutate(stack = "xEPA", vs = "plain"))
cli::cli_h1("Stacked play-level ideas, DEV view A (game metric)")
print(res |> select(stack, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
cli::cli_h2("In-sample check: the top single variants on all 15 seasons (mean Δ)")
print(tibble(v = pool, idea = IDEA, d = rowMeans(DM), won = rowSums(DM > 0)) |> group_by(idea) |> slice_max(d, n = 1, with_ties = FALSE) |> ungroup() |>
  arrange(desc(d)) |> head(15) |> mutate(d = round(d, 4)), width = 200)
cli::cli_h2("How often each idea is picked (folds out of 15), k = 10")
print(PK |> filter(k == 10) |> count(idea, sort = TRUE) |> left_join(PK |> filter(k == 10) |> group_by(idea) |> summarise(modal_variant = names(which.max(table(v))), mean_rank = mean(rank)), by = "idea"), n = 30)
cat(sprintf("Ideas with training Δ > 0 per fold: %s\n", paste(PK |> filter(k == 10) |> count(season) |> pull(n), collapse = " ")))
write_parquet(PK, file.path(PROJ_ROOT, "data", "processed", "stack_ideas_dev.parquet"))
cli::cli_alert_success("Wrote stack_ideas_dev.parquet ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")
