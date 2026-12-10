# =============================================================================
# 57_stack_greedy.R
# Greedy forward stacking of play-level ideas (follow-up to R/54, 2026-12-10).
# R/54's top-k stack compounds redundant ideas (most of the top ideas are
# "trust defense less" in different masks, and multiplying them over-discounts
# defense). Here, inside each LOSO fold, ideas are added one at a time: at
# each step, the variant (from an idea not yet in the stack) that most raises
# the stack's mean r over the 14 training seasons, stopping when nothing
# raises it. The held-out season is scored after each step (k = 1..5).
# Same pool, base (plain EPA), metric and comparisons as R/54.
# Output: data/processed/stack_greedy_dev.parquet (fold paths)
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
IDEA <- setNames(map_chr(pool, idea_of), pool)
season_r <- function(rl, view) map2_dbl(rl, H[[view]][names(rl)], \(x, S) cor(game_diff(x, S), S$g$margin))
rate1 <- function(h, view, seasons) ratings_of(rate(H, h, view, seasons, def_scale = h$def_scale %||% 1))
compose <- function(vars) {
  b <- PLAIN; w_o <- rep(1, length(b$v_off)); w_d <- w_o; ds <- 1
  for (v in vars) { h <- HYP[[v]]$fn(X, b)
    if (!is.null(h$w_off)) { w_o <- w_o * h$w_off; w_d <- w_d * (if ("w_def" %in% names(h)) h$w_def else h$w_off) }
    ds <- ds * (h$def_scale %||% 1); b <- list(v_off = h$v_off, v_def = h$v_def %||% h$v_off) }
  list(v_off = b$v_off, v_def = b$v_def, w_off = w_o, w_def = w_d, def_scale = ds)
}
ref <- list(A = rate1(PLAIN, "A", DEV_SEASONS), B = rate1(PLAIN, "B", DEV_SEASONS))
KMAX <- 5
RA <- map(set_names(paste0("g", 1:KMAX)), \(x) list()); RB <- RA; paths <- list()
for (s in SS) {
  tr <- as.integer(setdiff(SS, s)); cur <- character(); cur_r <- mean(season_r(ref$A[as.character(tr)], "A"))
  for (k in 1:KMAX) {
    cand <- pool[!IDEA[pool] %in% IDEA[cur]]
    if (length(cur) == k - 1) {
      tr_r <- map_dbl(cand, \(v) mean(season_r(rate1(compose(c(cur, v)), "A", tr), "A")))
      j <- which.max(tr_r)
      if (tr_r[j] > cur_r) { cur <- c(cur, cand[j]); paths[[length(paths) + 1]] <- tibble(season = s, step = k, v = cand[j], idea = IDEA[cand[j]], train_r = tr_r[j], gain = tr_r[j] - cur_r); cur_r <- tr_r[j] }
    }
    h <- compose(cur)
    RA[[k]][[s]] <- rate1(h, "A", as.integer(s))[[1]]; RB[[k]][[s]] <- rate1(h, "B", as.integer(s))[[1]]
  }
  cli::cli_alert_info("fold {s}: {paste(cur, collapse = ' + ')} ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")
}
PT <- bind_rows(paths)
XR <- readRDS(file.path(PROJ_ROOT, "data", "processed", "xepa_canonical_ratings_dev.rds"))
res <- bind_rows(map_dfr(names(RA), \(k) compare(H, RA[[k]], RB[[k]], ref$A, ref$B) |> mutate(stack = k, vs = "plain")),
                 map_dfr(names(RA), \(k) compare(H, RA[[k]], RB[[k]], XR$A[SS], XR$B[SS]) |> mutate(stack = k, vs = "xEPA")))
cli::cli_h1("Greedy forward stacks, DEV view A (game metric)")
print(res |> select(stack, vs, rA, dA, dA_lo, dA_hi, pA, dA_h1, dA_h2, rB, dB, pB) |> mutate(across(where(is.double), \(x) round(x, 4))), width = 200)
cli::cli_h2("Ideas picked (folds out of 15) and mean training gain")
print(PT |> group_by(idea) |> summarise(folds = n_distinct(season), modal_variant = names(which.max(table(v))), mean_step = mean(step), mean_gain = round(mean(gain), 4)) |> arrange(desc(folds)), n = 40)
cat(sprintf("Steps taken per fold: %s\n", paste(PT |> count(season) |> pull(n), collapse = " ")))
write_parquet(PT, file.path(PROJ_ROOT, "data", "processed", "stack_greedy_dev.parquet"))
cli::cli_alert_success("Wrote stack_greedy_dev.parquet ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")
