# =============================================================================
# 13_hyp_play_run.R
# Run every play-level hypothesis in R/_hyp_play.R on DEV, on two bases:
#   plain — EPA (all plays with EPA), the opp-adjusted baseline (A r = 0.475)
#   nfelo — nfelo wEPA all-time weights, opp-adjusted (A r = 0.501)
# Each hypothesis is compared with its own base on the same seasons.
#
# Output: data/processed/hyp_play_results.parquet (one row per hypothesis × base)
# Env: HYP_FILTER (regex on id) to run a subset.
# =============================================================================

source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "_harness.R"))
source(file.path(PROJ_ROOT, "R", "_hyp_play.R"))

H <- harness_load()
X <- hyp_features(H$P)
BASES <- list(plain = list(v_off = H$P$epa, v_def = H$P$epa), nfelo = nfelo_values(H$P))
H$P <- H$P |> select(season, game_id, posteam, defteam, inA, inB)   # free memory
gc(verbose = FALSE)

ref <- map(BASES, \(b) list(A = ratings_of(rate(H, b, "A")), B = ratings_of(rate(H, b, "B"))))

ratings_h <- function(h, view, seasons) {
  if (!is.null(h$custom)) return(h$custom(H, view, seasons))
  ratings_of(rate(H, h, view, seasons, def_scale = h$def_scale %||% 1))
}

ids <- names(HYP)
if (nzchar(Sys.getenv("HYP_FILTER"))) ids <- grep(Sys.getenv("HYP_FILTER"), ids, value = TRUE)
cli::cli_alert_info("{length(ids)} hypotheses × {length(BASES)} bases")

t0 <- Sys.time()
res <- map_dfr(seq_along(ids), function(i) {
  hy <- HYP[[ids[i]]]
  out <- imap_dfr(BASES, function(b, bn) {
    r <- tryCatch({
      h  <- hy$fn(X, b)
      ss <- as.character(hy$seasons)
      compare(H, ratings_h(h, "A", hy$seasons), ratings_h(h, "B", hy$seasons), ref[[bn]]$A[ss], ref[[bn]]$B[ss])
    }, error = function(e) tibble(error = conditionMessage(e)))
    r |> mutate(base = bn)
  })
  if (i %% 50 == 0) cli::cli_alert_info("{i}/{length(ids)} ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)")
  out |> mutate(id = hy$id, family = hy$family, source = hy$source, desc = hy$desc, .before = 1)
})

out_file <- file.path(PROJ_ROOT, "data", "processed",
                      if (nzchar(Sys.getenv("HYP_FILTER"))) "hyp_play_results_subset.parquet" else "hyp_play_results.parquet")
write_parquet(res, out_file)
if ("error" %in% names(res)) { e <- res |> filter(!is.na(error)); if (nrow(e)) print(e |> select(id, base, error), n = 50) }
cli::cli_alert_success("Wrote {basename(out_file)}: {nrow(res)} rows in {round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min")
