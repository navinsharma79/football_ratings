# =============================================================================
# 68_qb_inseason_k.R
# QB model, step 2 (backlog item 8; the user's breakout question, e.g. a
# second-year QB who improves during the season): how fast should a QB's
# in-season value move from his prior to his own play, and should that speed
# depend on experience? Test only; nothing adopted.
#
# At week w of season s, for each QB with ≥ 50 dropbacks that season:
#   value_w = (Σe + K·prior) / (n + K) over his dropbacks before week w
#   e       = dropback EPA − the defense's mean EPA/db allowed before week w
#             (shrunk toward the league with 200 dropbacks), centered on the
#             league before week w
#   prior   = R/67 V3 (opponent-adjusted target, tuned constants, LOSO)
#   target  = his opponent-adjusted EPA/db in weeks ≥ w (y_adj definition),
#             weighted by those dropbacks (rows with ≥ 20)
# Score: weighted MSE pooled over weeks 2–17, by week bucket too. K chosen by
# leave-one-season-out (the K that minimizes MSE on the other seasons).
#   one K        a single K for every QB (today: 400, chosen on game margin)
#   K by career  separate K for career dropbacks before s: 0 (rookie),
#                1–499, 500–1999, 2000+
#   K by age     separate K for age < 25, 25–28, 29–32, 33+
#   recency      each past week's dropbacks weighted by r^(weeks ago − 1),
#                r ∈ {0.97, 0.94, 0.90, 0.85, 0.80}, (r, K) chosen together
#                (a QB who improves during the season shows up sooner)
# Theory: a prior built on little data (rookie, backup, young starter) is
# uncertain, so the QB's own play should take over sooner (smaller K); a
# veteran's prior rests on thousands of dropbacks (larger K).
# Reads pbp_clean for DEV seasons only (≤ 2015).
# Output: data/processed/qb_inseason_k_dev.parquet
# =============================================================================

suppressMessages({ library(tidyverse); library(arrow) })
PROJ_ROOT <- Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings")
source(file.path(PROJ_ROOT, "R", "_split.R"))
SMAX <- max(DEV_SEASONS); SEAS <- 2002:SMAX
KG <- c(50, 100, 150, 200, 300, 400, 600, 800, 1200, 2000)
RR <- c(0.97, 0.94, 0.9, 0.85, 0.8)

db <- open_dataset(file.path(PROJ_ROOT, "data", "processed", "pbp_clean.parquet")) |>
  filter(game_type == "REG", season <= !!SMAX, qb_dropback == 1) |>
  select(season, week, team = posteam, defteam, passer_player_id, rusher_player_id, epa) |>
  collect() |> filter(!is.na(epa), !is.na(team)) |>
  mutate(qb = coalesce(passer_player_id, rusher_player_id)) |> filter(!is.na(qb))
stopifnot(max(db$season) <= 2015)
db <- db |> left_join(db |> group_by(season, defteam) |> summarise(dm = mean(epa), .groups = "drop"), by = c("season", "defteam")) |>
  mutate(adj = epa - dm)
PR <- read_parquet(file.path(PROJ_ROOT, "data", "processed", "qb_prior_v2_dev.parquet")) |> select(qb, season, prior = V3_y_adj)
pl <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "players.parquet")) |> transmute(qb = gsis_id, birth = as.Date(birth_date))
career <- db |> count(qb, season) |> arrange(qb, season) |> group_by(qb) |> mutate(car = cumsum(n) - n) |> ungroup() |> select(qb, season, car)
grp <- PR |> left_join(career, by = c("qb", "season")) |> left_join(pl, by = "qb") |>
  mutate(age = as.numeric(as.Date(sprintf("%d-12-01", season)) - birth) / 365.25,
         g_car = cut(coalesce(car, 0), c(-1, 0, 499, 1999, Inf), labels = c("rookie", "1-499", "500-1999", "2000+")),
         g_age = cut(coalesce(age, 26), c(0, 25, 29, 33, 99), right = FALSE, labels = c("<25", "25-28", "29-32", "33+")))

rows <- map_dfr(SEAS, function(s) {
  d <- db |> filter(season == s); qs <- PR |> filter(season == s)
  map_dfr(2:max(d$week), function(w) {
    b <- d |> filter(week < w); a <- d |> filter(week >= w, qb %in% qs$qb)
    if (!nrow(b) || !nrow(a)) return(NULL)
    lgb <- mean(b$epa)
    dmw <- b |> group_by(defteam) |> summarise(dw = (sum(epa) + 200 * lgb) / (n() + 200), .groups = "drop")
    cen <- mean(b$epa - dmw$dw[match(b$defteam, dmw$defteam)])
    e <- b |> filter(qb %in% qs$qb) |> mutate(e = epa - dmw$dw[match(defteam, dmw$defteam)] - cen, ago = w - week - 1) |>
      group_by(qb) |> summarise(se = sum(e) + n() * cen, n = n(),
                                !!!set_names(map(RR, \(r) rlang::expr(sum(e * (!!r)^ago))), paste0("se_", RR)),
                                !!!set_names(map(RR, \(r) rlang::expr(sum((!!r)^ago))), paste0("n_", RR)), .groups = "drop")
    tg <- a |> group_by(qb) |> summarise(y = mean(adj), nr = n(), .groups = "drop") |> filter(nr >= 20)
    tg |> left_join(e, by = "qb") |> mutate(se = coalesce(se, 0) - coalesce(n, 0) * cen, n = coalesce(n, 0L),
                                            across(c(starts_with("se_"), starts_with("n_")), \(x) coalesce(x, 0)), season = s, week = w)
  })
}) |> left_join(grp, by = c("qb", "season")) |> filter(!is.na(prior)) |>
  mutate(bucket = cut(week, c(1, 4, 8, 12, 17), labels = c("2-4", "5-8", "9-12", "13-17")))
cat(sprintf("Rows (QB-weeks) %d; QB-seasons %d\n", nrow(rows), n_distinct(paste(rows$qb, rows$season))))

val <- function(d, K) (d$se + K * d$prior) / (d$n + K)
mse <- function(d, K) sum(d$nr * (d$y - val(d, K))^2) / sum(d$nr)
pick_k <- function(d) KG[which.min(map_dbl(KG, \(K) mse(d, K)))]
# LOSO: K (per group) chosen on the other seasons; predictions for season s
run <- function(gcol) {
  out <- rows; out$K <- NA_real_
  for (s in SEAS) for (g in unique(if (is.null(gcol)) "all" else as.character(rows[[gcol]]))) {
    ing <- if (is.null(gcol)) rep(TRUE, nrow(rows)) else as.character(rows[[gcol]]) == g
    out$K[rows$season == s & ing] <- pick_k(rows[rows$season != s & ing, ]) }
  out$p <- (out$se + out$K * out$prior) / (out$n + out$K); out
}
# recency: (r, K) chosen together on the other seasons
vr <- function(d, r, K) (d[[paste0("se_", r)]] + K * d$prior) / (d[[paste0("n_", r)]] + K)
mser <- function(d, r, K) sum(d$nr * (d$y - vr(d, r, K))^2) / sum(d$nr)
RK <- expand_grid(r = RR, K = KG)
rec <- rows; rec$p <- NA_real_; rec_pick <- character(0)
for (s in SEAS) { tr <- rows[rows$season != s, ]; j <- which.min(map2_dbl(RK$r, RK$K, \(r, K) mser(tr, r, K)))
  te <- rows$season == s; rec$p[te] <- vr(rows[te, ], RK$r[j], RK$K[j]); rec_pick <- c(rec_pick, paste(RK$r[j], RK$K[j], sep = "/")) }
cat("Recency picks (r/K):", paste(names(table(rec_pick)), table(rec_pick), sep = "×", collapse = " "), "\n")
rec$K <- as.numeric(sub(".*/", "", rec_pick))[match(rec$season, SEAS)]
R <- list(recency = rec, prior_only = rows |> mutate(K = Inf, p = prior), k400 = rows |> mutate(K = 400, p = val(rows, 400)),
          one_k = run(NULL), by_career = run("g_car"), by_age = run("g_age"))
wm <- \(d) sum(d$nr * (d$y - d$p)^2) / sum(d$nr)
cli::cli_h2("Rest-of-season QB EPA/db (opp-adjusted), DEV 2002–15: weighted MSE ×1000 (lower is better)")
tab <- imap_dfr(R, \(d, nm) bind_rows(d |> group_by(bucket) |> summarise(mse = wm(pick(everything())) * 1000) |> mutate(bucket = as.character(bucket)),
                                      tibble(bucket = "all", mse = wm(d) * 1000)) |> mutate(model = nm))
print(tab |> pivot_wider(names_from = bucket, values_from = mse) |> mutate(across(where(is.double), \(x) round(x, 3))), width = 160)
cat("\nK chosen (all seasons) per group:\n")
for (gc in c("g_car", "g_age")) { cat(gc, ": "); for (g in levels(rows[[gc]])) cat(g, "=", pick_k(rows[as.character(rows[[gc]]) == g, ]), " "); cat("\n") }
cat("one K:", pick_k(rows), "\n")
cat("\nBy career group, MSE ×1000 (k400 vs by_career):\n")
print(bind_rows(R$k400 |> mutate(m = "k400"), R$by_career |> mutate(m = "by_career"), R$prior_only |> mutate(m = "prior_only")) |>
        group_by(g_car, m) |> summarise(mse = wm(pick(everything())) * 1000, rows = n(), .groups = "drop") |>
        pivot_wider(names_from = m, values_from = mse) |> mutate(across(where(is.double), \(x) round(x, 3))))
write_parquet(bind_rows(imap(R, \(d, nm) d |> select(qb, season, week, y, nr, p, K) |> mutate(model = nm))),
              file.path(PROJ_ROOT, "data", "processed", "qb_inseason_k_dev.parquet"))
