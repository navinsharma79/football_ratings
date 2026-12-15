# =============================================================================
# 96_home_terms.R
# Game-level home-field terms on top of the adopted blend (user, 2026-12-15;
# backlog items 11-12). xEPA and the preseason rating are unchanged.
#   margin ~ [pre, pre·h, xepa, xepa·h, qbv, qbc, home] + terms
# Terms, all from the home team's side and 0 at neutral sites:
#   rest   rest-day difference, capped at ±7, weeks 2+ (R/52: rest/travel/division
#          together hurt week 1)
#   west   Pacific-time visitor in an East/Central stadium, kickoff 1pm ET or earlier
#   cold   (60F − normal temperature)/10 for an outdoor stadium in that month;
#          normals from the other DEV seasons, so it is known before the game.
#          Linear, so a hot stadium gets a smaller home edge. Indoors 0.
#   div    division game (a smaller home edge expected)
#   loud3  PIT, GB, SEA at home: named by the user before seeing their numbers,
#          though their reputations were partly earned in these same seasons
# Terms are scaled to sd 1 and ridge-penalized; lambda by inner LOSO, outer LOSO
# 2003-15. Base columns are unpenalized; K per held-out season is the adopted
# blend's own inner-LOSO pick (with the pass/run/other xEPA: 16, but 8 in 2011-14).
# Screening note: rest, west, cold and div were chosen after looking at about 20
# splits of our DEV misses, so their DEV gains are somewhat flattering.
# Output: data/processed/home_terms_dev.parquet
# =============================================================================

options(home_terms = FALSE)   # blend without the 2026-12-15 home-field terms, as run
options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
G$pre <- stageA(c("p_xepa", "p2_tot", "qbp"))$pred
SCH <- read_parquet(file.path(PROJ_ROOT, "data", "external", "nflverse", "schedules", "games_all.parquet")) |>
  filter(season %in% DEV_SEASONS, game_type == "REG") |>
  transmute(game_id, sn = season, stadium_id, location, month = as.integer(substr(gameday, 6, 7)), hr = as.integer(substr(gametime, 1, 2)),
            roof, temp, home_rest, away_rest, div_game)
G <- G |> left_join(SCH, by = "game_id"); stopifnot(!anyNA(G$stadium_id), all(G$season == G$sn))

PAC <- c("SEA", "SF", "OAK", "LV", "SD", "LAC"); MTN <- c("DEN", "ARI")   # the Rams are in St. Louis (Central) in DEV
hm <- as.numeric(G$location == "Home")
indoor <- SCH |> group_by(stadium_id, sn) |> summarise(ind = mean(roof %in% c("dome", "closed")) > .5, .groups = "drop")
G <- G |> left_join(indoor, by = c("stadium_id", "season" = "sn"))
norm_temp <- function(i) {                             # stadium-month mean from other seasons; else month mean
  o <- SCH |> filter(sn != G$season[i], roof %in% c("outdoors", "open"), month == G$month[i], !is.na(temp))
  x <- o$temp[o$stadium_id == G$stadium_id[i]]; if (length(x) >= 3) mean(x) else mean(o$temp) }
G$ntemp <- NA_real_; iw <- which(!G$ind & hm == 1); key <- paste(G$season, G$stadium_id, G$month)[iw]
u <- iw[!duplicated(key)]; G$ntemp[iw] <- map_dbl(u, norm_temp)[match(key, key[!duplicated(key)])]
G$rest <- hm * pmax(pmin(G$home_rest - G$away_rest, 7), -7) * (G$week >= 2)
G$west <- hm * (G$away_team %in% PAC & !(G$home_team %in% c(PAC, MTN)) & G$hr <= 13)
G$cold <- coalesce((60 - G$ntemp) / 10, 0)
G$div  <- hm * G$div_game
G$loud3 <- hm * (G$home_team %in% c("PIT", "GB", "SEA"))
TERMS <- c("rest", "west", "cold", "div", "loud3")
print(G |> summarise(across(all_of(TERMS), list(mean = mean, sd = sd, nonzero = \(x) sum(x != 0)))) |> pivot_longer(everything(), names_to = c("term", ".value"), names_sep = "_"))

xb <- function(K) { h <- K / (K + G$n); cbind(pre = G$pre, pre_h = G$pre * h, xepa = G$xepa, xepa_h = G$xepa * h, qbv = G$qbv, qbc = G$qbc, home = G$home) }
KP <- map_dbl(SEAS |> set_names(), \(s) { tr <- G$season != s      # same rule as stageB_smooth
  FADE_KS[which.max(map_dbl(FADE_KS, \(K) { X <- xb(K); mean(map_dbl(setdiff(SEAS, s), \(i) { a <- tr & G$season != i; b <- G$season == i
    cor(X[b, ] %*% lm.fit(X[a, ], G$margin[a])$coefficients, G$margin[b]) })) }))] })
cat("fade K by held-out season:", KP, "\n")
XBK <- map(FADE_KS |> set_names(), xb); XB <- XBK[["16"]]
SDT <- map_dbl(TERMS |> set_names(), \(v) sd(G[[v]]))
XT <- sapply(TERMS, \(v) G[[v]] / SDT[[v]])
LAM <- c(0, 30, 100, 300, 1000, 3000, 1e4, 1e5)
rfit <- function(X, y, np, lam) { A <- crossprod(X); d <- c(rep(0, ncol(X) - np), rep(lam, np)); as.vector(solve(A + diag(d, ncol(X)), crossprod(X, y))) }
mse_in <- function(X, np, s, lam) mean(map_dbl(setdiff(SEAS, s), \(i) { a <- !(G$season %in% c(s, i)); b <- G$season == i
  mean((G$margin[b] - X[b, , drop = FALSE] %*% rfit(X[a, ], G$margin[a], np, lam))^2) }))
run <- function(tv) {                                  # held-out prediction without the home constant, as in stageB_smooth
  np <- length(tv); pred <- full <- numeric(nrow(G)); lm <- numeric(0); cf <- list()
  for (s in SEAS) { X <- cbind(XBK[[as.character(KP[[as.character(s)]])]], XT[, tv, drop = FALSE]); l <- if (np) LAM[which.min(map_dbl(LAM, \(l) mse_in(X, np, s, l)))] else 0
    tr <- G$season != s; b <- rfit(X[tr, ], G$margin[tr], np, l); k <- colnames(X) != "home"
    pred[!tr] <- X[!tr, k] %*% b[k]; full[!tr] <- X[!tr, ] %*% b; lm <- c(lm, l); cf[[as.character(s)]] <- setNames(b, colnames(X)) }
  list(pred = pred, full = full, lam = lm, cf = do.call(rbind, cf)) }
VAR <- list(base = character(0), rest = "rest", west = "west", cold = "cold", div = "div", loud3 = "loud3",
            four = c("rest", "west", "cold", "div"), five = TERMS)
RS <- map(VAR, run)
stopifnot(max(abs(RS$base$pred - stageB_smooth(G$pre))) < 1e-6)
for (v in names(VAR)) G[[paste0("p_", v)]] <- RS[[v]]$pred

cli::cli_h2("Weights in points per unit (median over folds) and lambda picked")
cat(sprintf("home constant, base model: %.2f\n", median(RS$base$cf[, "home"])))
for (v in names(VAR)[-1]) { m <- apply(RS[[v]]$cf, 2, median); cat(sprintf("%-6s home %.2f | %s | lambda %s\n", v, m["home"],
  paste(VAR[[v]], sprintf("%+.2f", m[VAR[[v]]] / SDT[VAR[[v]]]), collapse = "  "), paste(RS[[v]]$lam, collapse = " "))) }
cli::cli_h2("Unpenalized joint fit, all seasons (points per unit)")
jf <- lm(G$margin ~ 0 + XB + as.matrix(G[, TERMS])); z <- summary(jf)$coefficients; rownames(z) <- sub("^XB|^as.matrix\\(G\\[, TERMS\\]\\)", "", rownames(z)); print(round(z, 3))

sc <- make_scorer(G, all_label = "1-17"); pv <- paste0("p_", names(VAR))
cli::cli_h2("Held-out r, DEV 2003-15, rest games out")
print(sc$wide(bind_rows(map_dfr(pv, sc$summ), sc$summ("spread_line"))), width = 200)
cli::cli_h2("2009-15")
print(sc$wide(bind_rows(map_dfr(c("p_base", "p_four", "p_five"), \(v) sc$summ(v, nf_seasons, v)), sc$summ("nfelo_live", nf_seasons, "nfelo"), sc$summ("spread_line", nf_seasons, "spread"))), width = 200)
cli::cli_h2("Change vs the blend")
PR <- bind_rows(map(setdiff(pv, "p_base"), \(v) sc$pair(v, "p_base"))); print(PR |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
cli::cli_h2("Squared error: change vs the blend by season (negative = better)")
for (v in names(VAR)[-1]) { d <- tapply((G$margin - RS[[v]]$full)^2 - (G$margin - RS$base$full)^2, G$season, mean)
  cat(sprintf("%-6s MSE %+.3f (se %.3f), better in %d of %d seasons; RMSE %.3f vs %.3f\n", v, mean(d), sd(d) / sqrt(length(d)), sum(d < 0), length(d),
              sqrt(mean((G$margin - RS[[v]]$full)^2)), sqrt(mean((G$margin - RS$base$full)^2)))) }
write_parquet(PR, file.path(PROJ_ROOT, "data", "processed", "home_terms_dev.parquet"))
