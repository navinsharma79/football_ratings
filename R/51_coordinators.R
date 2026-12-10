# =============================================================================
# 51_coordinators.R
# Coordinator changes in the preseason model (user plan, 2026-12-09).
# Data: the user's PFR scrape (data/external/coaching, gitignored; built by
# R/ext_coaching.R). Week-1 OC / DC per team-season; PFR ids from the raw
# file. Read only through 2015 (VAL coaching rows are never touched).
# Theory (declared before the run):
#   reg   a new coordinator changes scheme, play calling and often personnel
#         fit, so last season's unit rating carries over less: new_oc × p_off,
#         new_dc × p_def (extra regression of that unit). Defense scheme
#         changes (4-3 / 3-4) are the bigger shock, so the DC term may be larger.
#   new   main effects new_oc, new_dc: coordinators are fired after bad units,
#         which the rating's regression already prices; tests whether a change
#         itself helps or hurts beyond that.
#   trk   coordinator quality: a new coordinator who ran the same unit elsewhere
#         in s−3..s−1 brings that unit's rating (minus his new team's own s−1
#         unit rating); 0 for first-time coordinators and for continuity.
#         All ratings rebuilt with BETA[[s]] (never fitted on s).
#   staff reg + PFR head-coach change × p_tot (R/47's hc term, PFR source).
# "New" = week-1 coordinator in s is not among the coordinators PFR lists for
# that franchise in s−1 (robust to the order of mid-season changes).
# Output: data/processed/coordinators_dev.parquet
# =============================================================================

options(preseason_lib = TRUE)
source(file.path(Sys.getenv("FOOTBALL_RATINGS_ROOT", "/home/sb/football_ratings"), "R", "46_preseason_last.R"))
CO <- file.path(PROJ_ROOT, "data", "external", "coaching")
source(file.path(PROJ_ROOT, "R", "_split.R")); LAST <- max(DEV_SEASONS)
fix_team <- \(x) recode(x, OAK = "LV", SD = "LAC", STL = "LA", JAC = "JAX")

raw <- read.delim(file.path(CO, "pfr_coaches_raw.tsv"), quote = "", colClasses = "character", na.strings = character()) |>
  mutate(code = sub("_\\d+$", "", key), season = as.integer(sub("^.*_", "", key))) |> filter(status == "200", season <= LAST)
staff <- read_csv(file.path(CO, "coaching_staff.csv"), show_col_types = FALSE) |> filter(season <= LAST) |> mutate(team = fix_team(team))
stopifnot(max(raw$season) <= LAST, max(staff$season) <= LAST)
ppl <- function(s) { if (s == "") return(tibble(name = character(), id = character()))
  m <- map(strsplit(strsplit(s, "|", fixed = TRUE)[[1]], "~", fixed = TRUE), \(x) x[1:2]); tibble(name = map_chr(m, 1), id = map_chr(m, 2)) }
long <- raw |> select(code, season, hc, oc, dc) |> pivot_longer(c(hc, oc, dc), names_to = "role", values_to = "s") |>
  mutate(p = map(s, ppl)) |> select(-s) |> unnest(p) |>
  filter(id != "") |> distinct(code, season, role, id, .keep_all = TRUE)       # PFR's unlinked second "Coach:" line (WAS 2010-13)
# franchise code <-> team: match through the head coach's name on both sides
hc_map <- long |> filter(role == "hc") |> inner_join(staff |> transmute(season, team, name = head_coach), by = c("season", "name")) |> distinct(code, season, team)
stopifnot(!anyDuplicated(hc_map[c("code", "season")]), nrow(hc_map) == nrow(staff))
wk1 <- staff |> left_join(hc_map, by = c("season", "team")) |>
  pivot_longer(c(offensive_coordinator, defensive_coordinator), names_to = "role", values_to = "name") |>
  mutate(role = ifelse(role == "offensive_coordinator", "oc", "dc")) |>
  left_join(long |> filter(role != "hc") |> distinct(code, season, role, name, id), by = c("code", "season", "role", "name"))
cat(sprintf("Week-1 coordinators: %d, without a PFR id: %d\n", sum(!is.na(wk1$name)), sum(!is.na(wk1$name) & is.na(wk1$id))))
prev <- long |> filter(role != "hc") |> group_by(code, season, role) |> summarise(prev_ids = list(id), .groups = "drop") |> mutate(season = season + 1)
wk1 <- wk1 |> left_join(prev, by = c("code", "season", "role")) |>
  mutate(new = map2_dbl(id, prev_ids, \(i, p) if (is.na(i) || is.null(p)) NA_real_ else as.numeric(!(i %in% p))))
hc_new <- long |> filter(role == "hc") |> group_by(code, season) |> summarise(ids = list(id), first = id[1], .groups = "drop")
wk1_hc <- staff |> left_join(hc_map, by = c("season", "team")) |> left_join(long |> filter(role == "hc") |> distinct(code, season, name, id), by = c("code", "season", "head_coach" = "name")) |>
  left_join(hc_new |> transmute(code, season = season + 1, prev_ids = ids), by = c("code", "season")) |>
  mutate(new_hc_pfr = map2_dbl(id, prev_ids, \(i, p) if (is.na(i) || is.null(p)) NA_real_ else as.numeric(!(i %in% p))))
NEW <- wk1 |> select(season, team, role, id, new) |> pivot_wider(names_from = role, values_from = c(id, new)) |>
  left_join(wk1_hc |> select(season, team, new_hc_pfr), by = c("season", "team"))
stopifnot(!anyDuplicated(NEW[c("season", "team")]))
cat("New OC / DC / HC share, 2003-15:\n")
print(NEW |> filter(season >= 2003) |> summarise(oc = mean(new_oc, na.rm = TRUE), dc = mean(new_dc, na.rm = TRUE), hc = mean(new_hc_pfr, na.rm = TRUE),
                                                 oc_given_hc = mean(new_oc[new_hc_pfr == 1], na.rm = TRUE), oc_no_hc = mean(new_oc[new_hc_pfr == 0], na.rm = TRUE),
                                                 dc_given_hc = mean(new_dc[new_hc_pfr == 1], na.rm = TRUE), dc_no_hc = mean(new_dc[new_hc_pfr == 0], na.rm = TRUE)) |> round(3))

# --- track record: unit rating the coordinator ran in s−3..s−1 (any team), rebuilt with BETA[[s]] ----------
REC <- map_dfr(SEAS, function(s) {
  ys <- max(min(P$season), s - 3):(s - 1)
  ur <- map_dfr(ys, \(y) parts(y, 1, 99, s) |> mutate(y = y))
  ids <- wk1 |> filter(season %in% ys, !is.na(id)) |> select(y = season, team, role, id) |>
    left_join(ur, by = c("y", "team")) |> mutate(r = ifelse(role == "oc", off, def)) |> filter(!is.na(r))
  cur <- NEW |> filter(season == s)
  map_dfr(c("oc", "dc"), function(rl) {
    h <- ids |> filter(role == rl) |> group_by(id) |> slice_max(y, n = 1, with_ties = FALSE) |> ungroup()
    cur |> transmute(season, team, role = rl, id = .data[[paste0("id_", rl)]], new = .data[[paste0("new_", rl)]]) |>
      left_join(h |> select(id, rec = r, rec_y = y, rec_team = team), by = "id") |>
      mutate(rec = ifelse(!is.na(rec_team) & rec_team == team, NA, rec))          # own team in s−2/s−3: continuity, not a record
  })
})
cat(sprintf("New coordinators with a record in s−3..s−1: OC %d of %d, DC %d of %d\n",
            sum(REC$role == "oc" & REC$new == 1 & !is.na(REC$rec), na.rm = TRUE), sum(REC$role == "oc" & REC$new == 1, na.rm = TRUE),
            sum(REC$role == "dc" & REC$new == 1 & !is.na(REC$rec), na.rm = TRUE), sum(REC$role == "dc" & REC$new == 1, na.rm = TRUE)))

FEAT <- REC |> select(season, team, role, new, rec) |> pivot_wider(names_from = role, values_from = c(new, rec)) |>
  left_join(NEW |> select(season, team, new_hc = new_hc_pfr), by = c("season", "team")) |>
  left_join(PRI |> select(season, team, p_off, p_def, p_tot), by = c("season", "team")) |>
  mutate(across(c(new_oc, new_dc, new_hc), \(v) coalesce(v, 0)), across(c(p_off, p_def, p_tot), \(v) coalesce(v, 0)),
         oc_x = new_oc * p_off, dc_x = new_dc * p_def, hc_x = new_hc * p_tot,
         trk_off = ifelse(new_oc == 1 & !is.na(rec_oc), rec_oc - p_off, 0), trk_def = ifelse(new_dc == 1 & !is.na(rec_dc), rec_dc - p_def, 0))
stopifnot(nrow(FEAT) == nrow(PRI))

# does a new coordinator make the unit regress more? year-to-year slope by group
yy <- FEAT |> left_join(PRI |> transmute(season = season - 1, team, nxt_off = p_off, nxt_def = p_def), by = c("season", "team")) |> filter(!is.na(nxt_off))
sl <- function(x, y) unname(coef(lm(y ~ x))[2])
cat(sprintf("Unit carry-over slope (this season's unit rating on last season's): offense same OC %.2f (n %d) vs new OC %.2f (n %d); defense same DC %.2f (n %d) vs new DC %.2f (n %d)\n",
            with(yy[yy$new_oc == 0, ], sl(p_off, nxt_off)), sum(yy$new_oc == 0), with(yy[yy$new_oc == 1, ], sl(p_off, nxt_off)), sum(yy$new_oc == 1),
            with(yy[yy$new_dc == 0, ], sl(p_def, nxt_def)), sum(yy$new_dc == 0), with(yy[yy$new_dc == 1, ], sl(p_def, nxt_def)), sum(yy$new_dc == 1)))
cat(sprintf("Total carry-over slope: same HC %.2f (n %d) vs new HC %.2f (n %d)\n", with(yy[yy$new_hc == 0, ], sl(p_tot, nxt_off + nxt_def)), sum(yy$new_hc == 0),
            with(yy[yy$new_hc == 1, ], sl(p_tot, nxt_off + nxt_def)), sum(yy$new_hc == 1)))
cat(sprintf("Track record: partial slope of this season's unit on (record − own), given own: offense %.2f (n %d), defense %.2f (n %d)\n",
            coef(lm(nxt_off ~ p_off + trk_off, yy))["trk_off"], sum(yy$trk_off != 0), coef(lm(nxt_def ~ p_def + trk_def, yy))["trk_def"], sum(yy$trk_def != 0)))

# --- stage A / B (smooth fade) ----------------------------------------------------------------------------
difF <- function(v) { h <- G |> select(season, team = home_team) |> left_join(FEAT, by = c("season", "team")); a <- G |> select(season, team = away_team) |> left_join(FEAT, by = c("season", "team"))
  coalesce(h[[v]], 0) - coalesce(a[[v]], 0) }
FV <- c("new_oc", "new_dc", "new_hc", "oc_x", "dc_x", "hc_x", "trk_off", "trk_def")
for (v in FV) G[[paste0("f_", v)]] <- difF(v)
B2 <- c("p_xepa", "p2_tot", "qbp")
SPECS <- list(base = B2, reg = c(B2, "f_oc_x", "f_dc_x"), new = c(B2, "f_new_oc", "f_new_dc"), trk = c(B2, "f_trk_off", "f_trk_def"),
              staff = c(B2, "f_oc_x", "f_dc_x", "f_hc_x"),
              # follow-up (user, 2026-12-10): head coach alone (PFR), and is new_oc a head-coach proxy?
              hc = c(B2, "f_new_hc", "f_hc_x"), hc_new = c(B2, "f_new_hc"), oc = c(B2, "f_new_oc"), oc_hc = c(B2, "f_new_oc", "f_new_hc"))
stopifnot(!any(c(names(SPECS), paste0("pre_", names(SPECS))) %in% names(G)))
FA <- map(SPECS, stageA)
cli::cli_h2("Stage A coefficients, all seasons")
for (n in names(FA)) cat(sprintf("%-6s %s\n", n, paste(names(FA[[n]]$coef), FA[[n]]$coef, sep = "=", collapse = " ")))
for (n in names(SPECS)) { G[[paste0("pre_", n)]] <- FA[[n]]$pred; G[[n]] <- stageB_smooth(FA[[n]]$pred) }
sc <- make_scorer(G, all_label = "1-17"); sc2 <- make_scorer(G |> filter(week >= 2), all_label = "2-17")
cli::cli_h1("Coordinator changes, DEV 2003-15 (games {nrow(G)})")
print(sc$wide(bind_rows(map_dfr(c(paste0("pre_", names(SPECS)), names(SPECS)), sc$summ), sc$summ("nfelo_live", nf_seasons, "nfelo_live (2009-15)"))), width = 200)
pairs <- bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc$pair(paste0("pre_", n), "pre_base")), map(setdiff(names(SPECS), "base"), \(n) sc$pair(n, "base")))
print(pairs |> filter(bucket %in% c("1", "2-4", "5-8", "1-17")) |> mutate(across(where(is.double), \(x) round(x, 4))), n = Inf, width = 200)
print(bind_rows(map(setdiff(names(SPECS), "base"), \(n) sc2$pair(paste0("pre_", n), "pre_base"))) |> filter(bucket == "2-17") |> mutate(across(where(is.double), \(x) round(x, 4))))
write_parquet(FEAT, file.path(PROJ_ROOT, "data", "processed", "coordinators_dev.parquet"))
cli::cli_alert_success("Wrote coordinators_dev.parquet")
