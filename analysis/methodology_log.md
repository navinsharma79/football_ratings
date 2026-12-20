# NFL Ratings Methodology Log

Tracks every modeling decision tested, the result, and the rationale.
Used to revisit decisions as more seasons accumulate.

---

## Validation Framework v2 (2026-12-06) — supersedes v1 below

**Project objective:** one number for team quality, built from offense, defense and
special teams components, that predicts future **point margin per game** better than
other public ratings (rbsdm, DVOA, nfelo, Sumer Sports).

**Two-stage evaluation:**
1. *Stability:* each metric over the train games predicts its own holdout version.
2. *Point-margin test:* each metric is converted to points/game and scored against
   holdout point margin per game. This is the headline and the common ground for
   comparing external systems.

**Season split (60/20/20, chronological, whole seasons):**

| Set | Seasons | Team-seasons | Use |
|---|---|---|---|
| DEV | 2001–2015 | 479 | All experimentation |
| VAL | 2016–2020 | ~160 | Baseline + best DEV variant only, opt-in (`RUN_VAL=1`) |
| TEST | 2021–2025 | ~160 | Locked; not loaded by `06_validation.R` |

Caveat: v1 results below averaged over 2010–2025, so the TEST seasons have been
looked at before. Accepted as minor contamination; locked strictly from here on.

**Within-season split (game-based):** holdout = each team's last 4 regular-season
games (12/4 in 16-game seasons, 13/4 in 17-game seasons). A game enters the training
fit only if it is a train game for both teams. v1's weeks 1–13 → 14–17 split dropped
week 18 from 2021 on and gave teams 12 or 13 train games depending on bye timing.

**Significance:** stratified bootstrap (teams resampled within season, same resample
for every variant, 2000 reps) gives a paired 95% CI on each variant's delta vs baseline.

**Leakage fix:** fumble/sack/INT normalization constants are now computed from DEV only
(previously 2010–2025).

**Data fix:** nflverse `special_teams_play` is 0 for all plays in 2003–04 and for all
field goals from 2005 on. `01_ingest.R` now also assigns `phase = "special_teams"` by
`play_type`. Affected `pbp_st` in `03_opp_adjustments.R` and `06_validation.R`.

### v2 DEV baseline (2001–2015)

| Metric | Baseline (opp-adj) | Raw EPA | Best variant (Δ, 95% CI) |
|---|---|---|---|
| Offense → holdout off EPA/play | 0.549 | 0.556 | `ot_excl` +0.003 [−0.001, +0.006] |
| Defense → holdout def EPA/play | 0.313 | 0.273 | `fs_ema` +0.012 [−0.006, +0.031] |
| Net (off+def) → holdout margin/game | **0.476** | 0.457 | `ema_soft` +0.003 [−0.006, +0.011] |

Naive benchmark: train point margin → holdout point margin, r = 0.462.

**Takeaways:**
- No feature variant has a CI excluding zero. The v1 gains (+0.002 to +0.011) were
  within noise. `fum_sack` on defense is +0.009 with p(Δ>0) = 0.875: suggestive only.
- Opponent adjustment helps defense clearly (+0.040, CI excludes zero) and net margin
  prediction (+0.019). For offense alone raw EPA scores slightly higher, possibly
  because the holdout target is itself unadjusted.
- `down3_x2` hurts margin prediction (−0.016, p(Δ>0) = 0.036): weak evidence against
  upweighting late downs.
- Net EPA beats train point margin by 0.014 r (not yet bootstrapped).

**Next:** component cells (pass/run × red zone/not × early/late down, offense and
defense) plus 7 ST components, each with a stability test; then a point-margin
conversion with play-share weights vs. penalized fitted weights; pace via
drives/game × net EPA/drive.

### Component stability (2026-12-06, `R/07_components.R`, DEV 2001–2015)

Cells: pass/rush × red zone (yardline_100 ≤ 20) / field × early (1st–2nd) / late
(3rd–4th) downs, plus their groups. Train metric is opponent-adjusted (two-way FE on
train games, no ridge). `r_self` = train → same metric in holdout; `r_side` = train →
holdout overall off/def EPA/play; `r_margin` = train → holdout margin/game.
Full table incl. bootstrap CIs: `data/processed/component_stability_dev.parquet`.

| Offense | n/team | r_self | r_side | r_margin |
|---|---|---|---|---|
| all | 749 | 0.543 | 0.543 | 0.421 |
| pass | 445 | 0.500 | 0.516 | 0.424 |
| rush | 304 | 0.316 | 0.369 | 0.241 |
| early | 579 | 0.416 | 0.479 | 0.372 |
| late | 170 | 0.347 | 0.443 | 0.340 |
| red zone | 104 | 0.190 | 0.356 | 0.264 |

| Defense | n/team | r_self | r_side | r_margin |
|---|---|---|---|---|
| all | 749 | 0.307 | 0.307 | 0.226 |
| pass | 445 | 0.206 | 0.259 | 0.209 |
| rush | 304 | 0.270 | 0.259 | 0.182 |
| late | 170 | 0.155 | 0.234 | 0.142 |
| red zone | 104 | 0.060 | 0.199 | 0.128 |

| Special teams (raw) | n/team | r_self | r_margin |
|---|---|---|---|
| punt gross yds vs exp | 56 | 0.461 | −0.029 |
| KO touchback rate | 58 | 0.439 | −0.021 |
| punt coverage EPA | 57 | 0.193 | −0.002 |
| punt net (04 metric) | 56 | 0.176 | 0.063 |
| punt return EPA | 22 | 0.128 | 0.032 |
| KO return EPA | 43 | 0.126 | 0.074 |
| KO coverage EPA | 43 | 0.097 | 0.064 |
| FG pts vs exp | 23 | 0.027 | −0.031 |

**Takeaways:**
- `r_self` understates small cells because their holdout versions are tiny (RZ holdout
  ≈ 35 plays/team). `r_side` is the fairer usefulness test.
- Late-down and red-zone plays carry more information per play than early/field plays
  (late: r_side 0.443 on 170 plays vs early 0.479 on 579). Supports upweighting them
  relative to play share.
- Pass offense alone ≈ all offense for margin (0.424 vs 0.421).
- Rush defense is more stable than pass defense (0.270 vs 0.206).
- `rush_rz_late` (8 plays/team) and defensive RZ cells are noise: merge RZ across downs.
- ST splits: punter distance and KO touchback rate are very stable (real skill) but
  don't predict margin; coverage/returns are weakly stable with weak margin signal.
  FG accuracy is noise at 23 attempts. ST's true margin effect is small relative to
  4-game noise, so test it jointly in the margin model, not one at a time.
- `04_special_teams.R`'s punt metric conditions on kick distance, so it measures
  return yards allowed (coverage), not the punter. Gross yards vs expected is the
  punter metric.

### nfelo wEPA replication (2026-12-06, `R/08_wepa.R`, DEV 2001–2015)

Source: github.com/greerreNFL/wepa_v2 (`calculate_wepa.py`, all-time weights held
fixed). Multiplicative per-play weights on all plays with EPA, separate offense /
defense sets, ±10 cap, net = Σ off − Σ opp off (def-weighted) per game, no opponent
adjustment. Those weights were tuned on 1999–2019, which overlaps DEV, so wEPA's
numbers here are likely flattered. Requires `wp` and `qb_dropback` (added to ingest).

r with holdout margin/game; Δ vs plain EPA per game (same plays/aggregation):

| Variant | r | Δ | 95% CI |
|---|---|---|---|
| plain EPA, sum per game | 0.464 | — | — |
| plain EPA, per play (all plays) | 0.462 | −0.002 | [−0.005, +0.002] |
| scrimmage EPA per play (06 raw) | 0.457 | −0.007 | [−0.028, +0.015] |
| train point margin | 0.462 | −0.002 | [−0.005, +0.002] |
| **wEPA (full)** | **0.490** | +0.026 | [−0.002, +0.054] |
| wEPA offense weights only | 0.467 | +0.003 | [−0.012, +0.018] |
| **wEPA defense weights only** | **0.488** | +0.024 | [+0.004, +0.044] |

For reference, our opponent-adjusted baseline (06) is 0.476.

Single defensive weights: ×0.80 on all defense +0.010 [+0.002, +0.019];
3rd-down gains allowed ×0.55 +0.006 [−0.000, +0.012]; FG ×0.15 +0.005;
INT ×0.25 +0.005; others ≈ 0. Single offensive weights: all |Δ| ≤ 0.003.

**Takeaways:**
- wEPA's whole edge comes from the defense side: trust defensive EPA less overall
  (×0.8) and downweight outcomes the defense controls least (3rd-down conversions,
  FGs, INTs). Its offensive weights add nothing on our split.
- Totals per game vs per play barely matters (+0.002): pace is not where the signal is.
- The ×0.8 defense weight is a relative off/def weighting, which the step 3 fitted
  weights estimate directly. The rest are candidate features to stack on our
  opponent-adjusted model.

---

### Step 3: point-margin model and wEPA + opponent adjustment (2026-12-06, `R/09_margin_model.R`)

Two-way FE opponent adjustment per season on the cell features, × plays per
team-game, then ridge to train margin with leave-one-season-out CV.

- Fitted cell weights (pass/rush × field/RZ × early/late, def parts, ST) do not
  beat equal weighting: CV picks the largest λ. Unit weights: offense ≈ 0.76,
  defense ≈ 0.50 relative to raw EPA scale.
- nfelo wEPA weights applied play-level, then opponent-adjusted: **0.501**
  (vs plain opp-adj 0.475). Fitted off/def scale on top (H2): 0.498.

### wEPA weight refit inside the opp-adjusted model (2026-12-06, `R/10_wepa_refit.R`)

Honest test of the nfelo weights (tuned on 1999–2019, overlapping DEV): refit them
by L-BFGS-B on DEV leave-one-season-out, scoring the held-out season.

| Variant | LOSO r | Δ vs plain adj | 95% CI | P(>plain) |
|---|---|---|---|---|
| plain EPA, opp adj | 0.475 | — | — | — |
| nfelo weights (fixed), opp adj | 0.501 | +0.026 | [−0.004, +0.057] | 0.96 |
| refit all 15 weights | 0.481 | +0.006 | [−0.023, +0.033] | 0.65 |
| refit 4 defensive weights (adj, 3rd, FG, INT) | 0.485 | +0.010 | [−0.011, +0.032] | 0.80 |

- Refits land near nfelo on defense (d_adj −0.22..−0.28 ≈ ×0.75; FG → 0; INT ×0.3;
  3rd-down ×0.4) but offense weights flip sign vs nfelo (QB rush, non-2nd-down rush).
  15 free weights on 15 seasons overfit; the fixed nfelo set does best.
- Can't separate "nfelo weights are genuinely good" from "nfelo weights saw DEV".
  The defensive direction is robust across folds. VAL (2016–2020 also inside
  nfelo's tuning window) can't settle it either; only 2021+ could, and that is TEST.
- Working choice: keep the defensive structure (overall def ×~0.8, FG/INT/3rd-down
  downweighting), treat offense weights as unproven.

### DVOA comparison, point-in-time (2026-12-06, `R/ext_dvoa_*.R`, `R/11_dvoa_compare.R`)

Week-13 DVOA snapshots from archived FO pages/articles (season and week verified by
W-L against nflverse records): 2003–2006, 2008, 2010, 2012 in DEV (2006 through
week 12); 2017–18 (VAL) and 2023/2025 (TEST) stored, unscored. Contemporaneous
final articles 2003–2020 (except 2009) pair with them for the last-4 inference
L4 = (final·n_all − wk13·n_first)/n_last per unit (off/def/ST plays from our PBP).

DEV, 7 seasons, 224 team-seasons, r with last-4 margin/game:

| Rating | r | Δ vs week-13 DVOA | 95% CI |
|---|---|---|---|
| week-13 DVOA (total) | 0.474 | — | — |
| week-13 weighted DVOA | 0.481 | +0.007 | [−0.009, +0.024] |
| week-13 DVOA off − def (no ST) | 0.460 | −0.014 | [−0.036, +0.008] |
| our plain EPA, opp adj | 0.458 | −0.017 | [−0.058, +0.027] |
| our EPA + nfelo weights, opp adj | 0.484 | +0.010 | [−0.041, +0.062] |
| our refit def4, opp adj (LOSO) | 0.469 | −0.006 | [−0.055, +0.047] |

- Stage 1: r(week-13 DVOA, inferred last-4 DVOA) = 0.488.
- The inference works: inferred last-4 DVOA vs last-4 margin r = 0.869 (concurrent,
  so this is a check, not a competitor). Contemporaneous final DVOA (contains the
  holdout) r = 0.674.
- Vintage drift: contemporaneous finals vs FO's late-2020 re-run, r 0.93 (2003)
  to 0.99+ (2006+), mean |Δ| 1.3–5 pts. The re-run table is a different formula
  from what was published in 2001–2005.
- DVOA, wDVOA, and our opp-adjusted EPA are statistically tied on this sample. The
  CI on a difference is ±0.05: seven seasons can't separate systems within ~0.03.
  DVOA's ST component adds +0.014 (DVOA total vs off−def), consistent with ST
  mattering at the margin even though our ST components didn't.

---

### Hypothesis program and VAL check (2026-12-06, `R/_harness.R`, `R/13`–`R/20`)

Full detail in `analysis/overnight_log.md`; catalog in `analysis/hypotheses.csv`.

- ~750 ideas/variants catalogued (685 play-level variants of ~75 ideas, ~35
  team-level, 41 backlog needing data we don't have). Screened per idea with
  nested parameter choice, BH q < 0.10, both DEV halves, replication view B.
- No play-level weighting idea survives. Team-level survivors: QB change in the
  holdout, holdout schedule strength. Multi-season QB model (CPOE, aging curve,
  draft prior) adds a value-based QB term.
- Single VAL look (pre-declared in 0ad5715): nfelo EPA + QB model + QB change +
  schedule = 0.605 vs nfelo alone 0.514 and plain 0.485. VAL is now used.
- Like-for-like vs week-13 DVOA on DEV: tied within noise (our best +0.023).

### Game-level metric (2026-12-06, user decision; `R/_harness.R`, `R/21_game_metric.R`, `R/22_qb_leak_check.R`)

**Change.** The primary metric is now game-level: for each target game,
r(R_home − R_away, home margin), within season, averaged over seasons
(`H_METRIC = "game"`, the harness default; `H_METRIC=team` reproduces earlier
results). Target games: view A = every game outside the train set (960 on DEV),
view B = games 9–12 for both teams (925). Bootstrap resamples games within
season; it ignores that each team appears in ~4 target games, so CIs are
somewhat narrow. Stage 2 = LOSO fit margin ~ b·prediction + HFA → RMSE/MAE in points.
Reason: the team metric (rating vs mean last-4 margin) rewards knowing the
holdout opponents; the game metric puts the opponent in the prediction.

**DEV re-baseline (view A; Δ vs plain for bases, vs the same base for add-ons):**

| prediction | r (A) | Δ [95% CI] | r (B) | RMSE pts |
|---|---|---|---|---|
| plain opp-adj EPA | 0.404 | — | 0.356 | 14.3 |
| nfelo opp-adj EPA | 0.422 | +0.018 [−0.004, +0.039] | 0.384 | 14.2 |
| nfelo + holdout schedule | 0.419 | −0.003 | 0.380 | 14.2 |
| nfelo + QB per game (that game's starter: model value, changed-starter flag) | 0.444 | +0.022 [+0.002, +0.041] | 0.389 | 14.1 |
| nfelo + QB holdout averages (as in VAL V5) | 0.456 | +0.034 [+0.011, +0.055] | 0.390 | 14.0 |
| closing spread (market, same games) | 0.457 | +0.035 vs nfelo [+0.002, +0.068] | 0.440 | 13.9 |

Team-metric numbers for the same bases: plain 0.475, nfelo 0.501.
Full-DEV game fits (nfelo): margin = 63·ΔR + 0.83·Δqbv − 2.1·Δ(new starter) + 3.1 home.

**Findings:**
- The schedule term's gain was the metric. Under the game metric it is −0.003.
- QB holdout averages leak future information. Adding a flag known only after
  the game ("next game's starter differs") to the per-game QB terms gains
  +0.019 [+0.002, +0.035] at about −6 points: in-game injuries and benchings
  show up in later starters. The honest pregame QB term is the per-game one
  (+0.022). VAL finalists V4/V5 used holdout averages, so part of their QB
  gain there (+0.038) is this leak; the schedule part (+0.054) is a property
  of the team metric. VAL's honest takeaways: nfelo ≥ plain (ns), QB per-game
  terms help (DEV, +0.02).
- Play-level screen re-run under the game metric (75 ideas × 2 bases, nested
  parameter choice): no survivors; best Δ ≤ +0.010 (`R/16_hyp_nested.R`,
  `hyp_nested_results_game.parquet`).
- Week-13 DVOA on its 7 DEV seasons: DVOA 0.395, plain 0.393, nfelo 0.412
  (+0.016, P(>DVOA) 0.80); with per-game QB terms DVOA 0.416, nfelo 0.429.
- Market gap: nfelo + per-game QB is 0.013 behind the closing line on DEV, and
  the line's edge over nfelo is concentrated in 2001–08 (+0.068) vs 2009–15 (−0.002).

### Per-game QB model (2026-12-06, `R/23_qb_game_model.R`, `R/24_qb_change_defs.R`)

Starter (first dropback QB) value = (current-season EPA + k·prior) / (dropbacks + k),
prior from the year-over-year model (aging, CPOE, draft). Game terms, home − away:
qbv = (starter value − team's train value) × dropbacks/game, and qbc = starter ≠
train-period primary. 168 variants (k 100–6400; current-season history incl. the
starter's earlier target games; opponent-adjusted QB EPA; team vs league
dropbacks/game; extra first-start/rookie-start flags), nested pick per held-out season.

- Stage 1 (starter value vs his EPA/db in that game, ≥10 dropbacks): r 0.335 at
  k 400 with history, 0.318 at the old k 1600; peaks at k 400–800. Opponent
  adjustment ~0 here.
- Nested pick (unanimous, 15/15 seasons, both bases): k 400, history, opponent-
  adjusted, league dropbacks/game, qbc only.

| | r (A) | Δ [95% CI] | r (B) | Δ B |
|---|---|---|---|---|
| nfelo alone | 0.422 | — | 0.384 | — |
| nfelo + old qb_game (k 1600) | 0.444 | +0.022 [+0.002, +0.041] | 0.389 | +0.005 |
| nfelo + per-game QB model | **0.449** | +0.027 [+0.006, +0.047] | 0.402 | +0.018 |
| (vs old qb_game) | | +0.005 [−0.002, +0.012] | | +0.013 |
| closing spread | 0.457 | | 0.440 | |

Same pattern on plain (0.404 → 0.435). RMSE 14.0 points (nfelo).
Full-DEV fit (nfelo): margin = 64·ΔR + 0.87·Δqbv − 2.1·Δqbc + 3.1 home. qbv is in
EPA/game, so ~0.87 points per expected EPA: close to 1, as it should be.
- First-start and rookie-start flags hurt (−0.003 to −0.005 in the variant means).
- QB-change definition (`R/24`): "different from the previous game's starter" or
  "first start of the season" do worse than "not the train-period primary"
  (−0.005 to −0.009, both halves); combining them adds nothing. 24% of
  target team-games have a non-primary starter; the −2 points applies to a
  starter who took over mid-season too, beyond what his EPA value says.

### Non-QB player values (2026-12-06, `R/25_player_value.R`; data: nflverse depth charts 2001–2015, gitignored)

Multi-season value per player (year-over-year model: decayed prior value/game,
age, age², draft pick, rookie; LOSO), blended with this season's train games
(k games), entered per game as Σ value × (present − train presence share),
home − away, on top of nfelo + the per-game QB model. Groups:
- off (RB/WR/TE): EPA above average on rushes and catches. Catches only:
  incomplete-pass receivers are missing in nflverse 2003–2008.
- def: split −EPA of credited sacks, INTs, passes defensed, forced fumbles
  (QB hits/TFL missing 2002–05/2002–08). Present = any credit or tackle.
- OL: pregame depth-chart starters (LT LG C RG RT). Depth charts are a pregame
  view: only 41% of new QB starters show on that week's chart; 2004 is poor (62%
  QB match). Scored as missing regulars, or experience-weighted change.

Year-over-year value/game r: off 0.59, def 0.49. Aging (vs 27, given prior):
off −0.04 at 30, −0.07 at 34; def −0.07 at 30, −0.16 at 34 (EPA/game).

Stage 1 (term → that unit's EPA/play in the game vs train; 1 sd of term):
off +0.006 EPA/play (t ≈ 2), def −0.006 allowed (t ≈ −1.8): right direction,
≈ 0.4 points/game each. OL: missing starters ~0; experience wrong sign (t −2.2).

Stage 2 (game margin, nested over k 2–16, Δ vs nfelo + QB model 0.449):
off −0.002, def 0.000, OL −0.003, all −0.004 (view B ≤ 0). Same on plain.

**Conclusion:** non-QB absences have a real but ~0.4-point effect per unit,
below what 960 DEV games can detect; adding them costs fit noise. Not in the
predictor. Revisit only with better data (snap counts/participation exist from
2012/2016, mostly outside DEV) or a pooled multi-unit prior from the literature.

### Special teams in the game predictor (2026-12-06, `R/26_special_teams.R`)

The harness ratings pool ST plays (106,798 of 627,253: kickoffs, punts, FG, XP)
with scrimmage plays. Tested on top of the per-game QB model, nested over
shrinkage; Δ vs the pooled base + QB (nfelo 0.449, plain 0.435):

| spec | Δ nfelo [95% CI] | Δ plain | Δ B (nfelo) |
|---|---|---|---|
| scrimmage only (ST weight 0) | −0.009 [−0.022, +0.002] | −0.003 | −0.026 |
| scrimmage + ST net term | −0.001 | +0.001 | −0.007 |
| scrimmage + 5 ST components (FG/XP, punt, punt return, KO return, KO coverage) | −0.008 [−0.016, −0.001] | −0.006 | −0.017 |
| … FG/XP replaced by multi-season kicker value | −0.010 | −0.006 | −0.004 |
| pooled + extra ST net term | −0.002 | −0.003 | −0.001 |
| pooled + multi-season kicker value | 0.000 [−0.007, +0.007] | 0.000 | +0.008 |

- ST belongs in the rating, and the pooled opponent adjustment already weights
  it about right: dropping ST hurts, separate weights or components don't help.
- Kicker value (most recent kicker before the game; FG points above expected by
  distance/dome/era + XP above expected; career-decayed, shrunk) adds nothing
  and its coefficient is negative (−1.6 to −2.5 points per point/game). The
  first version used raw FG/XP EPA per attempt; same sign. Not a usable signal.
- The ST shrinkage grid (k plays) never mattered: team features are z-scored
  within season, so uniform shrinkage only rescales.

**Conclusion:** keep ST pooled in the base rating. Predictor unchanged: nfelo
EPA (all plays) + per-game QB model + home.

### College stats for the rookie QB prior (2026-12-06, `R/27_college_qb.R`; CFBD API, raw pulls gitignored)

CFBD season passing stats exist effectively from 2008 (passers: 1998/2001 0,
2004 1, 2006 74, 2008 293, 2010+ full FBS), so only DEV rookie classes
2009–2015 can use them. 88 of 124 NFL QBs with rookie years 2009–2015 matched
by name (86 also by college); 30 rookie seasons and 26 second seasons with
≥50 dropbacks have college stats. 11 API calls used.

Target: NFL EPA/dropback minus the model's draft-based prior (LOSO).
- In-sample, rookie-year residual correlates with last-season college adjusted
  yards/attempt (r 0.47, t 2.8) and completion % (0.40). Leave-one-class-out it
  collapses: r 0.13, RMSE 0.136 vs 0.132 without (worse). Second-year signs flip.
  30 QB-seasons from 6 classes, dominated by a few big rookie years (2012).
- The draft-based prior itself has no skill on rookies: LOSO r −0.05 over 95
  rookie QB-seasons 2002–2015. A rookie × draft-pick term lifts it to 0.09–0.10
  with no RMSE gain (0.1353 → 0.1346).

**Conclusion:** rookie QB seasons are close to unpredictable from draft position
or college passing stats on DEV-sized samples. No change to the QB model. The
per-game QB model's in-season updating (k 400) carries rookies after a few
starts. Revisit only with more classes (TEST-era data stays locked).

## Validation Framework (v1, superseded)

**Design:** within-season train/holdout split  
**Train:** weeks 1–13 of each season  
**Holdout:** weeks 14–17 of each season  
**Primary metric:** Pearson r between train-period adjusted EPA and holdout raw EPA per play  
**Averaged across:** all available seasons (currently 16 seasons: 2010–2025)  
**Seasons used:** 2010–2025 (regular season only)

**Rationale for within-season split over cross-season:**  
Year-to-year roster and coaching changes introduce noise unrelated to measurement quality.  
Holding the team constant (within-season) gives a cleaner test of whether a modeling  
choice improves signal extraction.

**Dependent variable:** holdout raw EPA per play (unfiltered — all valid offense/defense plays)  
This is the most direct measurement of team execution and avoids circularity with any  
play-filtering choices in the train-period metric.

---

## Metric Structure

| Tier | Columns | Description |
|------|---------|-------------|
| Raw | `off_epa_raw`, `def_epa_raw`, `total_raw` | Actual EPA per play — no adjustments. Truly descriptive. |
| Predictive (base) | `off_pred_epa`, `def_pred_epa`, `total_pred` | Opponent-adjusted, all plays, no shrinkage |
| Predictive (optimized) | `off_pass_tuned`, `def_tuned`, `total_pred_opt` | Base + shrinkage + grid-searched composite weights |

**Key design decision (2026-11-28):**  
Raw EPA is the descriptive metric. Everything opponent-adjusted is predictive by nature —  
its validity is tested against future (holdout) performance, not same-season record.  
Trying to call opponent-adjusted EPA "descriptive" creates a conceptual contradiction  
because opponent adjustment is an inference about latent team quality, not a description  
of outcomes.

---

## Baseline Results (2026-11-28)

Train: weeks 1–13 → holdout: weeks 14–17, averaged over 2010–2025.

| Variant | Off r | Def r | Notes |
|---------|-------|-------|-------|
| Raw EPA (no opp adj) | 0.515 | 0.311 | Naive baseline |
| Opp-adjusted, GT included | **0.518** | **0.332** | Current model |
| Opp-adjusted, GT excluded | 0.518 | 0.331 | Old approach |

**Takeaway:** Opponent adjustment helps defense meaningfully (+0.021 r) but barely helps  
offense (+0.003 r). Garbage time exclusion provides no benefit — plays in blowouts carry  
real signal about team quality.

---

## Adjustment Categories — Tests Planned and Completed

---

### 1. Garbage Time

**Question:** Should plays in blowout situations be downweighted or excluded?

**Definition used (historical):**  
Q4 or OT, last 5 minutes, score margin > 28 points.

**Status:** Initial binary test completed. Continuous weighting not yet tested.

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `gt_1.0` — full weight (baseline) | 0.518 | 0.332 | ✅ Tested | **Yes** |
| `gt_binary_excl` — hard exclude (28pt, Q4, 5min) | 0.518 | 0.331 | ✅ Tested | No |
| `gt_0.75` — 75% weight on garbage plays | — | — | Planned | — |
| `gt_0.5` — 50% weight | — | — | Planned | — |
| `gt_0.25` — 25% weight | — | — | Planned | — |
| `gt_continuous` — smooth decay: `exp(-score_diff² / k)` | — | — | Planned | — |
| `gt_margin_17` — same time/quarter, 17pt threshold | — | — | Planned | — |
| `gt_margin_21` — 21pt threshold | — | — | Planned | — |
| `gt_margin_24` — 24pt threshold | — | — | Planned | — |

**Implementation:** Use `weights` argument in `fixest::feols()`.  
**To revisit:** May matter more once play-level calibration is added (see §6).

---

### 2. Fumble Luck Normalization

**Question:** Fumble recovery is ~50% random. Should we normalize for it?

**Core insight:** A fumble lost and a fumble recovered tell us nearly identical things about  
team quality in a predictive context. Actual recovery outcome is largely luck.

**Method:** Replace actual fumble EPA with expected fumble EPA = `(actual_epa × recovery_rate) + (no_fumble_epa × (1 - recovery_rate))`. Effectively, if recovery rate is 50%, the fumble is worth half the actual outcome.

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `fum_none` — actual outcomes (baseline) | 0.518 | 0.332 | ✅ Tested | — |
| `fum_flat_50` — 50/50 recovery, type-specific conditional EPAs | 0.520 | 0.340 | ✅ Tested | — |
| `fum_by_type` — empirical per-type recovery rates | 0.520 | 0.340 | ✅ Tested | **Yes** |

**Result:** Both fumble variants improve the baseline (+0.002 off, +0.008 def). By-type marginally  
better on defense; identical offense. `fum_by_type` is the winner.

**Method:** Replace actual EPA on fumble plays with expected EPA:  
`expected_epa = epa_saved × p_recover + epa_lost × (1 - p_recover)`  
Applied regardless of actual outcome — the fumble act is penalized, not the recovery luck.

**Fumble types and constants (from full 2010–2025, 10,723 plays):**

| Type | n | p_recover | epa_saved | epa_lost | expected_epa |
|---|---|---|---|---|---|
| rush_carry | 3,579 | 56.4% | -0.685 | -4.280 | -2.252 |
| sack_strip | 2,782 | 48.1% | -1.250 | -4.450 | -2.910 |
| pass_reception | 2,189 | 47.6% | +0.484 | -3.420 | -1.562 |
| qb_scramble | 184 | 56.5% | +0.233 | -3.210 | -1.264 |

Year-to-year r(fumble_lost_rate) = **0.085** — confirms recovery is random noise.

**To revisit:** More seasons = more stable per-type recovery rates. Special teams  
fumbles (punt/kick return) handled separately in ST model.

---

### 3. Interception Regression

**Question:** Some INTs are essentially random (Hail Marys, end-of-half heaves). Should we  
normalize for INT luck the same way we normalize for fumble luck?

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `int_none` — actual outcomes (baseline) | 0.518 | 0.332 | ✅ Baseline | — |
| `int_flat_regress` — regress all INT EPA toward league mean | — | — | Planned | — |
| `int_excl_desperation` — strip end-of-half / trailing-late throws | — | — | Planned | — |
| `int_by_down_distance` — different regression by down/distance | — | — | Planned | — |

---

### 4. Play-Level EPA Calibration

**Question:** EPA is non-linear in field position. A breakaway run from your own 20 generates  
more EPA than the identical breakaway from your own 40, purely because starting expected  
points are lower. This over-values big plays that happen to start in worse field position  
and under-values the same quality plays from better field position.

**Also tested:** (a) diminishing returns on run length (a 30-yard run no more predictive  
than a 20-yard run), (b) air yards vs. YAC separation, (c) sack distance normalization,  
(d) interception normalization using completion probability.

**Key finding — YAC is predictive:** Discounting the YAC component of pass EPA hurts  
predictiveness significantly. YAC reflects receiver quality, scheme, and OL run-after-contact  
that genuinely repeats at the team level. It is NOT noise.

**Key finding — Rush capping: null:** Hard-capping rush EPA at ±3/4/5 had no meaningful  
effect. EPA already builds in field-position weighting that implicitly handles diminishing  
returns — a breakaway from your own 5 generates less EPA than the same run from midfield.

**Data:** `air_epa`, `yac_epa`, `xyac_epa` are pre-computed in nflfastR and available for  
all 16 seasons (2010–2025). `cp` (completion probability) is also available for all 16 seasons.

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `play_actual` — raw EPA (baseline) | 0.518 | 0.332 | ✅ Tested | — |
| `rush_cap_3` — cap rush EPA at ±3 | 0.518 | 0.334 | ✅ Tested | No |
| `rush_cap_4` — cap rush EPA at ±4 | 0.517 | 0.333 | ✅ Tested | No |
| `rush_cap_5` — cap rush EPA at ±5 | 0.518 | 0.333 | ✅ Tested | No |
| `sack_norm` — normalize sack EPA to avg (-1.45) | 0.515 | 0.340 | ✅ Tested | Def only |
| `int_cp` — blend INT EPA with expected via cp | 0.512 | 0.335 | ✅ Tested | No |
| `yac_disc_50` — discount YAC by 50% | 0.472 | 0.307 | ✅ Tested | No |
| `yac_expected` — replace YAC with xyac_epa | 0.328 | 0.241 | ✅ Tested | No |
| `yac_disc_0` — air yards only | 0.306 | 0.198 | ✅ Tested | No |

**Combined: fum_type + sack_norm:**
| Variant | Off r | Def r | Off Δ | Def Δ |
|---------|-------|-------|-------|-------|
| `fum_sack` — fumble by-type + sack norm | 0.516 | **0.343** | −0.002 | **+0.011** |

**Effect decomposition:**

| Component | Off Δ | Def Δ | Why |
|-----------|-------|-------|-----|
| Fumble luck normalization | +0.003 | +0.008 | Recovery is ~50% random; normalizing removes noise for both sides |
| Sack depth normalization | −0.002 | +0.007 | Depth = offensive signal (QB/OL quality); removing it hurts offense, helps defense |

**Decision — split treatment (implemented 2026-11-28):**  
Run separate EPA transformations for offense and defense models:
- **Offense** (`epa_off`): fumble luck removed, sack depth **kept** → Off 0.520 (+0.003)  
- **Defense** (`epa_def`): fumble luck removed, sack depth **normalized to −1.45** → Def 0.343 (+0.011)

This is the optimal combination. `feols` fits two-way FEs simultaneously, but nothing  
prevents using different dependent variables for offense vs. defense extraction —  
`03_opp_adjustments.R` now runs four models per season: `mod_pass_off`, `mod_pass_def`,  
`mod_rush_off`, `mod_rush_def`. Offense FEs come from `_off` models; defense FEs from `_def`.

**Sack EPA constants (from 2010–2025):** mean sack EPA = −1.45. Applied to non-fumble  
sacks for defense only: sack happened = same defensive signal regardless of how many  
yards the QB was driven back.

**Note on YAC:** This is a meaningful finding worth documenting. Future work might test  
whether *individual* YAC metrics (broken tackle rate, scheme-based YAC models) can further  
separate skill from luck within the YAC component.

---

### 5. Score Differential Continuous Weighting

**Question:** Generalization of garbage time — should all plays be weighted by how  
competitive the game state is, not just extreme blowout situations?

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `sd_none` — equal weight (baseline) | 0.518 | 0.332 | ✅ Baseline | — |
| `sd_soft` — weight = `1 / (1 + abs(score_diff) / 14)` | — | — | Planned | — |
| `sd_wpa_proxy` — weight by win probability at snap | — | — | Planned | — |

---

### 6. Down/Distance Weighting

**Question:** Are some downs more informative about team quality than others?  
3rd down conversion is often cited as a leading indicator.

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `down_equal` — equal weight (baseline) | 0.518 | 0.332 | ✅ Baseline | — |
| `down_3rd_up` — 2× weight on 3rd down | — | — | Planned | — |
| `down_no_1st` — 0.5× weight on 1st down | — | — | Planned | — |

---

### 7. Penalty Play Handling

**Question:** Defensive penalties (DPI, holding) inflate offensive EPA in ways that  
may not repeat. Should penalty-driven plays be downweighted?

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `pen_keep` — keep all (baseline) | 0.518 | 0.332 | ✅ Baseline | — |
| `pen_exclude` — exclude plays where primary event is a penalty | — | — | Planned | — |
| `pen_half` — 0.5× weight on penalty plays | — | — | Planned | — |

---

### 8. Shrinkage Calibration

**Question:** Ridge shrinkage constants (k) currently calibrated from year-to-year  
autocorrelation. Would k values optimized directly on the within-season holdout perform better?

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `shrink_ytoy` — k from YtoY persistence (current) | 0.518 | 0.332 | ✅ Baseline | — |
| `shrink_holdout` — k from holdout optimization | — | — | Planned | — |
| `shrink_sweep` — sweep k per component | — | — | Planned | — |

---

### 9. Composite Weighting

**Question:** Are the grid-searched pass/rush/def/ST weights optimal?

| Variant | Off r | Def r | Status | Winner? |
|---------|-------|-------|--------|---------|
| `weights_current` — grid search result | 0.518 | 0.332 | ✅ Baseline | — |
| `weights_pass_only` — pure pass EPA | — | — | Planned | — |
| `weights_no_rush` — test if rush adds anything | — | — | Planned | — |
| `weights_no_st` — test if ST adds anything | — | — | Planned | — |

---

---

### 10. xEPA — Situation-Neutral EPA (Exploratory Analysis, 2026-11-28)

**Question:** Is field-position-stripped EPA (xEPA) more predictive of future team performance
than raw EPA? Can a smooth GAM curve further improve predictiveness over discrete buckets?

**What xEPA is:**  
xEPA is the league-average EPA for plays with the same (phase, down, ydstogo_bin, yards_bin)
across ALL field positions. It answers: "given this exact play outcome on this down/distance,
what EPA would the average team have generated?" — stripping field-position leverage and
leaving pure execution signal.

Formally: for a play with phase p, down d, ydstogo bin y, yards gained bin g:  
`xepa = E[EPA | phase=p, down=d, ydstogo_bin=y, yards_bin=g]` (league-wide average, all field positions)

The complement — `epa − xepa` — is the **field-position premium**: how much more EPA
the play generated than average due to *where* it happened, not what happened.

**Zone analysis (field-position leverage):**  
Computed zone-level holdout correlations (10 field-position zones, own goalline to opp goalline).
In every zone, raw EPA (r_raw) > field-position-normalized EPA (r_norm).

| Zone | Off r_raw | Off r_norm | Δ |
|------|-----------|------------|---|
| own 21–30 | **0.342** | 0.267 | −0.075 |
| own 31–40 | 0.321 | 0.251 | −0.070 |
| opp 41–50 | 0.318 | 0.256 | −0.066 |
| opp 1–10 (red zone) | 0.191 | 0.161 | −0.030 |

Normalization hurts most in mid-own territory; hurts least in the red zone.

**Conclusion from zone analysis:**  
Field position is not noise — it is genuine signal. Teams that consistently operate in
favorable field position earn that field position through sustained drives and turnover
differential. Stripping it out removes real team quality signal.

**xEPA vs. raw EPA — full holdout test:**

| Metric | Off r | Def r | Δ off | Δ def |
|--------|-------|-------|-------|-------|
| Raw EPA | **0.515** | 0.337 | — | — |
| Bucket xEPA | 0.498 | 0.332 | −0.017 | −0.005 |
| Smooth xEPA (GAM) | 0.496 | 0.331 | −0.019 | −0.006 |

**Buckets used:**  
`ydstogo_bin`: 1-3, 4-6, 7-10, 11-15, 16+ (5 bins)  
`yards_bin`: <−5, −5to−2, −1to2, 3-5, 6-8, 9-12, 13-19, 20+ (8 bins)  
Averaged over 2010–2025 regular season, weeks 1–13 → 14–17 holdout.

**GAM smoothing test:**  
Fit `mgcv::gam(epa ~ s(yards_gained, bs="cr", k=12))` within each (down, ydstogo_bin) stratum
using fine yard bins (23 buckets: 1-yard bins from 0–10, 2-yard up to ±4/14, then 3-yard, then 5-yard).
Smooth curves confirm real EPA structure: inflection at first-down threshold (especially sharp on 3rd),
monotone rise on 1st/2nd, negative-to-positive crossover around 4–5 yards on 1st-and-10.

Smoothing **does not improve** predictiveness — smooth xEPA (0.496) ≈ bucket xEPA (0.498).
The gap vs. raw EPA is not an artifact of bucket boundaries; it reflects genuine field-position signal.

**Defense note:**  
xEPA is marginally better than raw EPA for defense (+0.008r for bucket xEPA). This makes
sense: opponents' starting field position is partly driven by special teams luck (opponent
punter quality, return units), which is less repeatable than the defensive coverage and
pressure that shows up in drive outcomes. Field position in front of the defense contains
more noise than field position for the offense.

**Comparison to published work:**  
Football Outsiders DVOA is the closest published precedent — it normalizes each play against
league-average performance in the same down/distance/field-zone situation. DVOA claims to
outpredict raw stats, but those comparisons use win-loss records or points scored as the
outcome, not EPA. No published work directly tests raw EPA vs. situation-neutral EPA for
team-level holdout predictiveness. The finding that raw EPA beats xEPA for offense (but not
defense) appears to be an original empirical result. It runs counter to DVOA's design
philosophy; the reconciliation is that DVOA's field-position adjustment removes signal
that DVOA's designers apparently treated as noise.

**Takeaways for the model:**
- Raw EPA (or opponent-adjusted raw EPA) is the right foundation for the offensive model.
  xEPA for offense would be a step backward.
- For defense, xEPA is marginally better, but the gain is small (+0.008r). Not worth the
  added complexity of maintaining a situation-lookup table in the production pipeline.
- **Do not normalize for field position** anywhere in the ratings pipeline.
- xEPA curves (GAM-smoothed) are a useful diagnostic: they show the EPA structure for
  any down/distance situation. See `analysis/xepa_chart.html` for the interactive visualization.

**Status:** Exploratory analysis complete. No production pipeline changes recommended.

---

## Open Questions / Future Revisits

- **Garbage time threshold:** 28-point margin is very conservative. With more seasons, test  
  whether a lower threshold (17, 21, 24 points) combined with continuous weighting outperforms.
- **Per-type fumble recovery rates:** Need a full-season estimate from 2010–2025. Revisit  
  when we have 20+ seasons to get more stable per-type rates.
- **xEPA for defense (revisit):** xEPA beat raw EPA for defense by +0.008r. The gain is small
  and not worth pipeline complexity today, but worth re-testing if the defense model stalls.
  Mechanically: build a situation lookup from the full dataset and join before aggregation.
- **CPOE vs. xEPA for passes:** CPOE (completion % over expected) is widely available from  
  nflfastR. Could use it directly rather than building from scratch. Unlike the xEPA test,
  CPOE normalizes for target difficulty rather than field position — a different question.
- **Interaction effects:** Some adjustments may interact (e.g., garbage time weighting + play  
  capping). Test individually first, then test combined winner.

---

## Baseline table for xEPA (2026-12-07, `R/28_baseline_table.R`)

**Naming:** from here on, "xEPA" means the new *predictive* per-play metric the user asked for. The
situation-lookup xEPA above is a different, older thing.

**Target:** future margin, i.e. margin in each team's last-4 holdout games, scored with ratings fit on
the earlier games (DEV view A, 960 games, game-level r, averaged within season). The user clarified on
2026-12-07 that the target is future margin, never the margin within the same game. Future EPA
(scrimmage) is kept as a diagnostic only.

**Key finding: EPA over all plays is the score.** The play cache (and so the "plain" base) holds every
play: pass, run, kickoff, punt, FG, PAT, no_play, kneel. Summed over a game, EPA telescopes to points:
per game, r(Σ net EPA, margin) = 0.999 and r(net EPA/play, margin) = 0.991. So the plain base is
opponent-adjusted margin per play. The plain and SRS ratings correlate at 0.997 and score the same
(0.404). xEPA's job is to reweight plays toward what repeats; the bar is SRS margin, 0.404.

| rating (view A) | seasons | r future margin | r future scrimmage EPA |
|---|---|---|---|
| plain EPA, all plays | 15 | 0.404 | 0.385 |
| plain EPA, scrimmage only | 15 | 0.402 | 0.403 |
| nfelo-weighted EPA | 15 | 0.422 | 0.412 |
| margin, raw / opp-adjusted (SRS) | 15 | 0.389 / 0.404 | 0.372 / 0.383 |
| ours: nfelo EPA + QB model (k400, hist, oppadj, lg dbpg) | 15 | 0.449 | 0.445 |
| closing spread | 15 | 0.457 | 0.456 |
| nfelo published, live (nfelo_dif_base) | 7 (2009–15) | 0.455 | 0.452 |
| nfelo published, live Elo only | 7 | 0.415 | 0.414 |
| nfelo published, frozen at the train cutoff | 7 | 0.394 | 0.392 |
| DVOA week 13 | 7 (2003–06, 08, 10, 12) | 0.395 | 0.379 |

Pairwise, on shared seasons, Δr [95% CI]:
- nfelo EPA vs SRS margin: +0.018 [−0.004, +0.039]. These weights are the only thing so far that beats margin.
- Ours (frozen nfelo EPA) vs nfelo frozen Elo: +0.069 [+0.028, +0.112].
- nfelo's live gain splits into two parts: Elo updates through the holdout window +0.021 [+0.002, +0.040], and
  per-game modifiers (mainly the QB adjustment) +0.040 [+0.014, +0.062].
- Ours_best vs nfelo live: +0.019 [−0.021, +0.061], p = 0.14. Vs DVOA: +0.040 [−0.010, +0.089].

nfelo data: `output_data/nfelo_games.csv` from github.com/greerreNFL/nfelo, kept in
`data/external/nfelo/` (gitignored). It uses LAR/LAC game_ids, mapped to STL/SD; `nfelo_dif_*_open/close`
blend in the market and are not used. Unverified: whether nfelo's Elo update itself uses market lines.

**Matrix (`baseline_matrix_dev.parquet`): r with "itself" / future margin / holdout closing line.** "Itself" is
the same metric in each holdout game, home − away. For DVOA it is team level: r(wk13, inferred last-4 DVOA).

| rating | itself | future margin | holdout line |
|---|---|---|---|
| plain EPA, all plays | 0.401 | 0.404 | 0.831 |
| plain EPA, scrimmage | 0.403 | 0.402 | 0.837 |
| nfelo-weighted EPA | 0.450 | 0.422 | 0.828 |
| margin raw / SRS | 0.389 / 0.404 | 0.389 / 0.404 | 0.830 / 0.833 |
| ours_best | — | 0.449 | 0.862 |
| nfelo live / live Elo / frozen (7 seasons) | — | 0.455 / 0.415 / 0.394 | 0.915 / 0.873 / 0.831 |
| DVOA wk13 (7 seasons) | 0.488 (team level) | 0.395 | 0.804 |

Every pre-holdout rating agrees with the line at about 0.83. The QB model lifts ours to 0.862. nfelo live
is at 0.915, which fits the open question of whether it uses market lines.

**wEPA as nfelo defines it (added 2026-12-07 at the user's request).** nfelo's repo publishes only Elo
outputs (nfelo_games.csv, elo_snapshot.csv), with no wEPA values, and github.com/greerreNFL/wepa_v2 now returns
Not Found. So the benchmark is our faithful replication (R/08_wepa.R): their per-play weights, per-game net
Σ off − Σ def averaged over the train games, no opponent adjustment. It scores r 0.409 on future margin (itself
0.441, line 0.830). Adding our opponent adjustment gives 0.422: +0.013 [0.000, +0.025]. Unaltered wEPA vs SRS
margin: +0.006 [−0.015, +0.028].

---

## xEPA v1: component-weighted plain EPA (2026-12-07, `R/29_xepa.R`)

Built on plain EPA with our opponent adjustment, not on wEPA (user decision). The FE solve is linear in
the play values, so plain = Σ_c off_c − Σ_c def_c exactly (checked to 1e-8), where off_c and def_c are the
ratings from v = epa·1[c]. xEPA = Σ a_c·off_c − Σ b_c·def_c.

- Component sets: coarse (pass, rush, turnover, ST, penalty, kneel; 12 weights); fine (pass and rush split by
  early/late down; 16 weights).
- Fit: margin = Σ β·x + h·home, with ridge λ·Σ(β − mean β)², so λ → ∞ gives plain EPA.
- Two fit targets: direct (other seasons' holdout margin) and split (odd-week ratings predict even-week train
  games and vice versa).
- λ and variant are chosen jointly by inner LOSO over the 14 non-held-out seasons, scored on holdout margin.

Results (view A, r with future margin):
- Nested xEPA: 0.413, picking coarse_split in all 15 folds (λ 0.1–1).
- Vs plain: +0.009 [−0.007, +0.024], p 0.11.
- Vs unaltered wEPA: +0.004 [−0.018, +0.023].
- Vs opp-adjusted wEPA: −0.009 [−0.027, +0.007].
- View B: −0.001 vs plain.
- With the QB model: 0.441, +0.006 vs plain + QB and −0.008 vs wEPA_adj + QB.
- The direct target and the fine set do worse: 0.404–0.407.

Coarse_split weights relative to their mean:

| | pass | rush | turnovers | ST | penalties | kneel |
|---|---|---|---|---|---|---|
| offense | 1.42 | 1.39 | 0.74 | 1.05 | 1.71 | 0.35 |
| defense | 0.87 | 1.62 | 0.54 | 0.78 | 0.95 | 0.59 |

Team-level split-half reliability (r, odd vs even weeks):

| | pass | rush | turnovers | ST | penalties | kneel |
|---|---|---|---|---|---|---|
| offense | 0.50 | 0.34 | 0.04 | 0.19 | 0.08 | 0.09 |
| defense | 0.20 | 0.22 | 0.09 | 0.07 | 0.09 | 0.11 |

The structure matches nfelo's: down-weight turnovers and defensive pass EPA, up-weight defensive rush.
Next: split pass and rush along nfelo's feature lines (incompletion depth, sack fumbles, goal line,
WP scaling), with weights fit the same way.

---

## xEPA v2: luck adjustments + components (2026-12-07, `R/30_xepa_v2.R`)

Luck transforms, with constants for a season's plays taken from the other 14 DEV seasons:
- `fum`: v = epa − (lost − p_lost)·(mean lost − mean kept EPA), by type (sack, carry, scramble, reception,
  other, ST).
- `sackdef`: defense only; non-fumble sack → mean sack EPA.
- `int_ret`: −EP(1st & 10 for the defense at the catch spot) − ep_before, using a loess of nflfastR ep
  (end zone → 20; 2,645 of 7,563 INTs have no air_yards and keep their actual EPA).
- `int_p6`: the same for pick-sixes only (811 of them).
- `fgdef` / `fgboth`: v = epa − (made − p_make)·Δ(distance bin), with p_make from a glm on ns(dist, 4) + dome.

Mean INT EPA is −3.54 actual and −2.96 without the return.

Equal weights, vs plain EPA, future margin, view A:

| config | Δr [95% CI] | p(Δ ≤ 0) | halves | view B Δ |
|---|---|---|---|---|
| fum | +0.001 [−0.005, +0.007] | 0.38 | +0.000 / +0.002 | +0.006 |
| sackdef | +0.000 | 0.37 | | −0.001 |
| int_ret | +0.003 [−0.002, +0.008] | 0.11 | | −0.003 |
| int_p6 | +0.004 [+0.000, +0.008] | 0.022 | +0.004 / +0.004 | +0.000 |
| fgdef | +0.002 [−0.002, +0.006] | 0.14 | | +0.000 |
| fgboth | +0.003 [−0.003, +0.008] | 0.21 | | −0.004 |
| all | +0.007 [−0.002, +0.017] | 0.068 | +0.006 / +0.008 | +0.002 |
| **all_p6** | **+0.008 [−0.001, +0.016]** | **0.035** | +0.006 / +0.010 | +0.006 |

all_p6 = fum + sackdef + int_p6 + fgdef: r 0.412, consistent in both halves and on view B, with zero
fitted weights. This is the xEPA base.

Components on top (nested over luck {none, all, all_p6} × set {coarse, v2} × λ; split-half target):
- The nested pick was all_p6_coarse in 14 of 15 folds; the result is r 0.411, −0.001 vs all_p6 at equal
  weights. Luck adjustment and component weights both address turnover luck, so they don't stack.
- The v2 component set (garbage, goal line, sack, incompletion, completion) overfits: 0.407–0.411.
- Vs opp-adjusted wEPA, still about −0.01 (p ≈ 0.9). With the QB model: 0.438 vs 0.449 for wEPA_adj + QB.

Next: ablate opp-adjusted wEPA feature by feature to find what carries its +0.018 over plain EPA, then
test data-driven versions of those pieces on the all_p6 base.

---

## wEPA ablation (2026-12-07, `R/31_wepa_ablation.R`)

nfelo's 15 wEPA factors plus the ±10 cap, all through our opponent-adjustment solve, scored on future
margin (view A).

| bundle | r | Δ vs plain [95% CI] | p(Δ ≤ 0) | halves | view B Δ |
|---|---|---|---|---|---|
| full wEPA | 0.422 | +0.018 [−0.004, +0.039] | 0.042 | +0.016 / +0.021 | +0.029 |
| defense factors + cap | 0.425 | +0.021 [+0.006, +0.037] | 0.006 | +0.015 / +0.027 | +0.011 |
| offense factors + cap | 0.403 | −0.001 [−0.013, +0.011] | 0.58 | +0.001 / −0.004 | +0.017 |

Add one factor to plain EPA (Δ vs plain):
- d_int +0.008 (p 0.029)
- d_adj +0.006 (p 0.053)
- d_inc_depth +0.004 [+0.001, +0.006] (p 0.005)
- d_third_pos +0.003
- wp_scale +0.003
- d_fg +0.002, d_sack_fum +0.002
- n2d_rush −0.004 (p 0.94)
- the rest within ±0.002

Drop one factor from full wEPA (Δ vs full):
- d_int −0.006, wp_scale −0.006, d_inc_depth −0.004 (p 0.995)
- n2d_rush +0.005 (p 0.036): removing it helps
- the rest within ±0.002

All of wEPA's edge is on defense. Turnover and kick luck on defense, plus trusting defensive EPA less overall,
are the main pieces; deep incompletions not crediting the defense is small but very consistent. The
offensive 2nd-down-rush factor hurts. Caveat: nfelo's weights were tuned on 1999–2019, so their sizes are
partly in-sample for DEV.

Proposed xEPA v3: all_p6 luck base + linear feature terms in nfelo's shapes (defense: INT, overall scale,
incompletion depth, 3rd-down gains allowed, FG, sack fumble; offense: wp bell), fit by the v1 machinery with
ridge toward zero and nested λ.

---

## xEPA v3: theory-first spec (2026-12-07, `R/32_xepa_v3.R`)

The spec was agreed piece by piece with the user (summary doc, "xEPA v3 spec").

Fixed pieces, with constants from the other seasons:
- fumble recovery
- INT standard return: catch spot + mean return; NA air_yards → mean
- defensive FG expectation
- defensive sack depth
- kneels and spikes dropped (weight 0)

Defensive INT model:
- p̂ = lg·(q̂/lg)·(d̂/lg), with the QB and defense rates shrunk toward the league rate by method-of-moments k (median
  k_d 960 and k_q 1,126 attempts; lg 0.0295).
- On every pass attempt the defense gets p̂·Δ_down instead of its actual INT outcome.

Fitted columns, team level through the FE solve:
- unpenalized: OFF and DEF scales
- ridge toward 0 on standardized columns: 3rd/4th-down (L) and red-zone (R) components per side, defensive sack,
  defensive incompletion × nfelo depth curve, WP bell shared by both sides
- nested over INT mode {model, disc} × run cap {–, 20, 30} × pass cap {–, 20, 30} × λ; split-half fit rows

Results, view A, future margin:
- Picks: model_r0_p0 in 14/15 folds (2010: pass cap 20), λ 0.3–1.
- v3 nested 0.419: vs plain +0.015 [+0.001, +0.030] p 0.021; vs unaltered wEPA +0.010 (p 0.15); vs opp-adj wEPA −0.003 (p 0.66).
- View B: +0.007 vs plain, −0.020 vs both wEPA versions.
- Fixed pieces only, equal weights: 0.414.
- The modal variant refit (λ nested) scores 0.4218; optimistic, since the variant was picked from these folds.
- v3 + QB: 0.445 vs plain + QB 0.435 (+0.010, p 0.056) and vs wEPA_adj + QB 0.449 (−0.003).

Mean fitted weights (points per unit of column):
- OFF 44.2, DEF 33.6 (defense/offense 0.76)
- incd −11.1, offL −4.3, defL −2.6, offR −3.8, defR +1.6, sack −4.3, wp −0.8

Ablations (modal variant, λ nested; Δ = without − with):
- sr −0.0037 (p 0.96), INT model vs actual −0.0037, fgdef −0.0020, fum −0.0016, incd −0.0011, def scale −0.0010
- sackdepth, rz, wp, kneels, sack discount: −0.0002 to −0.0006 each
- **third-down split +0.0034 [+0.0008, +0.0058], p(Δ ≤ 0) 0.005: it hurts out of sample** even though its fitted weights
  lower third downs as the theory predicts.

Open decision for the user: drop the third-down split, use one shared weight, or regress success rate instead.

---

## Third downs, option (c) (2026-12-07, `R/33_third_down.R`)

Method:
- Third-down conversion (first_down or TD on 3rd-down scrimmage plays) over expected, where
  p_lg = glm(conv ~ ns(log ytg, 3) + zone) from the other seasons.
- Regressed toward early-down success rate per side: θ̂ = c·SRe + B·(r − c·SRe), with B = σu²/(σu² + p̄(1 − p̄)/n).
- Luck (conv − p_lg − θ̂) is converted to EPA by a lookup Δ(ytg bucket × zone) and removed from each 3rd-down play.
- The fitted third-down split columns are dropped.

Constants:
- Offense: c 0.66 [0.64, 0.68], sd of skill beyond early downs 0.024, B at a full season (n ≈ 213) 0.37.
- Defense: c 0.41, sd 0.012, B 0.13.
- Δ ranges from 1.95 (3rd & 1, own 21–40) to 3.75 (3rd & 11+, red zone); conversion rate from 73% to 15%. Table in
  third_down_lookup_dev.parquet and the summary doc.

Results (INT model, no caps, λ nested; view A, future margin):
- (c) 0.421 vs the v3 split 0.422: −0.0005 [−0.014, +0.014].
- (c) vs no third-down handling (0.425): −0.004 [−0.018, +0.012].
- (c) vs plain: +0.017 [−0.004, +0.038], p 0.052. Halves +0.030 / +0.002.
- (c) vs opp-adj wEPA: −0.001. With QB: 0.446 vs 0.449.
- Strong era split: 2001–08 +0.009 to +0.012 vs the other third-down options, 2009–15 −0.014 to −0.019.

Open: understand the era split (4th-down aggressiveness? offenses built to convert?) before settling third downs.

---

## Third-down era split (2026-12-07, `R/34_third_down_era.R`)

Option (c) − (a) by season:
- 2001–08: +.017, +.046, −.020, −.053, +.043, +.007, −.012, +.045 (mean +0.009)
- 2009–15: +.002, −.026, +.033, +.029, −.005, −.077, −.085 (mean −0.019)

The era difference of −0.028 has a season-permutation p of 0.22: noise, driven mostly by 2014–15. (c) moves season r by up
to ±0.08 while averaging about zero, so third-down handling is high-variance.

Repeatability by era:
- Offense: c 0.64 / 0.70, B (full season) 0.37 / 0.37, split-half r of conversion over expected 0.35 / 0.24.
- Defense: c 0.43 / 0.37, B 0.16 / 0.08, split-half r 0.07 / −0.09. Defensive third-down skill beyond early downs doesn't
  repeat in 2009–15.

Fourth-down go rate 12.8% / 12.3%; 3rd-down conversion 39.4% / 39.7%; the convert–fail EPA gap grew by 0.1–0.2 per bucket. The
4th-down shift is post-2018 (VAL/TEST), so **the third-down lookup must be rebuilt from recent seasons before scoring TEST.**

Same-era constants: −0.0005 vs all-DEV constants, so constant drift isn't the cause.

---

## Week-by-week harness (2026-12-07, `R/35_weekly_harness.R`)

Setup:
- Each DEV game in weeks 2–17 (3,593 games) is predicted from that season's games before its week.
- FE solve with a ridge of 60 plays per team (about one game); SRS ridge ≈ 0.9 games.
- xEPA weights come from the 33_third_down.R LOSO fits excluding the season.
- No preseason prior and no QB model. Week 1 is not predicted.
- r is computed within season × bucket and averaged; paired bootstrap over games.

| method | 2–4 | 5–8 | 9–12 | 13–17 | 2–17 |
|---|---|---|---|---|---|
| plain | 0.276 | 0.301 | 0.365 | 0.423 | 0.341 |
| srs | 0.282 | 0.300 | 0.368 | 0.425 | 0.344 |
| wepa_adj | 0.282 | 0.295 | 0.383 | 0.433 | 0.348 |
| xepa | 0.279 | 0.290 | 0.388 | 0.437 | 0.349 |
| spread | 0.407 | 0.370 | 0.414 | 0.461 | 0.413 |
| nfelo_live (2009–15) | 0.439 | 0.430 | 0.405 | 0.461 | 0.434 |
| xepa (2009–15) | 0.274 | 0.310 | 0.369 | 0.447 | 0.350 |

Pairwise:
- xepa − plain: 9–12 +0.023 (p 0.039), 13–17 +0.014 (p 0.059), overall +0.007.
- xepa − wepa_adj: 0.000 overall.
- xepa − nfelo_live: 2–4 −0.166, 5–8 −0.119, 9–12 −0.036, 13–17 −0.013 [−0.046, +0.021].
- xepa − spread: −0.128, −0.080, −0.026, −0.024.

The early-season gap is the prior (last season, QB, offseason); late season is close without a QB model.
Next: per-game QB model in the weekly setup, then the preseason prior with its fade, then week 1.

---

## Weekly harness: QB model, preseason prior, week 1 (2026-12-07, `R/36_weekly_qb.R`, `R/37_weekly_prior.R`)

35 became a library (`options(weekly_lib = TRUE)`) with `make_scorer()` (cells where a prediction is constant are skipped)
and `week_ratings(s, w, bs)`, where bs is the season whose LOSO xEPA weights are used.

**36, per-game QB model (weeks 2–17, 2001–15).**
- value = (Σ opp-adjusted dropback EPA in weeks < w + 400·prior) / (n + 400).
- qbv = (starter value − team's dropback-weighted value) × league dropbacks per team-game.
- qbc = starter ≠ the most-used QB so far.
- Stage 2: per bucket, LOSO.
- Results:
  - xepa_qb − xepa: +0.008 [0.000, +0.016] overall; 13–17 +0.017 (p 0.011); 2–4 +0.001.
  - qbc coefficient −1.1 to −2.4 points.
  - xepa_qb − wepa_adj_qb: +0.001.
  - xepa_qb − nfelo (2009–15): 13–17 −0.006, 2–4 −0.165.

**37, preseason prior (2002–15; 2001 has no prior season in DEV).**
- Prior = full-season rating in s−1, same base. For xEPA, the s−1 columns use the weights excluding season s.
- qbp = (starter's preseason value − team's s−1 QB baseline) × league dropbacks per team-game.
- Stage 2 per bucket (1, 2–4, 5–8, 9–12, 13–17), LOSO: margin ~ R_w + prior + qbp + qbv + qbc + home.

| method | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| xepa_qb (no prior) | — | 0.278 | 0.325 | 0.387 | 0.454 | |
| xepa_full | 0.297 | 0.359 | 0.386 | 0.395 | 0.459 | 0.379 |
| wepa_adj_full | 0.340 | 0.343 | 0.373 | 0.383 | 0.456 | 0.379 |
| plain_full | 0.264 | 0.345 | 0.387 | 0.376 | 0.448 | 0.364 |
| srs_full | 0.265 | 0.352 | 0.386 | 0.381 | 0.451 | 0.367 |
| spread | 0.354 | 0.403 | 0.399 | 0.412 | 0.460 | 0.405 |
| nfelo_live (2009–15) | 0.361 | 0.439 | 0.430 | 0.405 | 0.461 | 0.419 |
| xepa_full (2009–15) | 0.283 | 0.383 | 0.378 | 0.384 | 0.460 | 0.378 |

- Prior gain (xepa_full − xepa_qb): 2–4 +0.081 [+0.028, +0.132], 5–8 +0.061, 9–12 +0.008, 13–17 +0.006.
- Fade: the prior coefficient is 1.02 / 0.93 / 0.38 / 0.40 by bucket; the prior's share of rating signal is 0.58 / 0.57 / 0.24 / 0.23.
- qbp adds nothing: +0.001 overall, −0.015 in week 1. Hypothesis: for teams with the same QB it measures QB regression
  that the team prior already carries. Proposal: apply qbp only when the starter changes (to discuss).
- xepa_full − nfelo (2009–15): 1 −0.077, 2–4 −0.056, 5–8 −0.052, 9–12 −0.021, 13–17 0.000; overall −0.041 [−0.067, −0.014].
- xepa_full − spread: −0.026 overall; 13–17 −0.001.
- Week 1: the wEPA prior (0.340) beats the xEPA prior (0.297), CI on the gap [−0.089, +0.012].
- Leakage note: the s−1 luck constants (league rates) include season s; the xEPA weights do not.

---

## Direction and drive/consistency diagnostic (2026-12-07, `R/38_drives_consistency.R`)

Direction (user): xEPA is in-season only. The team rating = an early-season model fading into xEPA. The preseason model
(last year, aging, talent in/out, HC/coordinator changes) is a separate large project, after in-season xEPA is maximized.

Diagnostic:
- Opponent-adjusted (two-way FE) team-season stats on harness train games: epa_play, epa_drive, pts_drive (TD 7, FG 3,
  safety −2, opp TD −7; end-of-half drives dropped), plays_dr, sr (epa > 0), dsr (nflfastR series_success; kneel and
  end-of-half series dropped), and sd_epa (raw).
- Drive and series values sit on the first row of each drive or series. Drive fields are joined from data/raw/pbp_*.parquet.

Alone (net, view A; xEPA 0.421): epa_drive 0.406, pts_drive 0.404, epa_play 0.402, dsr 0.359, sr 0.344, plays_dr 0.154,
sd_epa −0.042. View B: epa_drive 0.361 vs xEPA 0.363.

Added to xEPA (game LOSO, z-scored within season):
- All negative in view A: −0.0006 (sr_net) to −0.0081 (consistency set).
- View B up to +0.010 (pts_drive_net + plays_dr_net).

Same season, offense, z-scored within season:
- pts_drive ~ epa_play: R² 0.914.
- Adding sr: coefficient −0.029 (p 0.33). Adding plays_dr as well: −0.091 (p < 0.001).
- cor(sr, epa_play) 0.89.

Conclusion: consistency isn't predictive beyond EPA. EPA telescopes within drives, so sustained drives are already credited.
Keep xEPA per play; no drive or consistency terms.

---

## Red zone (#12) and breakaway luck (#14) (2026-12-07, `R/39_red_zone.R`, `R/40_breakaway.R`)

**Red zone.**
- Trip = a drive with a scrimmage snap at yardline ≤ 20; entry = its first such snap (end-of-half drives dropped).
  23,504 DEV trips, TD rate 0.545.
- p_lg = glm(td ~ ns(yl, 3) + down). Δ by entry bucket = trip EPA (entry onward) on TD trips − on non-TD trips:
  4.25 / 4.58 / 4.69 / 4.80.
- Skill vs non-RZ success rate: offense c 1.11, defense c 0.72. sd_u 0.019 / 0.018. B at a full season (n ≈ 49) 0.07 for both.
- Results:
  - rz_reg − rz_fit (current): −0.024 [−0.039, −0.009], p 1.00; wins in 4 of 15 seasons.
  - rz_none − rz_fit: −0.001. rz_both: −0.021. With QB: −0.018.
- Checks (`R/39b_red_zone_checks.R`):
  - B forced to 1 gives +0.000 (sanity). Off only −0.012, def only −0.010, half −0.007, B = 0 −0.024.
  - Removing all (td − p_lg)·Δ: −0.026.
  - Split-half: raw RZ TD over expected off 0.126 / def 0.094. Residual after c·SRo: −0.022 / 0.063.
  - Odd-week RZ TD rate vs even-week non-RZ SR: 0.275 (off).
  - Adjustment sd 1.6 points per game (net) vs net EPA sd 6.6; cor −0.26.
- Read: RZ TD rate is a noisy measure of overall offensive quality, not RZ-specific luck. Shrinking it toward a noisy SR
  target discards signal. Recommendation: no RZ adjustment; offR/defR could be dropped (−0.001).

**Breakaway.**
- Breakaway = scrimmage, non-turnover, yards gained ≥ 20: 27,036 plays (5.6%), mean EPA 2.31.
  Long TD = breakaway TD with ≥ 40 yards: 1,912 plays, EPA 5.08.
- Split-half, off / def: rate 0.309 / 0.203; EPA per breakaway 0.006 / 0.017; start yardline 0.134 / 0.024.
- Variants vs current xEPA (shift applied to vo and vd alike; targets from the other seasons, by run/pass):
  - td_start −0.0009 [−0.0025, +0.0008]
  - bk_half −0.0026
  - bk_len −0.0041
  - bk_full −0.0078 [−0.018, +0.002]
  - Seasons won: 6 / 9 / 7 / 6 of 15.
- Recommendation: no breakaway adjustment. Breakaway rate is a repeatable trait, a candidate for the early-season model.

Lesson: the luck adjustments that work remove league-level chance (recoveries, return yards). Deviations from a model of the
team (3rd down, RZ, breakaways) are neutral or harmful. Test future luck ideas against future margin or future overall play,
not just split-half repeatability of the sub-stat.

Drive-stat pros/cons: see the summary doc. Recommendation: drive points as an EP-drift monitor, and xEPA per drive as a
candidate early-season blend input. No raw points per drive in the full-season rating.

---

## Inside the 10s: leverage (2026-12-08, `R/41_inside_ten.R`)

User's red-zone idea, clarified: the EP curve bends inside the 10s, so plays there carry more leverage. Value them as if at
midfield, or regress them, unless goal-line success is replicable.

Premises (scratch check, numbers in the summary doc):
- EP slope per yard (1st & 10 / goal): 0.11–0.17 inside the opponent's 10 vs 0.05–0.06 elsewhere, including own 1–10.
- Share of scrimmage plays: opp 1–10 6.9%, own 1–10 3.2%. Mean |EPA|: 1.15 / 0.68 vs 0.80 between the 10s.
- Per play, inside-10 play predicts later between-the-10s play at the rate equal information implies (off opp-10 EPA
  0.18 observed vs 0.19 expected; SR 0.25 vs 0.20; own-10 0.14 vs 0.13; def opp-10 0.08 vs 0.10).

Variants vs current xEPA (v3 + third-down c, fitted offR/defR):
- A, midfield revaluation, nflfastR 6.0.0 EP model. Before = same down and distance at the 50. After = 1st & 10 at
  50 − yards on a first down or TD; next down otherwise; flipped on a failed 4th down. Turnovers are unchanged.
  The centered version keeps the zone mean (other seasons).
  - Ac_both +0.0021 [−0.004, +0.009], 9/15.
  - Ac_opp +0.0015, 6/15.
  - A_both (uncentered) +0.0018, 10/15.
  - A_both_noR +0.0013, 11/15.
  - Ac_both_noR −0.0006.
  - Uncentered opp-10 mean EPA becomes −0.31 vs +0.15 actual; the opp-10 sd goes from 1.33 to 0.85.
- B, regress to the zone mean: half −0.0002, full −0.0119 [−0.026, +0.002].
- C, fitted opp-10 columns: −0.0008 (with R), −0.0025 (no R). Weights vs a non-RZ play: offense 11–20 1.40, 1–10 0.78;
  defense 11–20 1.36, 1–10 0.61. Folds are consistent.
- EP-model caveat: the installed model reads +0.445 vs stored ep at the snap (sd 0.41, cor 0.997). Rebuilt EPA at the actual
  spot vs stored: r 0.957. The same model is used for both A states.

Read: the leverage theory holds inside the opponent's 10 (the data down-weights it), and the 11–20 fringe is up-weighted.
The single offR weight (1.10) averages the two. No variant is beyond noise. Options for the user: adopt Ac_both (theory, no
fitted parameters), split the red zone into two fitted zones, or leave it as is.

Correction (2026-12-08, user question): variant A maps 1st & goal at X to 1st & X at the 50. Short versions of that state are
rare (penalties only), and the nflfastR 6.0.0 EP model overvalues them: 1st & 2 at the 50 = 3.48 vs 1st & 10 at the 48 = 2.90.
- A 2-yard TD from the 2 revalues to −0.58 (actual +0.77); a stuff revalues to −0.61 (actual −0.40).
- So A all but erases TD vs stuff on short goal-to-go plays. A's result is not a valid test of the leverage idea, and the
  "adopt Ac_both" option is withdrawn.
- The C 11–20 premium (1.40×) is not in xEPA (current offR/defR: 1.10 / 1.02 on all of ≤ 20). It is unexplained: the
  11–20 EPA sd is 1.34 vs 1.16 between the 20s, the LOSO folds overlap 14/15, and the out-of-sample score is −0.0008.
Proposed fix: shrink each inside-10 play's deviation from its down × distance × yardline cell mean by
sd(midfield cell) / sd(its cell).

Inside-10 follow-up (2026-12-08, user design):
- A2: goal-to-go → same down & 10 at the 50, gains scaled by 10 / ytg, losses unscaled. Other inside-10 plays keep down and
  distance at the 50.
- D: v ← m_cell + k·(v − m_cell); cell = down × ytg bucket × yardline bucket; k = sd(between the 20s) / sd(zone), capped
  at 1: 0.76 at the opponent's 10, 1.00 at your own.

1st & goal at the 2, DEV means (actual / A / A2):
- TD: 0.93 / −0.50 / 0.61
- 1-yard gain: −0.13 / −0.40 / 0.07
- No gain: −0.40 / −0.54 / −0.41
- Loss: −0.83 / −0.92 / −0.82
- D: TD ≈ 0.71, stuff ≈ −0.26

Results vs current xEPA:
- A2c_both: +0.0019 [−0.003, +0.007], 8/15
- A2_both (uncentered): +0.0023, 9/15
- A2c_both_noR: −0.0003 (vs noR +0.0008), 9/15
- D: +0.0006
- D_noR: −0.0014
- A2c_both + QB vs current + QB: +0.0013

All within noise. The cleanest is A2c_both_noR (ties, two fewer fitted weights); the best point estimate is A2c_both.
Awaiting user decision.

Decision (user, 2026-12-08): option 1. xEPA = v3 + third-down (c) + inside-10 goal-to-go 1st & 10 scale (A2, centered, both
10s), with no fitted offR/defR. DEV r 0.421. Fitted columns: OFF, DEF, sack, incd, wp. The weekly harness (35–37) still uses
the previous xEPA (with offR/defR) until it is rebuilt.

---

## Canonical xEPA and weekly rerun (2026-12-08, `R/xepa.R`)

`R/xepa.R` holds the current definition:
- Values: v3 luck + INT model, third-down (c), inside-10 A2 centered.
- Columns: OFF, DEF, sack, incd, wp.
- Nested LOSO ridge.

API:
- `xepa_cols(S, s, fe_fun)`: team columns.
- `XEPA_FITS`: per-season weights.
- `XEPA_R`: ratings for the harness views.
- `xepa_rating(M, s)`: applies a season's weights to a column matrix.

Checks and wiring:
- Reproduces A2c_both_noR: view A 0.4210, view B 0.3638. Median weights: OFF 46.05, DEF 36.19, sack −3.95, incd −30.18, wp −5.55.
- 33_third_down.R gains `options(third_down_lib = TRUE)`.
- 35 now uses `xepa_cols()` with the weekly ridge solver and `XEPA_FITS`. 36 and 37 inherit it.

Rerun on the same games, new − old (scratch comparison):
- xepa: 2–4 −0.0005, 13–17 +0.0001, 2–17 +0.0005.
- xepa_qb: 2–17 +0.0001.
- xepa_full: wk1 −0.0021, 2–4 +0.0010, 13–17 −0.0001, 1–17 −0.0008.
- All CIs are within ±0.013 and include 0.

New headline (37):
- xepa_full 1–17 0.378.
- vs nfelo (2009–15): 13–17 +0.002, 2–4 −0.057, overall −0.041.
- vs spread: −0.027.

---

## #8 close games vs blowouts (2026-12-08, `R/42_close_games.R`)

States by snap wp: close 25–75% (0.520 of scrimmage plays), lopsided (0.237), blowout < 10% / > 90% (0.242).

Information per play (odd-week state EPA/play → even-week close EPA/play), observed vs expected under equal per-play
information:
- Offense: lopsided 0.291 vs 0.272; blowout 0.247 vs 0.271.
- Defense: lopsided 0.197 vs 0.092; blowout 0.110 vs 0.091.

Variants vs current (fitted shared wp column; its implied multipliers are off close 0.94 / blowout 1.06, def 0.92 / 1.08):

| variant | dA [CI] | seasons won | dB |
|---|---|---|---|
| equal (no wp column) | 0.0000 [−0.0016, +0.0017] | 8 | +0.004 |
| close ×1.2 | −0.0019 | 8 | +0.013 |
| close ×1.4 | −0.0075 [−0.019, +0.004] | 8 | +0.018 |
| drop wp < 5% / > 95% | −0.0066 | 6 | +0.013 |
| drop < 10% / > 90% | −0.0165 [−0.032, +0.003] | 6 | +0.009 |
| drop < 10% / > 90%, 4th quarter only | −0.0039 | 6 | +0.003 |
| buckets (fitted) | +0.0009 [−0.0004, +0.0024] | 11 | +0.002 |

Bucket weights vs close: off lopsided 1.13, blowout 1.06; def 1.17 / 1.08. DEF/OFF weight 0.78 [0.76, 0.82].

Read:
- Full-season: no close-game premium. The wp column is worth 0, so equal weighting ties.
- View B (games 1–8): a close-game premium helps, +0.013 to +0.018 (no CI).
- Candidate: a fading close-game premium in the weekly early-season blend.
- Recommendation: drop the wp column. Awaiting user decision.

---

## #8 game script (2026-12-08, `R/43_game_script.R`)

Theory (user): in blowouts, play-calling changes.
- Winning offense runs (lower EPA by choice); winning defense mixed.
- Losing offense mixed; losing defense flattered (faces runs and backups).

Within team-season effects (opponent-adjusted plain FE; vs the team's own close-game EPA/play; DEV pooled; season sd 0.02–0.03):
- Offense: lead_big −0.068, lead −0.023, trail +0.015, trail_big +0.004.
- Defense allowed, keyed by the offense's state: lead_big −0.062, lead −0.020, trail +0.015, trail_big +0.003.
- Pass rate: lead_big −0.19, trail_big +0.21.

Variants replace the wp column:
- fix_all: vo −= off effect[state], vd −= def effect[state]; constants from other seasons.
- fix_big: only offense lead_big and defense lead_big.
- wt_half / wt_steps: FE weights 0.5 for blowout plays (and 0.75 for lopsided).
- fix_wt: fix_all + wt_half.

| variant | dA vs current [CI] | dB (pB) |
|---|---|---|
| fix_all | +0.0012 [−0.0021, +0.0050], h1/h2 +0.0015 / +0.0009, 7/15 seasons | +0.0094 (0.000) |
| fix_big | +0.0011 [−0.0014, +0.0040], 8/15 | +0.0071 (0.000) |
| wt_half | −0.0027 | +0.0129 (0.012) |
| wt_steps | −0.0061 | +0.0143 (0.010) |
| fix_wt | −0.0027 | +0.0153 (0.008) |
| fix_all + QB | +0.0012 | +0.0088 (0.000) |

- vs equal: fix_all +0.0012 (p 0.17), dB +0.0052 (0.001).
- Correction per team (net): sd 0.73 points per game, range [−1.88, +2.09]; cor with xEPA rating 0.85.

Recommendation: replace the wp column with fix_all. Blowout down-weighting is a candidate for the early-season blend.
Awaiting user decision.

Decision (user, 2026-12-09): adopt fix_all; it replaces the wp column.
- R/xepa.R now applies the game-script shifts (GS_SHIFT) and uses XCOLS = OFF, DEF, sack, incd. With
  options(xepa_game_script = FALSE) it reproduces the 2026-12-08 version; 42 and 43 set that option so their results reproduce.
- New canonical: view A 0.4222, view B 0.3732. Median weights: OFF 42.37, DEF 32.63, sack −5.02, incd −31.35.
- Weekly rerun, new − old on the same games:
  - xepa 2–17 +0.0044 [+0.0012, +0.0073]
  - xepa_qb +0.0041 [+0.0012, +0.0068]
  - xepa_full 13–17 +0.0025 [0.0000, +0.0056]; 1–17 +0.0002; wk1 −0.0056
- xepa_full vs nfelo (2009–15): 13–17 +0.005, 2–4 −0.058, overall −0.041. vs spread: 13–17 +0.002, overall −0.027.

Design principle (user, 2026-12-09): inputs earn weight as the sample grows. In the combined model, make each input's weight a
smooth function of games played (fit across seasons), and test early-only inputs (blowout down-weighting, close-game premium,
per-drive EPA) inside that framework.

---

## Special-teams luck (2026-12-09, `R/44_special_teams.R`)

Context: R/26 settled pooling (keep ST in the rating; no separate weights or components). User: leave ST weighting for now.

Size and repeatability per team-season (pts/game sd; split-half r):
- punting 0.68 / 0.35; kick return 0.53 / 0.24; KO coverage 0.54 / 0.23; own FG over expected 0.55 / 0.17;
  punt return 0.59 / 0.16; blocks net 0.40 / 0.10; return TDs net 0.60 / 0.07.
- Volume: 1.3 blocks and ~1.0 return TDs per team-season.

Variants (shifts on vo/vd; constants from other seasons) vs current xEPA (0.4222):

| variant | dA [CI] | h1 / h2 | seasons won | dB (pB) |
|---|---|---|---|---|
| blocks | +0.0021 [−0.0008, +0.0052], p 0.086 | +0.0016 / +0.0027 | 8 | +0.0007 |
| kick (own FG/XP at expected; XP added to defense) | +0.0008 | −0.0005 / +0.0024 | 5 | −0.0058 (0.961) |
| kick_half | +0.0008 | | 6 | −0.0023 |
| ret_td | −0.0012 | | 7 | +0.0016 |
| all | +0.0008 | | 8 | −0.0042 |
| all + QB | +0.0003 | | | |

- Blocks = unblocked average by punt yardline bucket / FG distance bin / XP overall; defense FG blocks are left to fg_shift.
- Return TDs = mean EPA of non-TD returns ≥ 40 yds of that kick type.
- Kick: FG glm(dist, dome) from other seasons, also applied at XP distance.
- 419 return TDs, 645 blocks in DEV.

Recommendation: adopt blocks; reject own-kicker neutralization (hurts early in season) and return TDs. Awaiting user decision.

Decision (user, 2026-12-09): adopt blocks; reject kick and ret_td.
- R/xepa.R applies BLK_SHIFT (options(xepa_blocks = FALSE) turns it off; 42/43/44 set it to reproduce).
- New canonical: view A 0.4243, view B 0.3740. Median weights: OFF 42.42, DEF 32.65, sack −4.53, incd −32.87.
- Weekly rerun, new − previous (game-script) xEPA on the same games:
  - xepa: 2–4 +0.0026, 13–17 +0.0012, 2–17 +0.0005
  - xepa_full: 1–17 +0.0008 [−0.0012, +0.0028]
  - All within noise.
- xepa_full vs nfelo (2009–15): 13–17 +0.007, overall −0.041. vs spread: 13–17 +0.003, overall −0.026.

---

## #9 offense vs defense (2026-12-09, `R/45_side_shrink.R`)

Current: one fitted DEF/OFF ratio 0.77 (folds 0.73–0.81). Repeatability, split-half: OFF 0.50, DEF 0.30; true sd 0.054 / 0.032; year to year 0.43 / 0.28.

DEF scale grid (OFF = 1; fold weights otherwise fixed):

| k | rA | 2001–08 | 2009–15 | rB |
|---|---|---|---|---|
| 0.5 | 0.419 | 0.394 | 0.448 | 0.377 |
| 0.6 | 0.422 | 0.399 | 0.449 | 0.377 |
| 0.77 | 0.424 | 0.403 | 0.448 | 0.374 |
| 0.9 | 0.424 | 0.405 | 0.445 | 0.370 |
| 1.0 | 0.422 | 0.405 | 0.442 | 0.367 |

Pass/run split (offP, offRu, offO, defP, defRu, defO), nested: weights offP 44.5, offRu 39.7, defP 27.6, defRu 43.6.
- dA +0.003 (pA 0.068), h1 / h2 +0.006 / −0.001; dB −0.006. Not adopted.
- User: revisit (c) with era evidence near the TEST check.

(b) per-side shrinkage (user chose to build): R/xepa.R option `xepa_side_shrink` ("fit" | "tot"; default off).
- OFF × n/(n + K_off); DEF, sack and incd × n/(n + K_def). n = the team's weighted plays on that side.
- K = mean noise variance per play / mean true variance, from odd/even in the other seasons: off 464, def 1155.
- Implied DEF/OFF trust: 4 games 0.52, 8 games 0.59, 16 games 0.69.

| version | dA | dB | weekly xepa 2–4 | weekly 13–17 | xepa_full 1–17 |
|---|---|---|---|---|---|
| tot | −0.0015 | 0.000 | −0.0166 | −0.0030 (p 0.989) | −0.0018 |
| fit | −0.0005 | −0.0020 | −0.0138 | −0.0021 | −0.0029 |

- In "fit" the weights become OFF 84, DEF 111.5: the fit restores ~0.78 at half-season n, against 0.59 implied by repeatability.
- Rejected; xEPA keeps the fitted ratio.

Trend check (user): per-season OLS on odd→even rows, bootstrap SE (MAD); WLS slope + permutation of years; Q heterogeneity; lag-1 r.
- def/off: 0.85 → 0.59 by era; slope −0.19/decade (p 0.46); Q 12.5/14 (p 0.57); lag-1 −0.58. Per-season SE 0.38.
- passD/passO 0.71 → 0.49 (p 0.39, hetero p 0.87).
- defRu 48.9 → 33.8: slope p 0.60, but seasons differ beyond noise (hetero p 0.008); lag-1 +0.22.
- offRu 47.0 → 32.4 (p 0.24, hetero p 0.08). offP 38.8 → 48.2 (p 0.33).
- Conclusion: the era means are consistent with the passing-era story, but no trend is distinguishable from noise on DEV. The detectable slope is ~0.5/decade for def/off.
- Revisit with VAL + TEST seasons using rolling multi-season windows, tested as "a recent-window weight predicts the next season better than an all-years weight".
- incd coefficients are NA before air yards exist (pre-2006 seasons).

---

## Preseason model (2026-12-09; `R/46_preseason_last.R`, `R/47_preseason_roster.R`)

User decisions:
- No market inputs.
- Coordinators come from the user (PFR via browser; scripted access is Cloudflare-blocked).
- Roster change = last season's playing time vs the week-1 roster (incl. RES).
  Current-season snaps would leak (in-season model only).

Data (gitignored, data/external/nflverse, ≤ 2015): weekly rosters 2002–15, season rosters 2000–15,
snap counts 2012–15, schedules (head coaches). Depth charts 2001–15: exactly 11 starters per unit-week.

Structure:
- Stage A: preseason rating = margin ~ preseason terms + home on all games of the other seasons (LOSO).
- Stage B: weekly blend per bucket with that single term. Scored 2003–15.
- First try (prior terms fitted per week bucket) was unstable: ~200 week-1 games.

Piece 1 (46), preseason rating, all games / week 1 / blend 1–17:

| variant | all games | week 1 | blend 1–17 |
|---|---|---|---|
| base (s−1 xEPA + qbp) | 0.302 | 0.281 | 0.379 |
| + s−2 (two) | 0.314 (+0.0121 [+0.0016, +0.0224]) | 0.309 | 0.386 (+0.0066, p 0.069) |
| side (p_off, p_def) | 0.301 | 0.277 | 0.378 |
| late (+ weeks 9+ of s−1) | 0.302 | 0.286 | 0.380 |
| all | 0.313 | | 0.386 |

- two coefficients: s−1 1.04, s−2 0.33, qbp 0.88.
- Year to year (team ratings): total 0.470, offense 0.471, defense 0.290, s−2 → s 0.364, late half → next 0.425.

Piece 2 (QB): the qbp prior (R/18) already has multi-season EPA, an aging curve, draft pick and a rookie flag; preseason coefficient 0.88.

Pieces 3–6 (47), all QB-free, added to two. Δ vs two, preseason rating all games / week 1:

| piece | Δ all games | Δ week 1 |
|---|---|---|
| cont (p × (ret − mean)) | −0.0033 | −0.005 |
| trans (transported unit ratings replace p_xepa) | −0.0092 | −0.008 |
| trans_plus | −0.0041 (p 0.995) | |
| age | −0.0016 | |
| hc (new_hc, new_hc × p_tot) | −0.0044 | −0.009 |
| draft | +0.0004 | −0.012 |

- cont coefficients: −0.46 / −0.88 (wrong sign).
- Age: defense −0.46 pts per year, offense ~0. New head coach −0.7 pts. Draft: offense −1.65, defense −0.12.
- Returning share: 0.70 off, 0.69 def. New head coach in 20% of team-seasons. r(tr, p) 0.96.
- Starter-week share vs snap share (2012–15): r 0.739 (75% matched).
- Read: playing-time-based roster terms add nothing beyond last season's rating. Next: a per-player quality weight.
Coordinators pending the user's file.

Decision (user, 2026-12-09): adopt the two-season prior.
- Preseason rating = R/46 stage A with p_xepa (s−1), p2_tot (s−2), qbp; the weekly blend = stage B.
- Replaces the per-bucket prior fit in R/37.

### Quality-weighted roster and draft capital (2026-12-09, `R/48_player_model.R`)

Player model (non-QB; value/game as R/25), one regression per group, LOSO.
- Parts: track record (decayed past value/game × reliability), age (age, age² around 27), and draft
  (Fitzgerald-Spielberger = OTC chart from nflverse nfldata, /3000, × experience year 1/2/3/4+, plus year main effects).
- LOSO r: off fs 0.5861, stuart 0.586, log(pick) 0.586, no draft 0.5853; def 0.4859 / 0.486 / 0.486 / 0.4815.
  The pick chart doesn't matter; draft adds little beyond the track record.
- Development (value/game above an undrafted player in the same experience year, beyond track record):
  - off, pick 1: yr1 +0.69, yr2 +0.40, yr3 +0.42, yr4+ +0.14
  - def, pick 1: +0.44, +0.34, +0.11, +0.11
  - So a high pick is expected to beat his track record through year 3.
- Aging vs 27: def 24 +0.066, 30 −0.062, 33 −0.120; off flat.

LEAK FOUND in nflverse weekly rosters (also weaker in week-1 depth charts).
- Among week-1 PBP participants, week-1 ACT/INA status covers 96% of those still playing for the team in week 14+
  vs ~20% of those who weren't. Statuses reflect later cuts/IR.
- With that roster: talent +0.0278 [+0.0085, +0.0438] preseason; weeks 2–17 +0.037.
  Including RES (partly undoes the leak): +0.001.
- R/47's roster terms used the same roster; they showed nothing, so their conclusion stands.

Honest roster = players credited in the team's first game, from PBP (7.7 offensive skill, 16.3 defensive per team).
- Team talent (top 5 off / top 11 def predicted value/game), Δ vs two, preseason all games: +0.0030 [−0.0067, +0.0112].
- Weeks 2–17: +0.0040 (p 0.17). Blended: +0.0008.
- Partial r with this season's unit rating, given last season's: off 0.12, def 0.11 (leaky: 0.23 / 0.27).
- Change vs last season's first-game roster: +0.002. Draft capital dc0..dc3 (FS): +0.002.
  Coefficients per sd: dc0 −0.17, dc1 +0.62, dc2 −0.18, dc3 +0.31 (noisy).
- Read: an honest quality-weighted roster adds ~nothing measurable on DEV. Not adopted.

### Injury-adjusted last season and smooth fade (2026-12-09, `R/49_preseason_injury_fade.R`)

Injury: for non-QB players with the team from game 1 of s−1 (PBP participation; no roster data), v = Σ value / (games + 8);
missing value = Σ v × (missed − league-normal missed) / team games, by unit.
- A no-credit game counts as missed: all such players 27.9% of games; key players (top 3 off / top 6 def by v) 19.8% / 11.8%.
- Partial r with this season's rating given last season's: −0.005 to 0.084.
- Δ vs two (preseason, all games): all −0.0015; returning-only −0.0023; one-weight all +0.0001; key −0.0026; key returning −0.0018.
- Weeks 2–17: all ≤ 0. Week 1, one-weight all: +0.006 (p 0.055), alone. Not adopted.

Smooth fade (stage B replacement): margin ~ pre + pre·h(n) + xepa + xepa·h(n) + qbv + qbc + home, h = K/(K + n),
n = games played; K from {1, 2, 4, 8, 16} by inner LOSO (16 in 11/13 folds, 8 in 2).
- 7 weights vs ~20 for the bucket fits. Full-data fit, K 16: preseason weight −0.33 + 1.22h, xEPA 2.32 − 1.94h.
  - Preseason weight 0.89 at n 0, 0.70 at 3, 0.52 at 7, 0.37 at 12, 0.30 at 15.
  - xEPA weight 0.49 at 1, 0.97 at 7, 1.31 at 15.
- vs bucket blend: +0.0010 [−0.0033, +0.0050] overall; every bucket within ±0.002.
- vs nfelo (2009–15): −0.030 overall (2–4 −0.061, 13–17 +0.010). vs spread: −0.026.
- Recommendation: adopt (ties with a third of the weights, no week-8/9 cliff, the frame for sample-dependent inputs).

Decision (user, 2026-12-09): adopt the smooth fade (R/49 smooth_fit, h = K/(K + n), K by inner LOSO, modal 16) as the weekly blend
for the preseason rating. Injury-adjusted last season (PBP misses): not adopted.

### Prior-year injuries: Adjusted Games Lost (2026-12-09, `R/50_agl.R`)

Data: FO's annual AGL articles via the Wayback Machine (gitignored data/external/agl; team totals 2007–2015).
- 2007 = 2008 AGL − the article's difference column. 2013 appears in two articles (r 0.98) and is averaged.
- R/49 fix: its one-weight feature names collided with spec names, so the saved parquet held blended predictions in
  inj_all / inj_key. R/49's own results were unaffected (stage A ran first); renamed inj1_*, guard added.

How the model handles last year's injuries (no explicit term): s−1 rating weight ~1 plus s−2 at 0.33 (dilutes a
one-year dip); qbp explicitly prices QB injuries (baseline = the QB play actually received in s−1).

Evidence, targets 2008–15 (256 team-seasons):
- AGL year to year r 0.358.
- Residual vs the preseason forecast: r with AGL(s−1) −0.073 (−0.40 pts per sd); with AGL(s) −0.291 (−1.60 pts per sd, sanity OK).
- r(AGL(s−1), last season's rating) −0.249.
- Residual by AGL(s−1) quartile, healthiest → most injured: −0.07, +1.20, −0.75, −0.39. No bounce-back.
- As a preseason term: AGL(s−1) coefficient −0.43 pts per sd (negative: injury persistence outweighs bounce-back).
  - Preseason all games +0.0039 (p 0.064); week 1 +0.0197 [+0.0003, +0.0421]; weeks 2–17 0.000; blend +0.0026 (p 0.11).
- PBP key-player measure: r 0.27 with AGL; −0.0008 preseason, 0.000 blended.
- Read: AGL is a valid injury measure (current-season AGL hurts 1.6 pts per sd) and beats our PBP measure. But last season's
  injuries carry no bounce-back beyond what the rating's regression already gives. Only week 1 gains, on 8 seasons. Not adopted.

### Coordinator changes (2026-12-10, `R/51_coordinators.R`)

Data: the user's PFR scrape (gitignored data/external/coaching, built by `R/ext_coaching.R`; 670 team-seasons 2000–2020,
read only through 2015). Week-1 OC / DC by PFR id. New = the week-1 coordinator is not among those PFR lists for the
franchise in s−1. Six DEV rows list no OC or DC (HC calling plays, e.g. Parcells, Belichick): counted as no change.
- 2003–15: new OC 36.7%, new DC 33.9%, new HC 20.2%. With a new HC: new OC 91%, new DC 82%; without: 23%, 22%.
- Unit carry-over slope (this season's unit rating on last season's): offense 0.48 same OC vs 0.35 new OC;
  defense 0.33 same DC vs 0.20 new DC. The direction fits the theory, but univariate (no QB term).
- New coordinators with a record (same job elsewhere in s−3..s−1): OC 51 of 143, DC 50 of 138.
  Partial slope of the unit on (record − own rating): offense 0.00 (n 43), defense 0.21 (n 46).

Terms added to two (preseason rating; weekly blend = smooth fade). Stage A coefficients, Δ vs two:

| spec | terms (coef) | Δ preseason all games | Δ week 1 | Δ blend 1–17 |
|---|---|---|---|---|
| reg | new_oc × p_off +0.13, new_dc × p_def −0.24 | −0.0006 | −0.001 | −0.0005 |
| new | new_oc −1.45, new_dc +0.22 (pts) | +0.0036 [−0.0042, +0.0111] | +0.006 | +0.0011 |
| trk | (record − own) off −0.09, def +0.05 | −0.0024 (p 0.99 worse) | −0.001 | −0.0009 |
| staff | reg + new_hc × p_tot (PFR) | −0.0051 (p 0.995 worse) | −0.008 | −0.0025 |

- Read: in the game model the offense extra regression vanishes (its sign flips; qbp already prices the QB changes that
  come with new OCs). The DC term has the expected sign (new DC: defense carries over ~0.8 vs 1.0) but adds nothing.
  new_oc (−1.4 pts) is the only positive, at p 0.16. No evidence for coordinator track record on 2003–15.
- Recommendation: not adopted. Peak memory 2.76 GB.

Follow-up (user, 2026-12-10): head coach alone (PFR source), and is new_oc a head-coach proxy?
- Total carry-over slope: same HC 0.48 (n 307) vs new HC 0.37 (n 77): univariate, the same pattern as coordinators.

| spec | terms (coef) | Δ preseason all games | Δ week 1 | Δ preseason 2–17 | Δ blend 1–17 |
|---|---|---|---|---|---|
| hc | new_hc −0.71 pts, new_hc × p_tot −0.03 | −0.0044 (p 0.99 worse) | −0.009 | −0.0034 | −0.0025 |
| hc_new | new_hc −0.66 pts | −0.0020 | −0.005 | −0.0012 | −0.0014 |
| oc | new_oc −1.41 pts | +0.0044 [−0.0034, +0.0118] (p 0.10) | +0.004 | +0.0046 (p 0.066) | +0.0012 |
| oc_hc | new_oc −1.43, new_hc +0.06 | +0.0029 | +0.002 | +0.0030 | +0.0006 |

- Head coach: no impact. The PFR source matches R/47's nflverse result (hc −0.0044 both). The extra regression the
  univariate slope suggests is already in the two-season rating and qbp (interaction −0.03 ≈ 0). A new HC alone costs
  ~0.7 pts but doesn't predict.
- new_oc is not a head-coach proxy: with new_hc in the model it keeps −1.43 and new_hc goes to ~0. Teams that change OCs,
  with or without a new HC, underperform last season's rating by ~1.4 pts per game. Weak (p 0.07–0.10, week-1 CI
  ±0.03), one hypothesis among many tested on DEV: a VAL side-test candidate, not adopted.

### VAL look #2: side-test candidates (2026-12-10; to be frozen with the model before VAL is loaded)

Not part of the frozen model; each scored as a pre-declared addition to it, with its direction stated in advance.
- new_oc (R/51): preseason term, predicted negative (DEV −1.41 pts per game). The user asked for this one.
- d_wr (R/59): change in WR/TE quality (new first-game receivers vs last season's, values shrunk with K 128) as a
  preseason term on the two-season base, predicted positive (DEV +0.40 pts per sd; gain in weeks 1–2, none from week 3).
  Scored in week 1, weeks 1–2 and the full season through the smooth fade. Needs R/58's description parse run on the VAL
  seasons only if their incomplete passes lack receiver ids (check coverage first). Added by the user, 2026-12-10.
- Roster composite index (R/48), AGL (R/50), pass/run weight trend (R/45 notes): on hold as side tests (user, 2026-12-10).

### Market diagnostic: where nfelo's early-season lead comes from (2026-12-10, `R/52_market_diagnostic.R`)

Diagnostic only: nfelo values are never model inputs (no market inputs, user 2026-12-09). DEV 2009–15, 1,792 games.
nfelo's preseason team rating = its week-1 starting Elo (Elo/25 ≈ points). Variants keep our in-season terms
(xEPA, qbv, qbc) and the smooth fade; only the preseason rating changes. Caveat: nfelo's parameters were tuned on
seasons that include these, so its DEV numbers are flattered.

| method | wk 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| ours (base: two-season prior + smooth fade) | 0.276 | 0.371 | 0.401 | 0.408 | 0.466 | 0.384 |
| prior swap: nfelo week-1 Elo + our in-season (nf) | 0.364 | 0.415 | 0.404 | 0.407 | 0.463 | 0.411 |
| prior swap + qbp (nf_qb) | 0.315 | 0.408 | 0.419 | 0.410 | 0.463 | 0.403 |
| both priors (both) | 0.305 | 0.401 | 0.415 | 0.410 | 0.464 | 0.399 |
| both + nfelo in-season Elo movement | – | 0.397 | 0.412 | 0.410 | 0.462 | – |
| nfelo_live | 0.361 | 0.439 | 0.430 | 0.405 | 0.461 | 0.419 |
| closing spread | 0.386 | 0.421 | 0.407 | 0.416 | 0.462 | 0.418 |

- Week 1: nfelo's preseason rating alone (0.364) equals nfelo_live (0.361). The whole week-1 gap is the prior.
- Weeks 2–4 (gap 0.068): the prior swap closes 65% (nf +0.044 [+0.005, +0.083]); 54% with qbp, 44% adding both priors.
  - In both, nfelo's prior takes the weight: nf_pre 1.03, p_xepa 0.27 (vs 1.08 alone).
- In-season updating: nfelo's Elo movement since week 1 adds nothing to our blend (2–4 −0.003, 5–8 −0.004).
  - Encompassing (per sd): our blend's weight next to nfelo is −0.4 to −0.5 in weeks 1–4, 1.1 in 5–8, equal in 9–12,
    3.8 vs 3.8 in 13–17.
- Splitting nfelo's prior (2010–15, needs s−1 rows): nfelo's end-of-last-season Elo (its own carryover, no offseason
  information) + qbp vs ours, weeks 2–4 +0.017 (p 0.15); added to ours +0.001.
  - Fitted together, the week-1 rating takes all the weight (end-of-season Elo −0.06, week-1 Elo 1.35).
  - What nfelo knows beyond its own carryover is offseason information: market win totals, plus its QB adjustment
    (qbp is in our model too).
- Game-level terms (nfelo_live = Elo + home-field term hfa_mod (contains bye, division, surface, time zone) + QB term):
  - Raw Elo 2–4 0.418 ≈ nf 0.415: once the prior is nfelo's, our in-season ratings match nfelo's Elo.
  - hfa_mod added to ours: 2–4 +0.012 (p 0.21), 5–8 +0.007, week 1 −0.040, all −0.004. Not reliable.
  - QB term: helps raw Elo late (13–17 +0.042: Elo has no QB model), nothing for ours.
  - The last ~0.024 (nfelo_live vs nf, 2–4) is not located; within noise and nfelo's in-sample tuning.
- Read: about two-thirds of the weeks 2–4 gap and all of the week-1 gap is nfelo's preseason rating, and what makes it
  better than ours is offseason (market) information, not a better carryover. Our in-season updating is as good as
  nfelo's. Under the no-market rule this part of the gap is not closable on DEV evidence; no non-market lever found.

Decision (user, 2026-12-10): keep the no-market rule; the early-season gap to nfelo is accepted for now. Long-term goal:
a non-market preseason model that approaches the market's preseason accuracy.

## Overnight xEPA tests (2026-12-10; user: build options 1–3 and test RB/WR stats, then review)

All DEV, nothing adopted. Logs in data/processed/logs/5[3-7]_*.log.

### 1. Sample-dependent inputs in the smooth fade (`R/53_xepa_sample.R`)

Features from the plays before week w (as R/35), game differences; each enters as F + F·h(n) next to the adopted
model (two-season preseason rating, xEPA, qbv, qbc), K by inner LOSO (16 in most folds). Recomputed xEPA vs stored: r 1.0000.
- sr: opp-adjusted success rate, net. blow: xEPA with wp < 10% / > 90% plays at weight 0.5, minus xEPA.
  close: xEPA with wp 25–75% at 1 and the rest at 0.5, minus xEPA. drive: xEPA per drive (each drive weight 1), net.
  cpoe: opp-adjusted CPOE, net (2006–15).
- r with xEPA (game differences): sr 0.72, drive 0.93, cpoe 0.56, blow −0.12, close −0.22.

| variant | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|
| base (adopted) | 0.354 | 0.400 | 0.406 | 0.464 | 0.387 |
| + sr | +0.0011 [−0.012, +0.014] | +0.0007 | −0.0024 | −0.0010 | −0.0003 |
| + blow | −0.0040 | +0.0015 | −0.0013 | −0.0015 | −0.0011 |
| + close | −0.0043 (p 0.98 worse) | +0.0005 | −0.0007 | −0.0006 | −0.0010 |
| + drive | −0.0025 | −0.0014 | −0.0009 | −0.0011 | −0.0012 (p 1.00 worse) |
| all four | −0.0077 | +0.0007 | −0.0055 | −0.0043 | −0.0034 |
| + cpoe (2006–15, vs its base 0.393) | +0.0003 | −0.0014 | −0.0012 | −0.0006 | −0.0006 |

- Fitted weights by games played (full fit, K 16) have the theorized shape for sr: 22.3 per unit at n = 1, 9.2 at 7,
  ~0 by 15 (sd of sr differences 0.059, so ~1.3 pts per sd early). CPOE likewise 8.8 → −4.4. Neither adds out of sample.
- blow and close get negative early weights: early blowout plays carry signal, the opposite of the down-weighting theory.
- Read: the smooth fade with xEPA already uses the early sample about as well as these inputs can. Peak memory 2.86 GB.

### 2. Stacking play-level ideas, top k inside LOSO (`R/54_stack_ideas.R`)

Pool: 665 variants of 67 ideas from the registry (R/_hyp_play.R) that compose as play transforms on all DEV seasons, plain
EPA base (user, 2026-12-07). Per fold: best variant per idea by training Δ, top k composed (values chained, weights and
def scales multiplied). Plain view A 0.4040; canonical xEPA 0.4243 (+0.0202 [0.000, +0.043], p 0.025).

| k | Δ vs plain | Δ vs xEPA | view B Δ vs plain |
|---|---|---|---|
| 1 | +0.0011 | −0.019 | +0.007 |
| 3 | −0.0049 | −0.025 | +0.006 |
| 5 | −0.0154 | −0.036 | +0.015 |
| 10 | −0.0502 [−0.082, −0.019] | −0.070 | +0.002 |

- Picked in all 15 folds: havoc def ×0.5, close-game offense ×1.5, disaster plays def ×0.5, third down def ×0.5;
  INT def ×0.5 13, def scale 0.7 in 12. Most top ideas are "trust defense less" in different masks; multiplying them
  over-discounts defense. In-sample the best single idea is +0.010 (havoc def ×0.5).
- Read: the top-k stack loses. Follow-up: greedy forward selection (R/57), below.

#### 2b. Greedy forward selection inside LOSO (`R/57_stack_greedy.R`)

Same pool. Per fold: add, one at a time, the variant (from an idea not yet in the stack) that most raises mean training r
of the composed stack; up to 5 steps, stop if nothing improves. Held-out season scored after each step. 124 min, 1.8 GB.

| steps | view A r | Δ vs plain | Δ vs xEPA | view B Δ vs plain |
|---|---|---|---|---|
| 1 | 0.405 | +0.0011 [−0.007, +0.011] | −0.019 | +0.007 (p 0.10) |
| 2 | 0.397 | −0.0069 | −0.027 | +0.001 |
| 3 | 0.387 | −0.0167 (p 0.98 worse) | −0.037 | −0.003 |
| 4 | 0.379 | −0.0251 | −0.045 | −0.003 |
| 5 | 0.373 | −0.0308 [−0.049, −0.014] | −0.051 | −0.002 |

- Every fold took all 5 steps (training r kept rising, mean gain per step 0.003–0.010), but each added idea lowers
  the held-out r: the training gains are fold-specific noise.
- Most picked: havoc def ×0.5 and short-yardage runs ×2 (10 folds each), close-game offense ×1.5 (9), incompletions
  weight 2 (7), early season weight 0.5 and no-huddle value 0 (6). The stacks differ from fold to fold after step 1.
- Read: neither top-k nor greedy stacking of play-level ideas beats plain EPA beyond one idea, and none comes near the
  canonical xEPA columns (+0.020). Stacking play transforms is closed.

### 3. CPOE and YAC over expected as xEPA columns (`R/55_cpoe_columns.R`, 2006–15)

Columns as sack / incd (per-play contributions through the FE solve, ridge, λ nested); everything refit on 2006–15.
- Split-half r: OFF 0.52, cpoe_off 0.41, DEF 0.31, yac_def 0.22, yac_off 0.20, cpoe_def 0.17. r(cpoe_off, OFF) 0.70.
- Base refit on 2006–15: view A 0.4361.
- Δ view A: cpoe_off −0.0036 (p 0.94 worse), cpoe −0.0035, yac −0.0041 [−0.007, −0.001], all −0.0049. View B ±0.001.
- Weights (median): cpoe_off +10.4, cpoe_def −5.4, yac_off −5.2 (EPA over-credits YAC, as the theory says), yac_def +0.5;
  λ often 10⁴ (shrunk to 0).
- Read: the signs follow the theory, but accuracy and YAC luck are already priced in by OFF (r 0.70) and the existing
  columns; nothing gained out of sample.

### 4. RB and WR/TE stats for valuing players (`R/56_skill_players.R`)

Data: carries and completions have player ids in every DEV season; incomplete targets only in 2001–02 and 2009–15, so
per-target stats use 2009–15; catch over expected (cox = complete − cp) and YAC over expected need air yards (2006+).
EPA per opportunity minus the defense's season mean. Positions from nflverse players (RB/FB; WR/TE).

Split-half (odd vs even weeks), K = opportunities at which signal = noise:

| stat | players | opps per half | r | K |
|---|---|---|---|---|
| RB EPA/carry | 705 | 101 | 0.26 | 290 |
| RB success rate | 705 | 101 | 0.25 | 310 |
| RB EPA/carry vs teammates | 705 | 101 | 0.49 | 105 |
| WR/TE EPA/target | 736 | 49 | 0.27 | 131 |
| WR/TE catch over expected | 733 | 49 | 0.23 | 166 |
| WR/TE aDOT (role) | 735 | 49 | 0.75 | 16 |
| WR/TE EPA/target vs teammates | 736 | 49 | 0.20 | 191 |
| WR/TE YAC over expected per catch | 923 | 29 | 0.25 | 86 |

Year to year (consecutive seasons; RB 80+ carries, WR/TE 40+ targets / 25+ catches), r stayed / moved teams:
- RB EPA/carry 0.22 / 0.01 (64 movers); success 0.32 / −0.05; explosive rate 0.28 / −0.01; stuff rate 0.21 / 0.15;
  vs teammates 0.10 / −0.06.
- WR/TE EPA/target 0.33 / 0.15 (86 movers); success 0.40 / 0.12; catch over expected 0.33 / 0.15; YAC over expected
  0.28 / 0.20 (107 movers); aDOT 0.76 / 0.60.
- RB numbers do not travel with the player (team, line and scheme); WR/TE numbers partly do (~0.15 vs ~0.33).
- RB vs teammates repeats within a season (0.49) but not into the next (0.10).

Team level: team offense EPA/play in s (opp-adjusted) ~ s−1 + change in skill-player quality. Quality = values shrunk with K
above from s−2..s−1 (known before the season); new roster = players credited in the team's first game (honest roster).
- RB (2003–15, 416 team-seasons): +0.0027 EPA/play per sd (t 0.8), LOSO Δr −0.001.
- WR/TE (2010–15, 192): +0.0101 per sd (t 2.0), LOSO Δr +0.018. With both: WR +0.0102 (t 2.0), RB +0.0055 (t 1.1).
- sd of offense EPA/play 0.078, so a 1-sd WR change ≈ 0.13 sd of offense (~0.6 pts/game at 65 plays).
- Read: RB stats are not useful for valuing backs individually; WR/TE per-target stats carry a portable signal and
  suggest a small team effect, on 6 seasons only. A candidate for the non-QB player term in the game predictor
  (product 2), not for team xEPA.

### 5. WR/TE value on 2003–15: recovered target ids (`R/58_target_backfill.R`, `R/59_wr_value.R`)

User, 2026-12-10: "keep going". Follow-up on the one lead from test 4.

**Target ids for 2003–08 (R/58).** nflverse gives incomplete passes a receiver id in only ~1% of 2003–08 plays. The
play description names the intended receiver ("pass incomplete short left to 81-T.Owens"). Parse the name, then look
it up among the team-season's receivers and rushers that nflverse does identify (unique matches only; fallback for
spelling differences such as "A.Randle" / "A.Randle El"). Raw DEV files only (2001–15).
- Agreement where nflverse has the id: 0.9998 (216k plays; incompletions 0.9995).
- 2003–08 incompletions recovered: 87.7% (about 5% are throwaways with no receiver; 2009+ nflverse coverage is ~97%).
  Wrote target_backfill_dev.parquet (35,889 plays).

**WR/TE stats, 2001–15 (R/59).**
- Split-half r: EPA/target 0.28 (K 128), success rate 0.32 (K 107), catch over expected 0.21 (K 186).
  2003–08 backfilled 0.31 vs 2009–15 0.27, so the recovered seasons behave like the others.
- Year to year, stayed / moved: EPA/target 0.27 / 0.07 (191 movers), success 0.36 / 0.07, catch over expected 0.30 / 0.08.
  Less portable than the 2009–15 sample suggested (0.15).

**Team offense ~ last season + change in WR/TE quality** (opp-adjusted EPA/play, honest first-game roster):

| sample | team-seasons | coef per sd | t | LOSO Δr |
|---|---|---|---|---|
| 2003–15 | 416 | +0.0091 | 2.64 | +0.011 |
| 2003–08 (new seasons) | 192 | +0.0101 | 1.97 | +0.009 |
| 2010–15 (R/56) | 192 | +0.0099 | 1.92 | +0.017 |
| RB change, with WR | 416 | +0.0027 | 0.80 | – |
| new roster quality (level), with old roster | 416 | +0.0207 / −0.0008 | 3.32 / −0.11 | +0.030 |

- The new seasons replicate the 2010–15 estimate. The level of the new roster's quality matters; the old roster adds
  nothing beyond last season's offense, which already contains it.

**As a preseason term** (stage A on the adopted two-season base p_xepa + p2_tot + qbp; d_wr = home − away change, per sd;
weight +0.40 pts per sd). DEV 2003–15, 3,328 games:

| | 1 | 2–4 | 5–8 | 1–17 |
|---|---|---|---|---|
| preseason rating, Δr | +0.0217 [0.000, +0.044] (p 0.025) | −0.0011 | +0.0051 | +0.0043 (p 0.075) |
| through the smooth fade, Δr | +0.0217 | −0.0039 | +0.0014 | +0.0037 (p 0.063) |
| RB change instead | −0.0024 | 0.0000 | −0.0012 | −0.0011 (p 0.99 worse) |

Leak check: the roster comes from the receivers targeted in the team's first game, which is the game week 1 scores, and
who gets a target depends on that game's script. Δr of the preseason rating by week (90% season bootstrap):

| roster from | wk 1 | wk 2 | wk 3 | wk 4–17 |
|---|---|---|---|---|
| game 1 | +0.022 [+0.011, +0.034] | +0.013 [+0.004, +0.023] | −0.014 [−0.023, −0.005] | +0.000 |
| game 2 | +0.010 [+0.002, +0.019] | +0.006 [−0.002, +0.013] | −0.003 | −0.001 |
| game 1, receivers without s−1 targets dropped | +0.022 | +0.013 | −0.014 | +0.000 |
| level, game 1 | +0.015 | +0.013 | −0.023 | +0.002 |

- No leak signature: a game-2 roster does not inflate week 2, and dropping unknown receivers (whose presence depends
  most on the script) changes nothing. The game-1 roster is simply the better week-1 roster (r 0.90 with game 2).
- The gain is confined to weeks 1–2. Week 3 is negative and weeks 4+ are zero, so the season total is small (+0.004).
- Read: real but small. Receiver turnover is worth ~0.4 pts per sd at the start of the season and is absorbed by xEPA
  within two games. Not adopted (user's call). A candidate for the VAL #2 side-test list next to new_oc, and for
  product 2's skill-player term. RB: nothing.

## Metric cross-prediction (2026-12-11, `R/60_metric_cross.R`; user request in the walkthrough doc)

Team level, r within season averaged over seasons. Margin raw; ypp, plain EPA, xEPA two-way FE opp-adjusted; DVOA is FO's.
Predicting future margin:

| Predictor | Split half (15) | Late season (15) | Late season (7 DVOA seasons) | Next season (14 pairs) |
|---|---|---|---|---|
| margin | 0.514 | 0.463 | 0.442 | 0.402 |
| ypp | 0.483 | 0.402 | 0.382 | 0.360 |
| DVOA | – | – | 0.475 | 0.423 |
| plain EPA | 0.533 | 0.476 | 0.458 | 0.409 |
| xEPA | 0.560 | 0.504 | 0.481 | 0.423 |

- Late-season DVOA target = inferred last-4 DVOA; next-season DVOA = FO final (recomputed, captured 2020).
- xEPA best everywhere; DVOA within 0.006 late season, tied next season. ypp repeats best (split-half self 0.555) but
  predicts margin worst. xEPA predicts future DVOA (0.510) better than DVOA does (0.488).
- Full matrices: log `60_metric_cross.log`, output `metric_cross_dev.parquet`; also in the walkthrough doc.

## Review backlog from the walkthrough doc (2026-12-11)

Items the user raised in comments. Nothing adopted; each needs theory discussion first.
Code facts confirmed while answering:
- INT defense rate (R/32): (INT + 960·lg)/(att + 960), this season only, not adjusted for QBs faced.
- Third downs (R/33): already per side. Offense keeps 0.37 of its own record, defense 0.13. Early-down SR is not shrunk.
- QB DECAY 0.75 / KREL 300 (R/18) are hand-set.
- Breakaway variants (R/40) were applied to both sides alike.

1. INT: how much a defense controls interceptions (opp-QB-adjusted split half, variance shares).
2. Third downs: shrink early-down SR toward league, refit the pull.
3. Fumbles forced: offense vs defense repeatability; a fumble column in the Step 3 fit like sack/incd.
4. sack/incd via a Step 1 route (expected-sack model, fixed depth curve) vs the fitted columns.
5. Breakaway equalization, defense only.
6. Meaningless week-17 games (seeding locked / starters rested): flag and drop from fitting and scoring.
7. QB / non-QB split of OFF, each with its own prior and fade.
8. Fuller QB model: tune decay and reliability, more predictors, K by experience; qbc scaled by backup reliability.
9. Game script by week; rerun without backup-QB blowouts (injury explanation).
10. Fade: separate K for pre and xEPA (grid to 32); qbv·h, qbc·h.
11. Body clock (West Coast at 1pm ET); rest/travel from week 2 only.
12. Per-stadium home field (stadium lifetime, LOSO), dome/weather in play values and game prediction.
13. Completion control by field zone (offense/defense/QB variance shares) → incd depth curve; NGS later.
14. Preseason algorithm: explore in code.

## Week-17 filter: games with nothing to play for (2026-12-11, `R/61`–`R/63`; backlog item 6)

**Flag (R/61, pre-game information only).** nflseedR with the full NFL tiebreakers and the 2002–19 format (6 seeds, 2 byes).
Results are fixed through week w−1 and the rest of the season is simulated 2,000 times. A team is "locked in" entering week w
if it is a playoff team whose seed is the same in every simulation. Entering weeks 15/16/17, 2003–15: 2 / 7 / 42 team-games,
49 games in all. 2001 is skipped (old division alignment). No team was locked in 2002–03.

**Do they rest? (R/62 QB, R/63 regulars.)** The QB is the team's leader in dropbacks so far. Regulars are RB1 and the top 3
targets so far, plus the 11 defenders with the most defensive plays so far; "played" means at least one involvement in the
play-by-play. Week 17:

| | team-games | QB share (median) | QB < half | offense regulars played (of 5) | all 5 | defense (of 11) | ≤ 8 of 11 | usage Δ off / def |
|---|---|---|---|---|---|---|---|---|
| weeks 4–14 (baseline) | 4,160 | 1.00 | 0.23 | 4.41 | 0.56 | 9.53 | 0.17 | −0.06 / −0.06 |
| still playing for something | 168 | 1.00 | 0.16 | 4.41 | 0.55 | 9.32 | 0.19 | −0.06 / −0.06 |
| eliminated | 206 | 0.97 | 0.39 | 3.83 | 0.26 | 8.94 | 0.33 | −0.09 / −0.07 |
| locked in | 42 | 0.43 | 0.57 | 3.36 | 0.24 | 7.60 | 0.57 | −0.29 / −0.26 |

- Locked-in teams mostly rest, but not all of them: 2007 NE, 2012 ATL and 2012 IND played their starters.
- Results, from the locked team's side (51 team-games): −5.09 pts vs our prediction (se 2.20); +1.22 vs the spread (se 1.92).
  With the QB under half: −8.33 vs ours and −0.54 vs the spread (n 27). With the QB playing: −1.44 vs ours (n 24).
  The market prices rest and we don't.
- Eliminated teams: fewer regulars (injuries and young players), −0.55 vs ours in week 17. They are a third of late games,
  so dropping them would cost a lot of sample for a small effect.

**Scores with the 49 games removed** (same game set for every method):

| | 13–17 all | 13–17 flagged out | 1–17 all | 1–17 flagged out |
|---|---|---|---|---|
| ours 2003–15 | 0.464 | 0.483 | 0.387 | 0.390 |
| spread 2003–15 | 0.463 | 0.466 | 0.412 | 0.413 |
| ours 2009–15 | 0.470 | 0.478 | 0.389 | 0.391 |
| nfelo 2009–15 | 0.461 | 0.468 | 0.419 | 0.421 |

Read: the flag finds real rest games, and they are part of our late-season gap to the spread. Not adopted. Open choices for
the user: which games to drop (pre-game lock vs lock + rested); drop from scoring only, or also from the s−1 ratings and the
fits; or a live week-17 term instead of dropping. VAL/TEST need the 2020+ format (7 seeds, 1 bye, week 18).

**User decision (2026-12-11): use in-game evidence.** Teams announce rest before kickoff; we lack the record, so in-game
evidence stands in for it. Rest games don't measure team strength: leave them out, don't predict them.

**Rest filter (R/64).** A team-game in weeks 15–17 of a team that had clinched a playoff spot is a rest game if starters sat
while the game was close (|score| ≤ 14 at the snap, so blowout pulls don't count):
- QB: the reference starter took < half of the close dropbacks AND started the team's next game (rules out injury and
  benching). Reference = the starter of the team's last game before week 15.
- Regulars (seed-locked teams only): close-state usage share of RB1 + top-3 targets down ≥ 0.45, or of the top-11
  defenders down ≥ 0.30, vs earlier games.

Each sign's rate in ordinary weeks 4–14: QB 1.5%, offense 1.9%, defense 1.2%. Any sign: 4.5% ordinary vs 55% for locked teams.
For seed-open clinched teams only the QB sign is above its ordinary rate (5.5% vs 1.5%), so only it counts there.

36 team-games, 34 games in 2002–15 (33 in the scored 2003–15). A game is out if either team rested. User rulings on the
filter's three likely lookalikes (2026-12-11, after checking the games): 2011 PIT wk 16, 2005 CHI wk 16 and 2002 TB wk 17
(Brad Johnson injured, out weeks 16–17) are not rest games and stay in the modeling. They are coded as RULINGS in R/64.
The table below is after the rulings.

**Dropping them (R/65), DEV 2003–15, r on the same games:**

| | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| v0 current, all games | 0.309 | 0.354 | 0.400 | 0.406 | 0.464 | 0.387 |
| v1 rest out of scoring | 0.309 | 0.354 | 0.400 | 0.406 | 0.481 | 0.390 |
| v2 + out of the stage A / fade fits | 0.309 | 0.354 | 0.400 | 0.407 | 0.480 | 0.390 |
| v3 + plays out of s−1/s−2 ratings | 0.312 | 0.355 | 0.399 | 0.407 | 0.479 | 0.391 |
| spread, rest out | 0.366 | 0.407 | 0.403 | 0.422 | 0.466 | 0.413 |
| v3 2009–15 / nfelo 2009–15, rest out | 0.292 / 0.361 | 0.376 / 0.439 | 0.404 / 0.430 | 0.409 / 0.405 | 0.473 / 0.461 | 0.391 / 0.419 |

- The effect is in scoring: rest games are the ones we can't predict and the market can (13–17 +0.017 for us, +0.003 for the
  spread). Removing them from the fits changes nothing. Removing them from the s−1/s−2 ratings: week 1 +0.003
  [−0.008, +0.013], season +0.0006. Noise level, but no cost.
- Not touched: the xEPA weight fit (view A excludes each team's last 4 games, so rest games never entered it); qbp's s−1 QB
  baseline (still counts backups' dropbacks in rest games); in-season xEPA of opponents who faced a resting team in week
  15/16.
- **Adopted (user, 2026-12-11), as v3:** rest games are out of G (fitting and scoring) and their plays are out of the s−1/s−2
  ratings, in the preseason library (R/46, `options(preseason_rest_filter = FALSE)` restores the old behavior; R/62 and
  R/65 use that). New DEV reference, 2003–15, 3,295 games: r 0.312 week 1, 0.479 weeks 13–17, 0.391 season; stage A
  p_xepa 1.021, p2_tot 0.343, qbp 0.879, home 2.55. Earlier results in this log were on all 3,328 games.
- VAL/TEST need the 2020+ format (7 seeds, 1 bye, week 18) in R/61 and the same R/64 rules before any look.

## QB / non-QB split (2026-12-11, `R/66_qb_split.R`; backlog item 7)

The QB gets his own term, and the team term has the QB removed. DEV 2003–15, rest games out.
- QBst_K: today's starter's QB value × league dropbacks per game. The value is (Σe + K·prior)/(n + K) over his dropbacks this
  season. e = dropback EPA − the opponent's plain defensive FE, centered. The prior is R/18's. Week 1 uses the prior.
- xNQ_K: this season's xEPA − β_OFF × FE_off(c), where c is each dropback's passer value.
- preNQ: stage A on p_nq + p2_nq + QBpre (the starter's prior), where p_nq is the s−1 rating minus its QB part (season-end
  values, K 400). Only the non-QB part is kept.
- Model: margin ~ preNQ(1, h) + xNQ(1, h) + QBst [+ QBst·h] + qbc + home, with Kt and K picked together by inner LOSO.
- Checks: the recomputed s−1 rating and the weekly xEPA both match the stored ones exactly (r 1.0000).

| | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| current (adopted) | 0.312 | 0.355 | 0.399 | 0.407 | 0.479 | 0.391 |
| current, Kt up to 32 | 0.312 | 0.356 | 0.400 | 0.407 | 0.479 | 0.390 |
| QB split | 0.322 | 0.356 | 0.397 | 0.411 | 0.476 | 0.393 |
| QB split, QB weight fades | 0.321 | 0.353 | 0.397 | 0.410 | 0.475 | 0.391 |
| preseason alone: current / split | 0.312 / 0.323 | 0.299 / 0.304 | 0.358 / 0.364 | 0.265 / 0.277 | 0.347 / 0.342 | 0.316 / 0.322 |

- Split − current: week 1 +0.010 [−0.023, +0.048], season +0.002 [−0.006, +0.011]. Preseason alone, season +0.006 (p 0.13).
  The QB-weight fade adds nothing.
- Picks: K 400 (12 of 13 folds) and Kt 32, at the top of the grid (the team part fades more slowly once the QB is out).
  Full fit: preNQ −0.81 + 1.79h, xNQ 3.96 − 3.77h, QBst 0.80, qbc −1.48. Stage A split: p_nq 0.74, p2_nq 0.36, QBpre 0.89.
- Starter-change games (qbc ≠ 0, 864): +0.002. Other games: −0.002. |qbv| > 2: +0.004.
- Read: the split ties the current model. It's a cleaner structure that puts the QB in one place with weight 0.80, so it
  will pay off only as much as the QB model improves (hand-set decay/reliability, one K for every QB). Not adopted. Next:
  the QB model (backlog item 8), then re-test the split. Extend Kt past 32.

## QB model, step 1: the year-over-year prior (2026-12-11, `R/67_qb_prior_v2.R`; backlog item 8)

Target: QB-season EPA/db vs the league, raw (y_raw) and opponent-adjusted (y_adj, dropback EPA − the defense's
mean allowed that season). QB-seasons with ≥ 50 dropbacks, 2002–15 (725; 95 rookies), weighted by dropbacks, LOSO.
Rows for y_adj:

| variant | r | skill (1 − MSE/MSE₀) |
|---|---|---|
| V0 R/18 as is (history − season s league mean; 0.75/300) | 0.522 | 0.273 |
| V1 history vs each past season's own league mean | 0.526 | 0.277 |
| V2 V1 on opponent-adjusted history | 0.533 | 0.284 |
| V3 V2 + decay/KREL tuned by inner LOSO (picks 0.55/500 in 13 of 14) | 0.536 | 0.288 |
| V3 + success rate / + sack rate / + INT / + scramble / + aDOT | 0.538 / 0.537 / 0.536 / 0.534 / 0.534 | 0.290 / 0.289 / … |
| V3 + all five | 0.534 | 0.285 |

- V0 subtracts season s's full-season league mean from the history, then adds it back to make the prior. That's a
  small look-ahead, and it's the wrong comparison. V1 fixes it.
- Opponent adjustment and a faster decay (last season weighs 1, two back 0.55 instead of 0.75) give most of the gain.
- Extra rates add nothing beyond noise. Success rate is the best (+0.002 r). Sack rate is negative as expected (−0.91)
  and INT rate is positive (+0.40, regression of unlucky INTs), but together they overfit.
- Veterans only: 0.508 → 0.525 (V0 → V3).

## QB model, step 2: in-season update speed (2026-12-11, `R/68_qb_inseason_k.R`)

At each week w ≥ 2: value = (Σe + K·prior)/(n + K) over the QB's dropbacks before w. e is opponent-adjusted with
defenses as of week w, then centered. The prior is V3. Target: his opponent-adjusted EPA/db over the rest of the
season (≥ 20 dropbacks). 9,842 QB-weeks, 724 QB-seasons. K picked by LOSO. Weighted MSE ×1000:

| | 2–4 | 5–8 | 9–12 | 13–17 | all |
|---|---|---|---|---|---|
| prior only | 12.2 | 14.0 | 16.8 | 27.5 | 15.6 |
| K 400 (today) | 12.0 | 12.9 | 14.8 | 25.4 | 14.4 |
| one K, LOSO (picks 300) | 12.0 | 13.0 | 14.8 | 25.5 | 14.5 |
| K by career dropbacks (rookie 150, 1–499 300, 500+ 400) | 12.0 | 13.0 | 14.8 | 25.5 | 14.4 |
| K by age (< 25: 150, else 300–400) | 12.0 | 13.0 | 14.8 | 25.5 | 14.4 |
| recency weighting r^(weeks ago) + K (picks r 0.97, K 300) | 12.0 | 12.9 | 14.8 | 25.4 | 14.4 |

- K 400 is already at the optimum. Rookies want a faster update (K 150: 19.4 vs 20.0), but the group is small and the
  gain doesn't survive in the total.
- No recency effect: the fit picks r 0.97, nearly flat. Within a season, last month's play doesn't predict better
  than the season's play. Breakouts aren't detectable from week-to-week trend at this noise level.
- Read: the in-season update is fine as is. The only improvement in the QB model so far is the prior (V3). Next:
  put the V3 prior into qbp/qbv (and the split) and score game margin.

## QB model, step 3: the V3 prior in the game model (2026-12-11, `R/69_qb_prior_game.R`)

V3 is the R/67 prior (opponent-adjusted target, plus that season's league mean as the level) for every QB-season.
It's swapped in through `R/_qb_prior_swap.R` (`options(qb_prior_file, qb_prior_tag)`; outputs tagged `_v3`, and the
adopted files are untouched). It rebuilds qbv/qbc (R/36), qbp (R/37), the adopted blend (R/46) and the QB split (R/66).
With the old prior, the run reproduces the adopted fit exactly. DEV 2003–15, rest games out, 3,295 games.

| | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| blend, R/18 prior (adopted) | 0.312 | 0.355 | 0.399 | 0.407 | 0.479 | 0.391 |
| blend, V3 prior | 0.331 | 0.353 | 0.393 | 0.405 | 0.477 | 0.392 |
| QB split, R/18 prior | 0.322 | 0.356 | 0.397 | 0.411 | 0.476 | 0.393 |
| QB split, V3 prior | 0.339 | 0.354 | 0.392 | 0.408 | 0.476 | 0.394 |

- Blend V3 − old: week 1 +0.020 [−0.006, +0.039] (p 0.07), weeks 5–8 −0.006 [−0.011, −0.001], season +0.001.
  The split behaves the same way (+0.016 / −0.006 / +0.001).
- r(qbp old, V3) 0.974, and the same for qbv. V3's qbp is smaller (sd 2.87 vs 3.12). Stage A qbp 0.915 vs 0.879; fade qbv
  0.42 vs 0.47.
- Where the loss comes from: games with a starter change. Weeks 5–8: −0.011 (blend) and −0.018 (preseason alone) in
  the 177 starter-change games, against −0.003 in the others. Weeks 9–12 show the same pattern. The gain is week 1,
  which is all regular starters.
- First read (wrong, see step 4): V3 rates backups closer to average than they play, because its fit is dominated
  by starters. The scale part is moot (the game fits refit the QB coefficients: the slope of margin on qbp in
  starter-change games is 0.739 vs 0.738), and the QB-level check in step 4 finds no optimism for backups. Not adopted.

## QB model, step 4: a separate prior for low-history QBs (2026-12-11, `R/70_qb_prior_lowhist.R`)

QBs with career dropbacks before s below L (in the data, from 2001) get their own prior. It's fit on their
opponent-adjusted EPA/db in the games they started that season (≥ 20 start dropbacks, weighted by them), with V3's
features and decay/KREL by inner LOSO. QBs at or above L keep V3. L ∈ {500, 1500}. The low-history fit picks decay 1.0
(all history counts equally) and KREL 500.

QB level, starts by low-history QBs, LOSO (prior − actual, opp-adjusted EPA/db):

| L | QB-seasons | prior | bias | MSE ×1000 | r |
|---|---|---|---|---|---|
| 500 | 323 (103 rookies) | R/18 / V3 / low-history | −0.006 / −0.004 / 0.000 | 15.6 / 15.4 / 15.3 | 0.326 / 0.333 / 0.345 |
| 1500 | 517 | R/18 / V3 / low-history | −0.003 / −0.003 / −0.001 | 13.3 / 13.2 / 13.2 | 0.398 / 0.402 / 0.401 |

All the priors slightly *under*-rate backups in their starts, so the step 3 explanation was wrong.

Game margin (`R/69_qb_prior_game.R run _lh500 _lh1500`, same setup as step 3):

| blend | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| R/18 prior (adopted) | 0.312 | 0.355 | 0.399 | 0.407 | 0.479 | 0.391 |
| V3 | 0.331 | 0.353 | 0.393 | 0.405 | 0.477 | 0.392 |
| low-history, L 500 | 0.326 | 0.352 | 0.391 | 0.405 | 0.478 | 0.390 |
| low-history, L 1500 | 0.328 | 0.350 | 0.392 | 0.406 | 0.480 | 0.391 |
| QB split: R/18 / V3 / L 500 / L 1500 | 0.322 / 0.339 / 0.337 / 0.341 | | | | | 0.393 / 0.394 / 0.392 / 0.394 |

- The weeks 5–8 loss is unchanged (L 500 −0.008, L 1500 −0.007 vs R/18), in starter-change games and in the others.
  The low-history prior doesn't fix it.
- Read: all three new priors tie R/18 over the season. They gain in week 1 (+0.014 to +0.020, p 0.06–0.16) and lose
  in weeks 5–8 (p ≈ 0.99). They share V3 for most QBs, so the variants aren't independent evidence, and with five buckets
  tested both could be noise. Not adopted. The QB prior isn't where the week-1 gap to the spread (0.366) or nfelo
  comes from.


## Starting QB check and the trick-play fix (2026-12-11, `R/_starter.R`; adopted, user)

The starter is the passer on the team's first dropback. Against nflverse's schedule QB (DEV 2001–15, 7,664 team-games)
they agree 99.5%. The 41 disagreements:
- 11 trick plays: a non-QB threw the first pass (Fitzgerald 2004, Randle El 2009, Sanu 2012, McAfee on a fake punt 2014,
  …). The model treated him as the starter: qbc = 1 and a rookie-style value.
- 30 QBs who took the first dropback and gave way after a series, 29 of them in week 17. Some are planned one-series
  starts by resting stars (Manning 2004), and 16 of the 41 are rest games already out. Others are in-game injuries
  (Brees 2005, Couch 2002), where the first-dropback QB is the right pregame answer. In these games nflverse lists the
  QB who played most, so it isn't a clean "announced starter" record either.

**Fix (user, adopted):** skip a first-dropback passer who isn't listed at QB in nflverse players *and* took < 25% of the
team's dropbacks in the game. The share test keeps Terrelle Pryor (listed WR, 10 real starts in 2013). Shared helper
`pick_starters()` in `R/_starter.R`, used by R/14 (the `starters` table behind every QB script) and R/64 (rest filter).
It changes exactly the 11 trick-play team-games. Rerun: R/64 (rest flags identical, 36 team-games), R/36, R/37, blend.
qbc changed in 9 scored games, qbv in 10, qbp in 11. Stage A p_xepa 1.019, p2_tot 0.344, qbp 0.875; fade (K 16) pre
−0.379 + 1.277h, xepa 2.552 − 2.240h, qbv 0.459, qbc −1.096.

| blend | 1 | 2–4 | 5–8 | 9–12 | 13–17 |
|---|---|---|---|---|---|
| before | 0.312 | 0.355 | 0.399 | 0.407 | 0.479 |
| after | 0.312 | 0.356 | 0.399 | 0.408 | 0.477 |

## Does qbc misfire on a returning starter? (2026-12-11, `R/71_qbc_returning.R`)

The user's case: a backup starts the opening games and the regular starter returns in week 2 or 3. qbc is
"starter ≠ the team's most-used QB so far", so the returning starter is flagged (−1.1). qbv credits him (value vs the
team's QB mix), and qbp is computed from each game's own starter, so for him it's about 0.

"Returning" means the flagged starter led this team in dropbacks last season or started its week-1 game this season.
That also includes QBs who were benched and later reinstated. Returning starters are 25% of flagged team-games in
weeks 2–4, 21% in 5–8, 17% in 9–12 and 13% in 13–17.

Adopted-blend residual on the flagged side (points, + = the model under-rates it), 2003–15, rest games out:

| class | team-games | mean residual ± se | mean qbv (side) |
|---|---|---|---|
| not flagged | 5,155 | +0.01 ± 0.19 | +0.14 |
| flagged, other (backups, new starters) | 852 | +0.01 ± 0.45 | −1.03 |
| flagged, returning | 167 | −0.29 ± 1.13 | +1.03 |

By bucket the returning starters are noisy: 2–4 −2.6 ± 3.0 (20), 5–8 +0.7 ± 2.2, 9–12 −2.2 ± 2.1, 13–17 +1.4 ± 2.1.

Read: no misfire. The net QB effect for a returning starter is about +0.47 (qbv) − 1.10 (qbc) ≈ −0.6 points, and the
model doesn't under-rate those teams (if anything, slightly over-rates them; rust or a lingering injury would fit).
qbv already plugs in the returning QB. No change.

## QB-level reliability: raw EPA vs xEPA per dropback (2026-12-11, `R/72_qb_xepa_reliability.R`)

Groundwork for a QB model on xEPA per dropback (user's instinct: that should be the target). Per QB dropback:
- raw: dropback EPA. raw_adj: raw minus the opponent's plain defensive FE.
- ri_adj: raw_adj with only the expected-INT replacement.
- x: the xEPA offense play value. x_adj: x minus the opponent's coefficient from the FE on xEPA defense values.
- xi_adj: x_adj plus the expected-INT model applied to the QB (actual INT → p̂·Δ, from his and the defense's shrunk
  tendencies).

Each half's values, FE and INT tendencies use that half's plays only (odd vs even weeks). Correlations are weighted by
the harmonic mean of dropbacks.

| measure | split-half reliability (561 QB-seasons, ≥ 75 db/half) | year over year (387 pairs, ≥ 150 db) | SD of half means |
|---|---|---|---|
| raw | 0.479 | 0.463 | 0.133 |
| raw_adj | 0.493 | 0.485 | 0.132 |
| ri_adj (EPA + expected INTs) | 0.508 | **0.518** | 0.121 |
| x | 0.522 | 0.437 | 0.117 |
| x_adj | 0.529 | 0.459 | 0.115 |
| xi_adj (full QB xEPA) | **0.546** | 0.498 | 0.106 |

Bootstrap (QB-seasons resampled), differences in reliability:
- xi_adj − raw_adj: split-half +0.053 [+0.013, +0.097]; year over year +0.014 [−0.029, +0.055].
- ri_adj − raw_adj: split-half +0.016 [−0.009, +0.040]; year over year +0.034 [+0.009, +0.059].
- x_adj − raw_adj: year over year −0.027 [−0.062, +0.010].

As inputs predicting the other half's (or next season's) raw_adj, all measures are within ±0.015 (ns).

Read:
- The expected-INT replacement is real QB noise removal. It's steadier within a season and across seasons. INTs are
  rare and noisy at the QB level, and his shrunk INT tendency is the persistent part.
- The other xEPA play-value pieces (third-down conversion luck regressed to the team's early-down success, game script,
  inside-10 scale, fumble recovery) make QB numbers steadier within a season but *less* steady across seasons. That fits
  them carrying team context: the third-down skill estimate and the game-script states are per team, and they change
  when a QB's team, line or score situations change.
- Full QB xEPA (xi_adj) is the most predictable target within a season. EPA + expected INTs (ri_adj) is the most
  predictable across seasons. Which one to use for the QB term is for the game test.

## Which xEPA pieces carry team context at the QB level (2026-12-11, `R/73_qb_xepa_pieces.R`)

Each play-value piece is added on its own to ri (EPA + expected INTs, plain-FE opponent adjustment), and dropped on
its own from all (= R/72 xi_adj, checked equal). Same halves, filters and weights as R/72. Δ vs ri, bootstrap 95%:

| measure | split-half | year over year | Δ split-half | Δ year over year |
|---|---|---|---|---|
| raw_adj | 0.493 | 0.485 | −0.015 [−0.040, +0.009] | −0.034 [−0.058, −0.010] |
| ri (EPA + expected INTs) | 0.508 | 0.518 | — | — |
| + fumble luck | 0.518 | 0.517 | +0.009 [−0.002, +0.021] | −0.001 |
| + third-down luck | 0.532 | 0.499 | +0.025 [−0.011, +0.059] | −0.019 [−0.052, +0.016] |
| + inside-10 | 0.508 | 0.515 | 0.000 | −0.003 |
| + game script | 0.515 | 0.519 | +0.007 [+0.002, +0.011] | +0.001 |
| + xEPA opponent FE | 0.498 | 0.515 | −0.011 [−0.020, −0.001] | −0.003 |
| all (full QB xEPA) | 0.546 | 0.498 | +0.037 [+0.002, +0.075] | −0.020 [−0.059, +0.018] |
| all − third-down | 0.516 | 0.513 | +0.008 [−0.008, +0.025] | −0.005 [−0.022, +0.012] |
| all − each other piece | 0.530–0.550 | 0.495–0.502 | | |

Read:
- The third-down piece is the one carrying team context. It accounts for most of full xEPA's within-season gain and
  all of its cross-season loss. Its skill estimate is per team (conversion over expected, regressed toward the team's
  early-down success), so every QB on a team gets the team's θ̂. Within a season both halves share the line, receivers
  and the starter's own third downs; across seasons, and for backups, it's team, not QB.
- Expected INTs are the main real gain (ri vs raw_adj: year over year +0.034 [+0.010, +0.058]). Fumble luck and game
  script add a little within a season and are neutral across seasons. Inside-10 is neutral. The xEPA-FE opponent
  adjustment is slightly worse than the plain FE.
- A QB-level xEPA per dropback without the team third-down piece (EPA + expected INTs + fumble luck + game script,
  plain-FE opponent adjustment) is the candidate measure. A per-QB third-down skill estimate is a possible later
  refinement.

## QB model on QB xEPA per dropback (2026-12-11, `R/74_qb_model_x.R`)

User's call after R/73: build the QB model on QB xEPA per dropback. Play value of a QB dropback, v = EPA with expected
INTs + fumble luck removed + game script added back − the opponent's plain defensive FE (no team third-down piece, no
inside-10 scale). Checked equal to R/73's ri + fum + gs (max diff 2e-15). Values used for week w of season s come only
from that season's weeks < w (INT tendencies and the FE on those plays), relative to the league mean of those plays.

- **Prior**: R/18's inputs, but on v, each past season against its own league mean (R/18 subtracts season s's mean),
  DECAY/KREL by inner LOSO (picks 0.5/300 ×7, 0.5/500 ×5, 0.65/300, 0.65/500), coefficients LOSO. Fold s (every QB
  input for a game in season s, including the s−1 baseline) never sees season s. Coefficients (all DEV): history 0.78,
  CPOE 0.66, no-history −0.037, log pick −0.004, age ≈ 0. Held out, QB-seasons n ≥ 50 (725): r with season v/db 0.550;
  the R/18 prior 0.540 on the same target.
- **In-season K**: LOSO on rest-of-season v/db picks K 300 in every fold (R/36 uses 400). Weighted MSE ×1000, all
  weeks: prior only 14.5, K 400 13.2, K 300 13.1, season-to-date only 45.2.
- **Game margin** (adopted blend refit LOSO, DEV 2003–15, rest games out). New qbv vs old r 0.944, qbp 0.968.

| blend | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| adopted QB terms | 0.312 | 0.356 | 0.399 | 0.408 | 0.477 | 0.390 |
| new qbv + qbp | 0.314 | 0.354 | 0.397 | 0.408 | 0.476 | 0.390 |
| new qbv only | 0.312 | 0.355 | 0.399 | 0.407 | 0.477 | 0.390 |
| new qbp only | 0.314 | 0.355 | 0.398 | 0.409 | 0.476 | 0.390 |

  Δ 1–17 new − adopted −0.0008 [−0.0055, +0.0039]; no bucket separates. Stage A qbp weight 0.953 (adopted 0.875),
  fade qbv 0.478 (0.459).
- Read: a tie. The new QB terms are nearly the same numbers as the old (r 0.94–0.97), and the QB terms are a small
  part of the margin signal, so game margin can't tell a slightly better QB measure (+0.010 r at the QB level) from
  the old one. The new model has no look-ahead in the prior (R/18 has two small ones).
- **Adopted** (user, 2026-12-11): the R/46 preseason library takes qbv and qbp from `qb_model_x_games_dev.parquet`
  (qbc unchanged); `options(preseason_qb_model = "old")` reproduces the earlier terms. Checked: the library blend
  equals R/74's new blend exactly (3,295 games). Adopted blend by bucket: 0.314 / 0.354 / 0.397 / 0.408 / 0.476,
  1–17 0.390. R/36 and R/37 still compute the earlier terms for their own tables; R/66 (QB split, not adopted)
  still uses the R/18 values.

## How much the QB drives third-down and red-zone conversion (2026-12-11, `R/75_qb_third_red.R`, `R/76_qb_third_piece.R`)

User's question: are third-down dropback conversion (especially medium and long) and red-zone conversion QB-driven?

**R/75, who owns it.** Events centered by season and defense-adjusted (shrunk season mean): 3rd-down QB dropbacks,
converted − p_lg (R/33); red-zone trips (R/39), TD − p_rz, credited to the drive's QB; red-zone and early-down dropback
success. Covariances between pairs (binomial noise drops out): A same QB, odd vs even weeks; B two QBs on the same
team-season; C same QB + team, next season; D same QB, new team; E same team, new primary QB. Pairs A/B/C/D/E ≈
590/320/330/45/175 for third downs.

| measure | A r | B r | C r | D r | E r | true sd (QB-season) | QB share in season (1 − B/A) |
|---|---|---|---|---|---|---|---|
| 3rd down, all | 0.317 | 0.099 | 0.404 | 0.137 | 0.060 | 3.8 pp | 0.73 [0.38, 1.02] |
| 3rd & 1–3 | 0.084 | 0.084 | 0.156 | −0.33 (16 pairs) | 0.023 | 4.0 pp | noise |
| 3rd & 4–6 | 0.129 | 0.086 | 0.222 | 0.062 | 0.038 | 4.2 pp | 0.35 [−1.6, 1.3] |
| 3rd & 7+ | 0.269 | 0.062 | 0.281 | 0.120 | 0.120 | 4.2 pp | 0.79 [0.39, 1.16] |
| 3rd down beyond early-down SR (c 0.57) | 0.137 | 0.020 | 0.177 | 0.204 | −0.030 | 2.4 pp | 0.85 [−0.09, 1.72] |
| red-zone trip TD | 0.141 | −0.053 | 0.253 | 0.108 | 0.043 | 4.3 pp | > 1 (B < 0) |
| red-zone TD beyond SR outside it (c 0.84) | −0.010 | −0.081 | 0.102 | −0.122 | 0.000 | 0 | none |
| red-zone dropback SR | 0.122 | −0.061 | 0.186 | −0.043 | 0.054 | 3.4 pp | > 1 |
| early-down dropback SR (reference) | 0.420 | 0.166 | 0.485 | 0.195 | 0.025 | 3.3 pp | 0.61 [0.25, 0.92] |

- Third-down conversion over expected on dropbacks behaves like a QB stat, as much as early-down success does. Within a
  season most of its repeatable part is the QB's own (the other QB on the team shares little). Across seasons it stays
  when the team keeps the QB (0.40) and mostly goes when the team changes QB (0.06). It is long yardage (7+) that
  carries it; 3rd & short is noise, medium in between.
- There is a QB-specific third-down part beyond early-down play (true sd ≈ 2.4–2.9 pp, about 0.8 points a game at
  ~10.6 3rd-down dropbacks per team-game), and it follows the QB to a new team (D 0.20, 45 pairs) rather than staying
  with the team (E −0.03). The D samples are small (32–45 pairs); every with-QB / with-team ratio has a wide interval.
- Red-zone TD rate is also the QB's, not the team's, but only as his general quality: beyond his success outside the red
  zone nothing repeats (true sd 0). No separate red-zone skill.

**R/76, a per-QB third-down piece in the QB measure.** R/33's piece with the QB in place of the team: θ̂_q = c·SRe_q +
B·(r_q − c·SRe_q), c 0.52, σu 0.029, B 0.29 at 100 3rd-down dropbacks; conversion luck removed, regressed skill kept.
Also the opposite: conversion over expected counted λ = 1.5 / 2 times. QB-season reliability as R/72–73 (561 split-half
QB-seasons, 387 year-over-year pairs), Δ vs the adopted measure (cur):

| measure | split-half | year over year | Δ split-half | Δ year over year |
|---|---|---|---|---|
| cur (adopted QB xEPA) | 0.524 | 0.519 | — | — |
| + team third-down piece (R/33) | 0.554 | 0.503 | +0.029 [−0.006, +0.064] | −0.015 [−0.049, +0.018] |
| + per-QB third-down piece | 0.512 | 0.490 | −0.013 [−0.050, +0.022] | −0.027 [−0.057, −0.000] |
| + per-QB piece, B = 0 | 0.491 | 0.457 | −0.033 | −0.060 [−0.107, −0.017] |
| third downs × 1.5 | 0.510 | 0.521 | −0.015 [−0.028, −0.001] | +0.002 [−0.012, +0.017] |
| third downs × 2 | 0.490 | 0.516 | −0.034 [−0.058, −0.010] | −0.004 |

- Read: because third-down results are largely QB skill, shrinking them toward what early downs predict throws away
  signal (worse the harder it shrinks). Counting them extra adds noise without adding persistence. The adopted measure,
  which counts a third-down dropback's actual EPA once, is already the best of these. Nothing adopted; no game-margin
  run (the QB-level test already rules the pieces out).

## Team third-down piece: what to pull toward and how hard (2026-12-11, `R/77_team_third_target.R`)

User's question after R/75–76: test the team third-down piece at the team level; how hard should a team's third-down
conversion be pulled, and should it be pulled toward the QB's projected level instead of the team's? Offense side only
(defense keeps R/33's piece). θ̂ = target + B_m·(r − target), B_m = σu²/(σu² + m·p̄(1 − p̄)/n): m 1 = the empirical-Bayes
estimate (as adopted), m 0 = no pull, m ∞ = full pull. Targets: team = c·SRe (team early-down success, as adopted);
qb = c·QBP (R/74 preseason QB prior, fold s, averaged over the team's 3rd-down dropbacks); both. Constants at the
team-season level from the other seasons. Canonical xEPA otherwise, weights nested LOSO; DEV 2002–15, views A/B. `cur`
reproduces the canonical ratings exactly.

Constants (median over folds): team c 0.68, sd beyond target 0.025, B 0.36 at 200 third downs; qb c 0.42, sd 0.023,
B 0.34; both 0.40·SRe + 0.29·QBP, sd 0.020, B 0.28. The QB prior explains team third-down conversion beyond what the
team's early downs do.

| variant | r A | Δ A vs cur [95%] | p | Δ A 2002–08 / 2009–15 | Δ B |
|---|---|---|---|---|---|
| cur (team, m 1) | 0.4219 | — | | | — |
| none (no offense piece) | 0.4260 | +0.0040 [−0.0073, +0.0159] | 0.23 | −0.0024 / +0.0105 | −0.0040 |
| team, m 0 | 0.4271 | +0.0052 [−0.0058, +0.0156] | 0.15 | +0.0003 / +0.0101 | −0.0034 |
| team, m 0.5 | 0.4242 | +0.0023 [−0.0004, +0.0050] | 0.05 | +0.0009 / +0.0038 | +0.0012 |
| team, m 2 | 0.4196 | −0.0023 [−0.0043, −0.0003] | 0.99 | | −0.0011 |
| team, m 4 | 0.4179 | −0.0041 [−0.0074, −0.0008] | 0.99 | | −0.0019 |
| team, m ∞ | 0.4155 | −0.0065 [−0.0115, −0.0015] | 0.995 | | −0.0031 |
| qb, m 1 | 0.4264 | +0.0045 [−0.0015, +0.0105] | 0.08 | +0.0036 / +0.0054 | +0.0006 |
| qb, m ∞ | 0.4229 | +0.0010 [−0.0070, +0.0091] | 0.42 | | −0.0019 |
| both, m 0.5 | 0.4251 | +0.0032 [−0.0006, +0.0074] | 0.05 | +0.0016 / +0.0048 | +0.0023 |
| both, m 1 | 0.4235 | +0.0016 [−0.0022, +0.0055] | 0.20 | | +0.0016 |
| both, m ∞ | 0.4199 | −0.0020 | 0.76 | | −0.0001 |

Read:
- Pull strength: monotone. Pulling harder than the estimate is clearly worse (m 2, 4, ∞ all below cur with intervals
  excluding 0); pulling less is slightly better. No pull at all is better on view A but worse on view B. m 0.5 is
  positive on both views. Same message as R/76 at the QB level: third-down results carry more real signal than the
  empirical-Bayes weight gives them.
- Target: at the same pull, the QB's projection beats the team's early downs (m 1: +0.0045 vs 0; m ∞: +0.0010 vs
  −0.0065). Pulling toward both is best on view B.
- No variant separates clearly from cur (largest Δ A +0.005, intervals cross 0 except team m 0.5 at the edge).
  Candidates for the weekly harness / blend: both m 0.5, qb m 1, team m 0.5. Nothing adopted.

## Third-down candidates in the weekly harness and blend (2026-12-11, `R/78_third_weekly.R`, hook `R/_third_variant.R`)

The three R/77 candidates for the offense third-down piece, swapped into xEPA everywhere (LOSO weights, weekly
ratings, s−1/s−2 ratings) with `options(xepa_third_off = list(target, m))`; adopted blend refit LOSO (R/74 QB terms,
rest filter), DEV 2003–15, 3,295 games.

| | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 | Δ 1–17 vs adopted [95%] |
|---|---|---|---|---|---|---|---|
| blend, adopted | 0.314 | 0.354 | 0.397 | 0.408 | 0.476 | 0.390 | — |
| blend, team target, pull ½ | 0.319 | 0.356 | 0.398 | 0.410 | 0.477 | 0.392 | +0.0021 [+0.0003, +0.0037], p 0.007 |
| blend, both targets, pull ½ | 0.309 | 0.358 | 0.398 | 0.409 | 0.475 | 0.390 | +0.0002 [−0.0021, +0.0024] |
| blend, QB target, pull 1 | 0.298 | 0.355 | 0.399 | 0.408 | 0.476 | 0.387 | −0.0026 [−0.0061, +0.0009] |
| in-season xEPA alone, adopted | | 0.272 | 0.319 | 0.400 | 0.456 | 0.362 | — |
| in-season xEPA alone, team ½ | | 0.273 | 0.323 | 0.401 | 0.458 | 0.364 | +0.0022 [+0.0010, +0.0034] |
| in-season xEPA alone, both ½ | | 0.282 | 0.331 | 0.402 | 0.459 | 0.369 | +0.0070 [+0.0046, +0.0094] |
| in-season xEPA alone, QB 1 | | 0.282 | 0.335 | 0.401 | 0.460 | 0.370 | +0.0081 [+0.0040, +0.0123] |

Read:
- Team target, half the pull: a small gain that holds up. Positive in every week bucket (week 1 +0.005, 2–4 +0.0025,
  13–17 +0.001), in 10 of 13 seasons, and in both halves (2003–08 +0.0023, 2009–15 +0.0019). Stage A p2_tot weight
  0.356 → 0.347.
- QB targets: they make the in-season xEPA rating itself clearly better in weeks 2–8 (+0.010 to +0.016), but the gain
  disappears in the blend, which already carries the QB through qbv/qbp (double counting). They also hurt week 1
  (QB 1: −0.016 [−0.029, −0.003]; both ½: −0.005): last season's rating pulled toward last season's QB projection
  carries that QB into a season where qbp already prices the change.
- Candidate for adoption: team target, half the pull (B = σu²/(σu² + ½·p̄(1 − p̄)/n)). The user's call.

## Third-down split test: candidate piece in in-season xEPA only (2026-12-11, `R/79_third_split.R`)

User's plan: adopt the QB target to make xEPA as good as possible and fix the blend later; first, the split test. The
candidate piece in the in-season xEPA rating only (R/78 weekly files, candidate's own LOSO weights); the preseason
rating (s−1/s−2 ratings) keeps the adopted piece; smooth fade refit LOSO. DEV 2003–15, 3,295 games.

| blend | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 | Δ 1–17 vs adopted [95%] | seasons > 0 |
|---|---|---|---|---|---|---|---|---|
| adopted | 0.314 | 0.354 | 0.397 | 0.408 | 0.476 | 0.390 | — | |
| split, QB target, pull 1 | 0.314 | 0.352 | 0.400 | 0.408 | 0.476 | 0.390 | +0.0002 [−0.0017, +0.0021] | 8 of 13 |
| split, both, pull ½ | 0.314 | 0.354 | 0.399 | 0.409 | 0.476 | 0.390 | +0.0006 [−0.0005, +0.0017] | 10 |
| split, team, pull ½ | 0.314 | 0.354 | 0.399 | 0.409 | 0.476 | 0.391 | +0.0008 [+0.0002, +0.0016] | 10 |
| full, team, pull ½ (R/78) | 0.319 | 0.356 | 0.398 | 0.410 | 0.477 | 0.392 | +0.0021 [+0.0003, +0.0037] | 10 |
| full, QB target, pull 1 (R/78) | 0.298 | 0.355 | 0.399 | 0.408 | 0.476 | 0.387 | −0.0026 [−0.0061, +0.0009] | |

Fade at K 16, split QB target: qbv weight 0.547 (adopted 0.478), preseason −0.54 + 1.42·h (adopted −0.37 + 1.26·h).

Read:
- The split removes the week-1 loss (by construction), but the QB target still adds nothing to the blend (+0.0002).
  Its +0.008 on in-season xEPA alone is information the blend already has: the QB prior, which reaches the blend
  through qbp, the preseason rating and the in-season QB values. Refitting can't recover a gain from information the
  blend already uses, and the blend here was already refit (qbv's weight went up, not down), so a later blend fix is
  unlikely to change this.
- Team target at half pull is best both ways, and best applied everywhere (+0.0021, with week 1 +0.005 from the
  preseason ratings).

## Decisions 2026-12-11: what xEPA is; third-down piece adopted

- **xEPA definition (user):** the best estimate of a team's strength from this season's plays, read with league-wide
  rules learned from other seasons (EP values, conversion probabilities, luck rates, INT rate per attempt). No team- or
  player-specific information from before the season: last season's ratings, QB history and QB projections belong in
  the preseason and QB models and the blend. Shrinkage toward this season's own information (ridge, third downs toward
  the team's early downs) is fine. The fair comparison for xEPA is nfelo's wEPA (its in-season part); full nfelo (Elo,
  QB, preseason) compares with the blend.
- **Adopted (user):** offense third-down piece with the team target at half the R/33 pull (`R/_third_variant.R`
  default; `options(xepa_third_off = "r33")` reproduces the earlier piece). QB-projection targets rejected on the
  definition above. Regenerated weekly_qb_dev / weekly_prior_dev: identical to R/78's `_t3team05` files; R/46 blend
  equals R/78's exactly (3,295 games). Adopted blend now 0.319 / 0.356 / 0.398 / 0.410 / 0.477, 1–17 0.392
  (2009–15: 0.394). xEPA weights OFF 42.44, DEF 32.76, sack −5.04, incd −32.91. Stage A p_xepa 1.022, p2_tot 0.347,
  qbp 0.964; fade pre −0.41 + 1.31·h, xEPA 2.56 − 2.24·h, qbv 0.485, qbc −1.10.
- **Open:** the INT model's QB tendency uses career attempts from earlier seasons, which breaks the definition (R/80).

## INT model without QB career history (2026-12-11, `R/80_int_history.R`)

Under the xEPA definition, the INT model's QB tendency (this season's attempts + all earlier seasons' attempts, shrunk
with k_q ≈ 1,126 toward the league 2.95%) carries player history into xEPA. `options(xepa_int_history = FALSE)` uses
this season's attempts only (same k_q, a league-wide constant). Variants: no history in xEPA only; no history in xEPA
and in the QB model's play values (R/74 rebuilt: prior, K, qbv, qbp).

- xEPA game-level test (views A/B, DEV 2001–15): Δ A −0.0001 [−0.0003, +0.0002], Δ B 0.0000. In-season xEPA in the
  weekly harness: identical to three decimals (Δ 1–17 +0.0001).
- Blend, DEV 2003–15: no history in xEPA only, Δ 1–17 0.0000 [−0.0002, +0.0001]; no history in xEPA and the QB model,
  −0.0007 [−0.0018, +0.0004], preseason rating −0.0016 [−0.0029, −0.0002] (week 1 −0.0018, weeks 9–17 −0.002).
- QB model without history in its play values: prior r with the season's QB value 0.537 (adopted 0.550); K still 300.

Read: career INT history adds nothing to xEPA; removing it costs nothing and makes xEPA match the definition. In the
QB model it carries real information (the prior and the preseason QB term are a little worse without it), and the QB
model is where player history belongs. Candidate: no history in xEPA, keep it in the QB model. Not adopted yet.
- **Adopted 2026-12-12 (user):** no career history in xEPA's INT model, history kept in the QB model.
  `int_model_vd(..., history =)` in R/32 defaults to `getOption("xepa_int_history", FALSE)`; R/74 and R/76 pass
  `getOption("qb_int_history", TRUE)`, R/72–73 pass TRUE. The adopted QB model files (qb_model_x_*) are unchanged.
  Regenerated weekly_qb_dev / weekly_prior_dev: identical to R/80's `_inth0x` files; R/46 blend equals R/80's exactly
  (3,295 games). Blend 0.318 / 0.356 / 0.398 / 0.410 / 0.477, 1–17 0.392 (2009–15 0.394). xEPA weights OFF 42.45,
  DEF 32.76, sack −5.06, incd −32.84; view A r 0.4261, view B 0.375. Stage A p_xepa 1.022, p2_tot 0.346, qbp 0.964.
  xEPA now has no team- or player-specific information from before the season.

## R/60 metric table rerun with the current xEPA (2026-12-12)

After the third-down and INT adoptions. xEPA as predictor of future margin: split half 0.561 (was 0.560), late
season 0.507 (15 seasons; was 0.504) and 0.484 (7 DVOA seasons; was 0.481), next season 0.424 (was 0.423). Split-half
self-prediction 0.594 (was 0.590). Late season → DVOA 0.513 (DVOA itself 0.488). Other metrics' rows unchanged.

## Fade refit with the current xEPA (2026-12-12, `R/81_fade_refit.R`)

The adopted smooth fade refits its weights on every R/46 run; this checks K after the third-down and INT changes.
- Adopted grid {1, 2, 4, 8, 16}: K 16 in all 13 folds. Full-data weights pre −0.41 + 1.32·h, xEPA 2.57 − 2.25·h,
  qbv 0.485, qbc −1.10, home 2.55.
- 16 is the grid's edge, so the grid was widened to 64. Inner-LOSO r is flat from 16 to 64 (0.416–0.417, all within
  0.0005 of K 16); the widened grid picks 16–64 with no stable choice (32 48 48 32 48 24 32 24 16 24 16 24 64).
- Held out, DEV 2003–15: widened grid Δ 1–17 0.0000 [−0.0003, +0.0004]; fixed K 32 +0.0003 [−0.0001, +0.0006],
  fixed K 64 +0.0004 [−0.0002, +0.0010]. A larger K trades +0.001–0.002 in weeks 2–8 for −0.0005–0.0009 in weeks
  9–17. Effective weights barely move (xEPA after 4 games 0.77 at K 16, 0.75 at K 64).
- QB weights unchanged across K (qbv 0.48, qbc −1.09 to −1.12).
Read: the fade needs no change after the xEPA updates. Keep K 16.

## wEPA added to the metric table (2026-12-12, `R/60_metric_cross.R`)

User: compare xEPA with nfelo's wEPA (its in-season part) as well as DVOA whenever xEPA changes. wEPA here = nfelo's
15 factors + ±10 cap (_wepa.R), offense − defense, same two-way opponent adjustment as EPA and xEPA.
Predicting future margin (team level): split half wEPA 0.554 / xEPA 0.561; late season (15 seasons) 0.501 / 0.507;
late season (7 DVOA seasons) 0.484 / 0.484 (DVOA 0.475); next season 0.404 / 0.424 (DVOA 0.423). Self-prediction:
split half 0.585 / 0.594; late season 0.500 / 0.487 (15 seasons 0.499 / 0.487). wEPA → late DVOA 0.514, xEPA 0.513.
Same-season r(wEPA, xEPA) 0.961. Game level (view A): xEPA 0.426, wEPA 0.422 (R/31).
Read: within a season xEPA's edge over wEPA on margin is small (0.000–0.007); the clear edge is into the next season
(+0.020), where wEPA trails even plain EPA (0.409). wEPA repeats itself better late in the season than xEPA does.

## Separate fade speeds (2026-12-12, `R/82_fade_separate.R`; doc thread "Fade")

Variants vs the adopted one-K fade, each K by inner LOSO, DEV 2003–15, rest games out:
- sepK (pre fades with Kp, xEPA grows with Kx, each 2–64): picks Kp 4–16 (mostly 8), Kx 32–64. Surface flat
  (0.415–0.417). Δ 1–17 −0.0002 [−0.0008, +0.0005]; weights at the modal 8/64 almost the same as adopted
  (pre 0.62 after 4 games vs 0.64; xEPA 0.76 vs 0.77).
- qbfade (adds qbv·h, qbc·h): qbv weight grows with games played (≈ −0.2 after 1 game, 0.12 after 4, 0.43 after 8,
  0.82 after 16; adopted flat 0.485); qbc steady (−0.9 to −1.2). Δ 1–17 −0.0002 [−0.0016, +0.0014].
- sepK_qb: Δ −0.0004 [−0.0018, +0.0010].
Nothing beats the adopted fade; 6–8 of 13 seasons positive. The QB-weight shape is notable: an early-season
starter change is priced at about zero by qbv, the late one at 0.8 — but letting it vary does not predict better.
Read: keep the adopted fade.

## Weekly DVOA record (2026-12-12, `R/ext_dvoa_weekly_fetch.py`, `R/ext_dvoa_weekly.R`)

User: a weekly record of point-in-time DVOA to compare with. Archived FO weekly DVOA articles (earliest capture
of each) and captures of FO's stats page (stats/teameff, teameff.php; distinct content, Sep–Feb), seasons 2003–2015
(FO began in 2003; DEV only). 279 pages fetched, 263 with a ratings table, 258 matched exactly one (season, week)
by every team's W-L against nflverse. Earliest capture kept per (season, week).
Output data/external/dvoa/dvoa_weekly.csv (gitignored, like the other DVOA files): 4,736 team-weeks.
Coverage (weeks through which DVOA is known):
- 2009–2015 nearly complete: 14–17 weeks a season (2009 1, 4–17; 2010 3–13, 15–17; 2011 4–17; 2012 1, 3–17;
  2013 4–17; 2014 1–17; 2015 1–15, 17).
- 2003–2008 sparse: 2003 13, 17; 2004 5, 9, 11, 13, 16, 17; 2005 3, 5, 7, 8, 11–13, 16, 17; 2006 7–13, 15–17;
  2007 7–11, 17; 2008 6, 7, 10, 12–17.
TOTALDVOA is pure DVOA, not DAVE (week-1 sd 0.45, falling to 0.19 by week 17). Weighted DVOA is missing before week 8.
Week 17 = FO's end-of-regular-season DVOA as published then (not the later recomputed final in dvoa_final.csv).

## xEPA, wEPA and the blend vs weekly DVOA (2026-12-12, `R/83_dvoa_weekly_compare.R`)

Each game in week w predicted from information through week w−1; games where DVOA through w−1 exists (2,000
games, 1,464 in 2009–15; rest games out). r within season × bucket, averaged.

2009–15 (7 seasons; weeks 2–4 only in 4 of them):

| | 2–4 | 5–8 | 9–12 | 13–17 | 2–17 |
|---|---|---|---|---|---|
| DVOA | 0.159 | 0.354 | 0.365 | 0.455 | 0.347 |
| xEPA | 0.129 | 0.322 | 0.380 | 0.462 | 0.338 |
| wEPA | 0.194 | 0.306 | 0.382 | 0.464 | 0.347 |
| blend | 0.266 | 0.400 | 0.407 | 0.474 | 0.396 |
| nfelo | 0.350 | 0.430 | 0.405 | 0.466 | 0.418 |
| spread | 0.358 | 0.407 | 0.416 | 0.471 | 0.417 |

All 13 seasons 2003–15: DVOA 0.389, xEPA 0.380, wEPA 0.393, blend 0.425, spread 0.438 (2–17).
- In-season metrics tie over weeks 2–17: xEPA − DVOA −0.009 [−0.036, +0.022] (2009–15), −0.009 [−0.033, +0.016]
  (2003–15); wEPA − DVOA +0.001 / +0.004.
- DVOA leads in weeks 5–8: xEPA −0.032 [−0.076, +0.010] (p 0.95), −0.035 (2003–15, p 0.97); wEPA −0.048 / −0.031.
  From week 9 on xEPA is level with or ahead of DVOA (+0.015, +0.006 in 2009–15).
- Weeks 2–4: wEPA leads xEPA (−0.065 [−0.140, +0.013] for xEPA), small samples.
- Blend vs DVOA +0.049 [+0.015, +0.082] (2009–15), +0.036 [+0.003, +0.065] (2003–15): mostly early weeks (preseason
  and QB information DVOA lacks; FO's DAVE is DVOA's like-for-like there).
- DVOA added to xEPA (LOSO): +0.007 [−0.001, +0.014] (2003–15), concentrated in weeks 5–8 (+0.016 [+0.007, +0.026]).
  DVOA added to the blend: −0.000 [−0.005, +0.005]. What DVOA has over early xEPA the blend already has.
Caveats: the game set is where the archive has a table (not
random, but unrelated to outcomes). Correction (user): these are point-in-time tables, published with the formula of
the time, so DVOA here has no in-sample head start (unlike the 2020-recomputed finals in dvoa_final.csv).
Read (user): over weeks 2–17 DVOA ties wEPA and leads xEPA on point estimate (gap not significant); the gap is weeks
2–8, xEPA leads from week 9.
Correction: special teams are NOT missing. xEPA and wEPA both pool ST plays (kickoffs, punts, FG, XP: 106,798 of
627,253 plays; R/26), weekly too. ST weighting differs: DVOA adds an ST unit; pooled EPA weights ST per play.
Leads for weeks 5–8: ST weighting in the weekly setting, the 60-play ridge, and opponent adjustment early (FO phases
DVOA's opponent adjustments in over the first weeks; our solve is fully adjusted from week 2).

## Weekly xEPA: phased opponent adjustment and a separate ST term (2026-12-12, `R/84_xepa_phase_st.R`)

xEPA only (user: leave wEPA as is). DEV 2003–15, rest games out. Team rating = λ·adjusted + (1−λ)·unadjusted
(unadjusted = play-value mean − league mean, same 60-play ridge, same columns and weights).
- FO schedule (0 through week 3, 40% after week 4, +10%/week, full from week 10): xEPA alone Δ 1–17 +0.0017
  [−0.0072, +0.0094]; weeks 2–4 +0.008, 5–8 −0.003. Blend +0.0020 [−0.0018, +0.0054] (p 0.13), weeks 2–4 +0.010
  [−0.007, +0.026]; 2009–15 blend 0.395 vs 0.394.
- Fitted λ = n/(n+K): K 1–4 (mostly 2), so the phase-in is short. xEPA alone +0.0011, blend +0.0012 [−0.0009, +0.0031].
- Fully unadjusted: weeks 2–8 about the same as adjusted, weeks 13–17 −0.011 [−0.021, −0.003]. The opponent
  adjustment only pays from midseason on; early it is neutral, not harmful.
- Separate ST term: weight ≈ 0 (−0.02 points per point of net ST EPA per game); xEPA alone −0.0011
  [−0.0018, −0.0005], blend −0.0005. Pooled ST stays.
- Weekly-DVOA games, weeks 5–8: xEPA − DVOA −0.032 (adopted), −0.029 (FO phase), −0.031 (K), −0.030 (unadjusted).
  Neither change closes the weeks 5–8 gap; over 2–17 the FO phase narrows it from −0.009 to −0.002 (2009–15).
Read: opponent adjustment and ST weighting don't explain DVOA's weeks 5–8 lead. The FO phase-in is a small,
non-significant gain in weeks 2–4. Not adopted (user decision pending).

## Weekly xEPA: ridge size by week (2026-12-12, `R/85_xepa_ridge_week.R`)

Ridge R plays per team in the weekly solve, grid 15–480 (adopted 60). DEV 2003–15, rest games out. xEPA only.
- xEPA alone, r by R: flat. Weeks 2–4 rise with R (0.257 at 15 → 0.273 at 60 → 0.282 at 480); weeks 5–8
  0.320–0.325; 13–17 fall slightly with R (0.459 → 0.454). One ridge by LOSO picks 240 in 11 of 13 folds.
- R 240: xEPA alone +0.0023 [−0.0020, +0.0063] (2–4 +0.008, 13–17 −0.002); blend +0.0007 [−0.0012, +0.0026].
- One ridge by LOSO: blend 0.0000; per-bucket ridges (2–4 ≈ 480, 13–17 always 15): blend −0.0024 [−0.0055, +0.0010],
  overfit. R 15: blend −0.0018 (2–4 −0.010).
- Weekly-DVOA games, weeks 5–8, xEPA − DVOA: −0.032 (R 60), −0.025 (R 240), −0.038 (R 15). Not closed.
Read: the ridge is not the lever; 60 is fine. Opponent adjustment (R/84), ST (R/84) and the ridge don't explain
DVOA's weeks 5–8 lead over xEPA alone. R/83: DVOA adds nothing to the blend, so the gap is about xEPA as a
stand-alone metric rather than the weekly prediction. Remaining candidates: per-play scoring (DVOA's success
values vs EPA; R/53's success-rate term had large early weights but no out-of-sample gain in the blend) or noise.

## DVOA's method, from FO's own pages (2026-12-12)

Archived (Wayback) and read: FO "Methods to our Madness" (2008, 2013, 2016 captures), FO Basics (2013), Schatz
"Building a Better Mousetrap" (2003), "DVOA Re-introduced and Refined" / v4.1 (2004), "DVOA Gets Another
Upgrade" / v4.0 (2004), "2002 and 2003 DVOA Ratings Refined" (2004), "DVOA vs. Yards" (2004), "Special Teams
Manifesto" (2004), "Introducing DVOA v6.0" (2009), "Introducing DVOA v7.0" (2012), McCormick "Evolving
Predictive Powers of DVOA" (2005). Copies in data/external/dvoa/methods/ (gitignored). The documented recipe:
- Play value = "success points": success = 45% / 60% / 100% of yards to go on 1st / 2nd / 3rd–4th down = 1;
  fractional below (8 of 10 on 3rd down = 0.54); big plays up to 3 at 10 yards, 4 at 20, 5 at 40+; loss of 3+ = −1;
  TD bonus (+1.5 in v4.0); INT about −6 (by pass length and spot; 4th-down INT small, none in the last 2 min);
  every fumble −1.7…−4.0 by how often that kind is lost, recovered or not; turnovers within 20 of a goal line −1
  more (v4.0). Penalties: DPI and intentional grounding as passes (both sides), false start and delay of game
  (offense only); nothing else. Aborted snaps count against the offense only (v6.0).
- Each play compared to the average in its situation (down, distance, field zone, time remaining, lead or
  deficit; 4th-quarter and end-of-half baselines differ by side, v6.0); red zone ×1.20 offense, ×1.05 defense
  (v7.0, from ×1.25 both); slight indoor penalty for offense. VOA = Σ value / Σ baseline. Normalised each year
  (v7.0). Team ratings compare to the whole offense, not pass/run separately.
- Opponent adjustment by play type: passes by the defense's pass success, runs by its run success, by down and
  location; receivers by RB/TE/WR target. Weekly: phased in from week 4 (40%) to full at week 10.
- ST separate: field-position points over average for FG/XP, net punting, punt returns, net kickoffs, kick
  returns; weather/altitude adjusted; "hidden" opponent kick distance and FG accuracy excluded; blocks as misses.
- FO tested and rejected: home-field adjustment, climate adjustment, pre-4th-quarter blowout adjustment (no gain in
  year-to-year or first-half-to-second-half correlation).

## DVOA-gap hypotheses on weekly xEPA (2026-12-12, `R/86_dvoa_hypotheses.R`)

Each documented DVOA feature that xEPA handles differently → a change to xEPA's play values or columns; weights
refit by nested LOSO; full-season views and weekly ratings (ridge 60) with those weights. "base" reproduces
adopted xEPA exactly. Score (user: gap + guardrails): Δr of xEPA alone vs adopted on the weekly-DVOA games
(weeks 5–8; gap was −0.032 in 2009–15); guardrails: xEPA alone on all games, refit blend, full-season A/B.
Single hypotheses (Δ weeks 5–8 DVOA games 2009–15 [CI] | 2003–15 | full ΔA | xEPA-alone 1–17 | blend 1–17):
- sv_replace (OFF/DEF on success points)  +0.034 [−0.005, +0.075] | +0.033 | −0.030 | −0.0045 | −0.0066 (9–17 −0.016)
- no_third (drop the third-down piece)      +0.016 [−0.013, +0.048] | +0.026 | +0.001 | +0.0019 | −0.0012 (9–12 −0.009)
- opp_type (opp. adjustment by pass/run)    +0.010 [−0.001, +0.021] | +0.007 | +0.000 | +0.0037 | +0.0007 (2–4 +0.012)
- cap40 (runs/completions capped at 40)     +0.009 [−0.004, +0.021] | +0.011 | −0.002 | +0.0000 | +0.0003
- sv_add (success points as extra columns)  +0.008 [+0.002, +0.014] | +0.007 | −0.003 | +0.0018 | +0.0000
- aborted_off                               +0.007 [−0.001, +0.015] | +0.008 | +0.002 | −0.0001 | −0.0005 (B −0.006)
- pen_dvoa (only DVOA's 4 penalties)        +0.006 | −0.001 | −0.001 | +0.0003 | −0.0003
- int_actual (defense gets actual INTs)     +0.003 | +0.007 | −0.004 | +0.0004 | +0.0003
- ≈ 0: cap20, dome, st_hidden, int4th, endhalf, rz_bonus, sack_actual (all |Δ| ≤ 0.002)
- negative: zone_v4 −0.003, drop_2pt_onside −0.003, no_ten −0.006, no_gs −0.007 [−0.013, −0.001], core_only −0.001
  (core_only full ΔA −0.004: sack/incd columns help).
Combinations (stage 2), same columns:
- combo_a = opp_type + cap40 + aborted_off: +0.024 [+0.005, +0.041] | +0.025 | +0.0005 (B −0.011) | +0.0040 | +0.0005
  (xEPA alone: 2–4 +0.006, 5–8 +0.018, 9–12 −0.005, 13–17 −0.003)
- combo_b = combo_a + pen_dvoa + int_actual: +0.027 | +0.027 | −0.005 | +0.0041 | +0.0004
- combo_c = combo_a + no_third: +0.043 [+0.006, +0.080] | +0.049 | +0.000 (B −0.014) | +0.0071 | −0.0005 (9–12 −0.015)
- combo_sv = combo_a + success-point columns: +0.029 | +0.028 | −0.003 | +0.0050 | +0.0002
- success points alone (sv_only): +0.030 in 5–8 but full ΔA −0.041, xEPA alone 1–17 −0.019, blend −0.014.
- Success points as a second in-season blend term with its own fade (with adopted xEPA / opp_type / combo_a):
  blend 1–17 −0.0009 / −0.0004 / −0.0007; weeks 5–8 up to +0.008, weeks 13–17 −0.002 to −0.005.
Read: the weeks 5–8 gap to DVOA can be closed for xEPA as a stand-alone in-season rating (combo_a closes ~3/4
with flat full-season A; combo_c overshoots DVOA), but every gain early is paid for in weeks 9–12 and view B,
and none carries into the blend (the preseason prior already covers the early weeks; R/83). Nothing adopted.

## Reverse-engineering DVOA from play-by-play (2026-12-12, `R/87_dvoa_reverse.R`, `R/88_dvoa_rebuild_ext.R`)

Rebuilt DVOA from the recipe above: success points, down × distance × zone baseline, red-zone weights, DVOA's
penalty and aborted-snap rules, two-way FE opponent adjustment (weekly: FO phase-in), net ST EPA per game as a
stand-in for ST DVOA. Matched to FO's final DVOA (late-2020 re-run, DEV 2001–15, r within season):
- Documented constants: offense 0.966, defense 0.941, O−D 0.974. Without opponent adjustment (VOA) 0.954 / 0.933.
  Plain FE-adjusted EPA on the same plays: 0.964 / 0.940. Season DVOA is, to r ≈ 0.97, EPA.
- Coordinate search on the constants: 0.974 / 0.960. FO's numbers pin down the big-play schedule (best at half the
  documented bonus; surface range 0.048), INT penalty (−4.5 vs −6; 0.023), fumble penalty (as documented; 0.013),
  TD bonus (2.5; 0.011); thresholds, red-zone weights, goal-line turnover extra barely matter (< 0.001).
- Ablations (documented constants): big-play bonus out −0.033 / −0.027; fumble penalty out −0.008 / −0.022; INT
  milder −0.008 / −0.016; loss penalty out −0.010 / −0.014; red zone, goal-line turnovers, thresholds ≈ 0.
- Game-state baseline (down × distance × zone × xEPA's 5 win-probability states, R/88): match falls to
  0.962 / 0.934. Opponent adjustment by play type: unchanged. Neither changes prediction (|Δ| ≤ 0.003).
Weekly (through w−1, constants from other seasons), game differences:
- Tracks FO's weekly DVOA at r 0.94 (weeks 2–8), 0.95 (9–12), 0.965 (13–17).
- Prediction, weekly-DVOA games 2009–15 (2–4 / 5–8 / 9–12 / 13–17 / 2–17): FO DVOA .159/.354/.365/.455/.347;
  rebuilt .159/.369/.352/.440/.343; xEPA .129/.322/.380/.462/.338. The rebuild reproduces DVOA's weeks 5–8 edge
  over xEPA and trails FO late. All DEV games: rebuilt vs xEPA weeks 5–8 +0.009 [−0.026, +0.042], 9–12 −0.028
  [−0.056, −0.003], 13–17 −0.025 [−0.045, −0.005].
- What drives the rebuild's prediction: the big-play bonus (out: 2–17 −0.057 [−0.081, −0.034]). Full opponent
  adjustment from week 2 hurts weeks 2–4 (0.159 → 0.100): FO's phase-in matters early. Constants calibrated to
  match FO predict worse (−0.019 [−0.030, −0.009]): matching DVOA ≠ predicting. Other pieces |Δ| < 0.01, n.s.
- Regression of margin on xEPA + rebuilt + (FO DVOA − rebuilt), by bucket (standardized): weeks 5–8 rebuilt 0.34
  (p < 0.001), xEPA 0.06; weeks 9–12 xEPA 0.35, rebuilt 0.04, residual 0.09 (p 0.02); 13–17 xEPA 0.34, rebuilt
  0.09, residual 0.12 (p < 0.001). FO's residual is not ST (r with ST DVOA ≈ −0.07 to 0; residual of O−D alone
  still predicts late).
- Blend + rebuilt DVOA as a second fading term: 1–17 +0.0013 [−0.0035, +0.0063], weeks 5–8 +0.0047 (p 0.08),
  13–17 −0.0016; 2009–15 0.394 = adopted. Rebuilt DVOA in place of xEPA in the blend: −0.0053 (9–17 −0.019).
Read: DVOA's weeks 5–8 edge comes from its documented scoring, mainly the big-play schedule (bounded credit
that grows to 5 points at 40+ yards) on success-point values, with the phase-in protecting weeks 2–4; xEPA's EPA
scoring is better from week 9 on. FO's published DVOA also holds a late-season signal beyond our rebuild and
beyond xEPA that we haven't identified. None of this improves the blend.

## Follow-ups to the DVOA gap (2026-12-12, `R/89`–`R/91`; machinery `R/_variant_lib.R`)

User decisions after R/86–88: opponent adjustment by play type approved ("a no brainer"), with finer types to try; revisit
the shape of long gains (diminishing value per yard); phase the third-down piece by week (user's idea: pull harder
early); FO's late-season residual tabled. Scoring as R/86: Δr vs adopted xEPA on the weekly-DVOA games (weeks 5–8,
2009–15), xEPA alone on all games by bucket, the adopted blend refit, full-season views A/B; DVOA and wEPA levels shown.

**Play types (`R/89_opp_type.R`, `R/89b_opp_type_mix.R`).** Two-stage solve: coarse-type FE (pass / run / other) with a
fixed intercept per fine type, then ridge-shrunk fine-type deviations; team = own mix × (type level + effects). t3
reproduces R/86 opp_type exactly. nflfastR has no pass length/location before 2006 (passes stay one type there).

| variant | full ΔA | full ΔB | DVOA 5–8 | xEPA 2–4 | 5–8 | 9–12 | 13–17 | 1–17 [95%] | blend 1–17 [95%] |
|---|---|---|---|---|---|---|---|---|---|
| t3 (pass/run/other) | +0.0004 | −0.0007 | +0.010 | +0.012 | +0.004 | +0.001 | −0.002 | +0.0037 [−0.001, +0.008] | +0.0007 [−0.001, +0.003] |
| t3d (scrambles as passes) | +0.0001 | −0.0011 | +0.009 | +0.011 | +0.004 | 0.000 | −0.002 | +0.0031 | +0.0004 |
| depth_100 (short/deep; in/out) | −0.0001 | −0.0045 | +0.002 | +0.030 | +0.001 | −0.003 | −0.001 | +0.0067 | +0.0025 |
| user_300 (+ sideline/middle) | +0.0003 | −0.0049 | +0.006 | +0.027 | +0.003 | −0.004 | 0.000 | +0.0065 | +0.0023 |
| full_100 (6 pass, 7 run cells) | +0.0008 | −0.0041 | +0.004 | +0.036 | +0.003 | −0.004 | +0.001 | +0.0090 [+0.001, +0.017] | +0.0035 [+0.0002, +0.007] |
| t3, no play-mix credit | +0.0014 | −0.0015 | +0.006 | +0.002 | +0.002 | +0.001 | 0.000 | +0.0011 | +0.0012 |
| full_100, no play-mix credit | −0.0025 | −0.0128 | −0.010 | −0.018 | −0.011 | −0.007 | −0.004 | −0.0101 | −0.0023 |

Read:
- Coarse play type: small and positive on xEPA alone (mostly weeks 2–4), neutral on the full season and the blend.
- The finer types' large weeks 2–4 gain is not opponent adjustment. Without credit for the team's play mix, the finer
  types lose everywhere (sample size, as the user expected). The gain comes from the play mix itself: type levels are
  not shrunk, so a team's share of deep passes / outside runs enters at full weight while its team effects are
  ridge-shrunk early. Weeks 2–8, margin ~ xEPA + mix differences: deep-pass share 18.8 points per unit (p 0.10); pass
  share and outside-run share ≈ 0. Costs view B (−0.004) and weeks 9–12.
- Candidate (user's call): early-season deep-pass share (aggressiveness) as its own signal, separate from the
  opponent adjustment.

**Big-play shape (`R/90_big_play_shape.R`, on t3).** Gains past a knee k counted at slope c (lin_k_c; c 0 = cap) or
k + k·ln(1 + (g − k)/k) (log_k), valued as 1st & 10 at the shortened spot; weights refit.
- Compressing from 10 or 20 yards hurts everywhere (lin_10_25 xEPA 1–17 −0.016, blend −0.006; lin_20_0 −0.005).
- Knees of 30–40 help weeks 5–8 (+0.006 to +0.008; DVOA games +0.007 to +0.008) and cost weeks 9–17, so ≈ 0 overall
  (log_30 +0.0008, blend +0.0006).
- Compression in weeks 2–8 only (base weights): e_lin_30_50 +0.0011 [−0.002, +0.004], blend +0.0009 [−0.0005, +0.002];
  weeks 2–4 still slightly negative.
- Offense-only / defense-only / runs-only / passes-only: all within ±0.002.
- Read: long gains carry real information; a gentle early-season compression above 30 yards is the most the data
  supports, worth about +0.001 to the blend. Not recommended.

**Third downs by week (`R/91_third_by_week.R`, on t3; weekly ratings only).** At the adopted pull (offense m 0.5),
B = 0.13 after 2 games, 0.22 after 4, 0.36 after 8, 0.55 at 17: the empirical-Bayes weight already pulls hardest early.
- Pulling harder is worse in every bucket and monotone: offense m 1 −0.0022 [−0.0034, −0.0010], m 2 −0.0040,
  full pull −0.0069 [−0.010, −0.004]; m 2 in weeks 2–8 only −0.0021.
- Pulling less helps: m 0.25 +0.0020 [+0.0005, +0.0036], positive in every bucket, blend +0.0006 [−0.0003, +0.0014].
  Target-noise-aware B (early-down success is itself noisy early) +0.0017 [+0.0001, +0.0033].
- No offense piece in weeks 2–8: weeks 5–8 +0.018 [+0.000, +0.038], weeks 2–4 −0.003; blend +0.0010 (n.s.). Both
  pieces off early: DVOA games 5–8 +0.020, blend +0.0005.
- Defense: m makes little difference; no pull helps weeks 2–8 and costs weeks 9–12 (−0.008).
- Read: the data says the opposite of "pull harder early". Early third-down results carry more signal than the
  formula credits, probably because the target (early-down success over a few games) is noisy too. Candidate (user's
  call): offense pull m 0.25 in the weekly ratings, or the target-noise version (no new constant).

Nothing else adopted; the coarse play type is adopted below.

## Adopted: opponent adjustment by play type, pass/run/other (2026-12-12, user decision)

`R/xepa.R` now runs the two-way FE separately for pass, run and other plays. A team's column is
Σ_t (its own weighted share of type t) × (mu_t + effect_t), centered. Play-mix credit is kept, not shrunk.
- Option `options(xepa_opp_type = FALSE)` restores the earlier version (R/86, R/89, R/89b set it).
- API: callers now pass `solver = function(S, v, w)` (e.g. `solver = fe`) rather than `fe_fun`; the by-type wrapper
  calls the solver once per type. Updated R/35, R/46, R/53, R/65, R/66, R/84, R/85, R/87. In R/53 the sample
  multiplier reaches the per-type solves.
- Teams with no plays yet (2001 week-1 bye, postponed week 2) get the league average for that week.
- Reproduces R/89 t3 exactly: canonical weights and full-season r match to ~1e-14; weekly xEPA matches to 1e-14.
- New weights (median over folds): OFF 41.82, DEF 32.21, sack 0.46, incd −32.13. Full-season view A 0.4265,
  view B 0.3743.
- Weekly files regenerated (R/36, R/37). Blend, all DEV: week 1 0.318, 2–4 0.361, 5–8 0.398, 9–12 0.408, 13–17 0.475,
  1–17 0.392 (unchanged at three decimals; R/89 gain +0.0007). 2009–15: 0.394 vs nfelo_live 0.419.
- xEPA alone, 1–17: +0.0037 [−0.001, +0.008] vs the previous xEPA (weeks 2–4 +0.012, 5–8 +0.004); DVOA games
  weeks 5–8 +0.010. vs wEPA, all games: 0.367 vs 0.356 (previous xEPA 0.364).

## Early-season deep-pass share (2026-12-12, `R/92_deep_share.R`; log `data/processed/logs/deep_share.log`)

R/89b lead: weeks 2–8 margin ~ xEPA + play-mix differences gave deep-pass share +18.8 (p 0.10). Tested as its own
term on the adopted xEPA (pass/run/other). pass_length is missing 2001–05 (87–94% known from 2006), so 2006–15 only;
the base blend was refit on the same seasons. Feature: offense deep share through the previous week, home − away,
shrunk to the league rate by empirical-Bayes pseudo-counts (k 267 attempts; 507 plays; defense faced 631).
- Weeks 2–8 correlations: deep share (per attempt) vs margin 0.016; vs xEPA −0.003; vs QB terms ≈ 0.
- Blend + deep·h (fade, K 16 picked): 1–17 +0.0005 [−0.002, +0.003]; weeks 2–4 −0.002, 13–17 +0.003.
  deep + deep·h: −0.0002. Share of plays: −0.0004 / −0.0011. Defense faced: −0.0005 / −0.0013.
- xEPA + deep (LOSO lm, weeks 2–17): +0.0016 [−0.002, +0.006]; weeks 2–4 −0.0025, 5–17 about +0.003. Coefficient
  steady across folds (23–34 points per unit share), but the share differences are small, so little r moves.
  DVOA games 2009–15, 2–17: +0.003 (n.s.).
- Levels 2006–15, 1–17: blend 0.396 either way; xEPA 0.371, + deep 0.373; wEPA 0.363.
- Read: no early-season signal. Whatever drove the fine play-type gain in weeks 2–4 (R/89) is not deep-pass share as
  such. Not recommended.

## FO's forecasts: DAVE and weighted DVOA vs the blend (2026-12-12, `R/94_dave_weighted.R`; log `data/processed/logs/dave_weighted.log`)

User: compare with FO's forecasting versions, not just total DVOA. The parser (`R/_dvoa_parse.R`) now also reads
DAVE (preseason projection blended with DVOA, printed until weighted DVOA takes its slot around week 8);
dvoa_weekly.csv regenerated, other columns unchanged. DAVE through weeks 1–7: 2009–15 most weeks (2014–15 all;
2011 4, 6, 7), 2006–08 week 7 only. r(DAVE, DVOA) 0.49 after week 1, 0.94 after week 4, 0.99 after week 7.
Weighted DVOA: weeks 8–17 (a few earlier). Game in week w uses FO's table through w−1; rest games out; DEV only.

2009–15, games where FO's number exists (FO best = DAVE, else weighted, else total):

| | 2–4 | 5–8 | 9–12 | 13–17 |
|---|---|---|---|---|
| FO best (DAVE / weighted) | 0.121 | 0.382 | 0.363 | 0.456 |
| total DVOA | 0.159 | 0.354 | 0.365 | 0.455 |
| xEPA | 0.152 | 0.332 | 0.383 | 0.462 |
| wEPA | 0.194 | 0.306 | 0.382 | 0.464 |
| blend | 0.275 | 0.402 | 0.406 | 0.473 |
| nfelo | 0.350 | 0.430 | 0.405 | 0.466 |

- DAVE vs total DVOA: weeks 5–8 +0.028 [+0.005, +0.052]; weeks 2–4 −0.038 (153 games, 6 seasons; n.s.).
- Blend vs DAVE: weeks 2–4 +0.155 [+0.058, +0.245], 5–8 +0.019 [−0.031, +0.066]. nfelo vs DAVE: +0.229 / +0.048.
- Weighted vs total DVOA, weeks 9–17: −0.002 / 0.000 (r between them 0.99). Weighting doesn't improve DVOA's
  prediction here. Blend vs weighted: 9–12 +0.044 [−0.001, +0.091], 13–17 +0.018 (n.s.).
- Blend vs FO best, all buckets: +0.052 [+0.023, +0.079]; nfelo vs FO best +0.071.
- Added to the blend (LOSO): DAVE −0.020 (weeks 2–4 −0.052, overfit on few games; 5–8 +0.002); weighted −0.000;
  FO best −0.005. Added to xEPA alone: weeks 5–8 +0.030 [+0.013, +0.050], as R/83.
- Late residual: weeks 9–17, margin ~ xEPA + DVOA: DVOA 2.2 (p 0.03); ~ xEPA + weighted: 2.3 (p 0.01); with both,
  neither is significant (collinear). Weighting does not explain FO's late signal; it is common to both versions.
- Read: FO's forecasts don't change the picture. DAVE beats pure DVOA in weeks 5–8 (preseason information), but
  the blend matches DAVE there and is far ahead in weeks 2–4. Weighted DVOA predicts like total DVOA. Nothing from FO
  adds to the blend; nfelo remains the benchmark to close in weeks 1–8.

## Which play-mix piece drove the fine types' weeks 2–4 gain (2026-12-12, `R/93_mix_pieces.R`; log `data/processed/logs/mix_pieces.log`)

User asked after R/92. `fe_types` gained `keep` (fine types whose own level is kept; the rest of that coarse type
share their weighted mean) and `side` (mix credit on offense, defense or both). Weekly-only variants on the depth
split (short / deep / no-depth passes; inside / outside / unknown runs; lam_f 100) with the adopted t3 weights;
dq_all reproduces R/89 depth_100 to 0.000 in weeks 2–4. Δr of xEPA alone vs adopted (t3), weeks 2–4 [95%]:
- dq_all +0.018 [−0.003, +0.038]; dq_none (fine deviations, no within-type mix credit) −0.011. Relative to dq_none,
  the mix pieces add: pass levels +0.020, deep vs other passes +0.017, runs +0.010, no-depth passes (mostly sacks)
  +0.007; mix credit on offense only +0.009, defense only +0.005, both +0.029. No single piece carries it.
- By era: 2003–05 (no pass depth; only the run split acts) dq_all +0.026, dq_none +0.014; 2006–15 dq_all +0.016,
  dq_none −0.018. The fine deviations alone flip sign between eras.
- Every version that gains in weeks 2–4 loses in 5–12 (dq_all −0.002 / −0.003); 1–17 at most +0.004.
- Read: the weeks 2–4 gain is diffuse: a little from each piece of play mix, needing both sides at once, not
  additive, and inside the noise of each piece. It is not sacks (no-depth passes are the weakest piece) and not deep
  passing by itself (R/92). No clean early-season signal to build on; finer play types closed.

## Fully separate opponent adjustment by fine play type (2026-12-13/14, `R/95_opp_sep_fine.R`; log `data/processed/logs/opp_sep.log`)

User: adjust each fine type on its own, as t3 does for pass and run (R/89 shrank fine types toward pass/run). Each
fine type its own two-way solve, no pull toward the team's pass or run rating; unknown-gap runs folded into inside
(depth/user) or middle (full) runs; sep_full uses a 1-play ridge in the full-season solve (a team can lack a run-gap
cell in half a season). *_nolev: same solves, each type's level set to its pass/run/other mean, so only the opponent
adjustment differs from t3. Weights refit; Δr vs t3 (adopted), all DEV:

| variant | full ΔA [95%] | ΔB | DVOA 5–8 | xEPA 2–4 | 5–8 | 9–12 | 13–17 | 1–17 [95%] | blend 1–17 |
|---|---|---|---|---|---|---|---|---|---|
| sep_depth | −0.0044 [−0.007, −0.002] | −0.001 | −0.009 | +0.007 | +0.001 | −0.008 | −0.006 | −0.0017 [−0.011, +0.007] | −0.0005 |
| sep_user | −0.0041 [−0.007, −0.001] | −0.000 | −0.007 | +0.001 | +0.006 | −0.014 | −0.008 | −0.0035 | −0.0017 |
| sep_full | −0.0048 [−0.009, −0.001] | −0.004 | −0.024 | −0.008 | +0.002 | −0.023 | −0.014 | −0.0106 | −0.0047 |
| sep_depth_nolev | −0.0084 | −0.001 | −0.017 | −0.013 | −0.018 | −0.005 | −0.009 | −0.0110 [−0.019, −0.003] | −0.0043 |
| sep_user_nolev | −0.0084 | +0.000 | −0.016 | −0.016 | −0.015 | −0.011 | −0.011 | −0.0131 [−0.022, −0.003] | −0.0058 |
| sep_full_nolev | −0.0101 | −0.004 | −0.033 | −0.048 | −0.026 | −0.018 | −0.018 | −0.0275 [−0.042, −0.013] | −0.0112 |

- 2006–15 only (pass depth/location recorded): same picture (sep_depth 1–17 −0.0017, sep_full −0.0120, nolev −0.011
  to −0.029).
- Levels, all games 1–17: xEPA t3 0.367, sep_depth 0.366, sep_user 0.364, sep_full 0.357; wEPA 0.356. Blend t3
  0.392, sep 0.387–0.391.
- Read: fully separate fine-type adjustment is worse than pass/run/other everywhere that counts: full season view A
  (significant for all), weeks 9–17, the DVOA games and the blend; the finer the split, the worse. The adjustment
  alone (nolev) loses significantly; the only early gain (sep_depth weeks 2–4 +0.007) is again play-mix credit.
  Too few plays per fine type per team for a separate opponent adjustment. Confirms R/89; finer types closed.

## R/60 metric table rerun with the pass/run/other xEPA (2026-12-15)

xEPA as predictor of future margin: split half 0.562 (was 0.561), late season 0.506 (15 seasons; was 0.507) and 0.483
(7 DVOA seasons; was 0.484), next season 0.424 (unchanged). wEPA 0.554 / 0.501 / 0.484 / 0.404; DVOA – / – / 0.475 /
0.423. Other rows identical. Read: the play-type adjustment is neutral at this level; its gain was weekly (weeks 2–4).

## Third-down offense pull: grid 0–0.5 (2026-12-15, `R/91_third_by_week.R`)

User: is anything between 0.25 and 0.5 better? Weekly ratings only. Δr vs m 0.5 (season r, weeks 1–17, averaged):
m 0 / 0.1 / 0.15 / 0.2 / 0.25 / 0.3 / 0.35 / 0.4 / 1: xEPA +0.0037 / +0.0039 / +0.0033 / +0.0028 / +0.0022 / +0.0017 /
+0.0012 / +0.0008 / −0.0025; blend +0.0007 / +0.0012 / +0.0011 / +0.0009 / +0.0008 / +0.0007 / +0.0005 / +0.0003 / −0.0010.
- Smooth, best near 0.1; no interior peak between 0.25 and 0.5.
- m picked leave-one-season-out: blend +0.0012 (se 0.0010; 0.1 in every fold), xEPA +0.0020 (se 0.0020).
- Read: leans toward a lighter pull, not clearly above noise. Recommendation (user's call): keep 0.5; 0.25 as a VAL side test.

Big-play shape (R/90): dropped (user, 2026-12-15).

## Home-field terms: rest, body clock, cold, division (2026-12-15, `R/96_home_terms.R`)

User approved testing four game-level terms on the blend (xEPA unchanged), plus PIT/GB/SEA, which the user named as strong
home fields before seeing their numbers. Ridge on the terms, lambda inner LOSO, outer LOSO 2003–15, rest games out.
Descriptives (2001–15): league home margin 2.52 (2.80 / 2.12 / 2.64 by five seasons; no trend); stadium-to-stadium sd of the
true edge ≈ 0.45, odd/even seasons r −0.14. Extra edge: SEA +1.8 (se 0.9), GB +1.4 (0.9), PIT +0.5 (0.8), ARI +1.1 (1.0);
the three together +1.25 (0.5). Conditions, teams held fixed: pass EPA in wind > 15 mph −0.065 (t −5.5) vs good outdoor
weather, indoors −0.017 (t −1.8); FG indoors better than good outdoor weather (logit +0.135, p 0.03), wind −0.405.

| Δr vs blend | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 [95%] | ΔMSE (se) |
|---|---|---|---|---|---|---|---|
| rest (wk 2+) | 0 | +0.003 | +0.001 | +0.002 | −0.001 | +0.0010 [−0.002, +0.003] | −0.24 (0.32) |
| west (1pm ET or earlier) | +0.004 | +0.001 | +0.002 | +0.001 | −0.001 | +0.0012 [−0.002, +0.004] | −0.12 (0.23) |
| cold (climate normal) | +0.010 | +0.001 | +0.001 | 0.000 | 0.000 | +0.0024 [+0.001, +0.005] | +0.05 (0.17) |
| div | −0.009 | +0.002 | +0.006 | +0.002 | −0.002 | −0.0001 [−0.005, +0.004] | −0.23 (0.21) |
| loud3 | +0.020 | +0.003 | −0.002 | +0.004 | +0.002 | +0.0053 [−0.000, +0.012] | −0.47 (0.31) |
| four | +0.009 | +0.007 | +0.011 | +0.006 | −0.003 | +0.0061 [+0.000, +0.012] | −0.79 (0.53) |
| five | +0.021 | +0.010 | +0.009 | +0.008 | −0.001 | +0.0093 [+0.002, +0.016] | −1.12 (0.63) |

- Unpenalized points: rest +0.29/day (t 2.9), west +2.17 (t 2.3), cold +0.27 per 10F (t 1.3), div −1.07 (t −2.2), loud3 +2.47
  (t 2.9). Shrunk in the joint fit: +0.20, +1.6, +0.2–0.3, −0.8, +1.9.
- Levels 1–17, 2003–15: blend 0.392, four 0.398, five 0.401, spread 0.413. 2009–15: 0.394 / 0.398 / 0.403, nfelo 0.419.
- Cold's r gain is mostly week 1, i.e. a smaller edge at hot stadiums in September, and its MSE does not improve.
- Caveats: the four terms were picked after about 20 splits of our DEV misses, so DEV flatters them; better in only 8 of 13
  seasons. loud3's reputation was partly earned in these seasons.
- Fade speed: with the pass/run/other xEPA the blend's own inner LOSO now picks K 16 in 9 folds and 8 in 2011–14 (R/81's
  "16 in all 13" predates that change).
- Nothing adopted; user's call.

## Every stadium, rest type, travel (2026-12-15, `R/97_stadium_rest_travel.R`)

User, after R/96: every stadium 2001–15 with noisy ones pulled toward 0; bye vs a few extra days vs short week instead of
points per day; longer travel (cross-country, international) on offense and defense.

**Stadiums.** Mixed model on 3,798 games: season home edge + team-season strength (diffuse, i.e. home vs road of the same team)
+ random stadium edge, REML. First version shrank team strengths too, and lasting good/bad teams leaked into their stadiums
(NE raw −0.5 → +1.4; sd 1.40, p 0.003): wrong, discarded. Corrected: true stadium sd 0.96 points (p 0.09; 0.4–1.3 leaving one
season out), so 15 seasons keep about 40% of a raw edge. Top: BAL +1.0, SEA +0.7, STL +0.7, MIN +0.7, GB +0.6; bottom: CAR −1.0,
WAS −0.7, OAK −0.6, ATL −0.5, PHI −0.5; PIT +0.3, ARI +0.4; every posterior se ≈ 0.8–0.9. This supersedes R/96's moment estimate (sd 0.45).
Held out: stadium edges +0.0008 [−0.003, +0.005] on the blend, MSE +0.24 (se 0.32, worse); on top of the four terms +0.0008 and
a smaller MSE gain (−0.55 vs −0.77). loud3 in the blend stays +2.2 to +2.4 (se 1.2) with team-quality controls, against +1.25 (0.5)
from scores.

**Rest.** Points on top of the blend: bye +1.94 (se 0.72), mini-bye (9–11 days) +0.23 (0.86), 6 days −0.27 (0.68). Short weeks (≤ 5 days)
hit both teams in all but 3 of about 130 games: not testable. EPA/play: bye offense +0.019 (t 2.7), bye defense −0.014 (t −2.0).
Bye flag vs points per day: same held-out r (Δ −0.0001).

**Travel.** Points: per 1,000 miles +0.65 (se 0.37); over 2,000 miles +0.93 (0.81); visitor 2+ zones east +2.27 (0.74), of which kickoff
≤ 1pm ET +2.64 (0.85, n 300) and later +0.19 (1.47, n 90); 2+ zones west +1.04 (0.75). Miles add nothing once west is in (+0.19, se 0.44).
EPA/play (same team elsewhere as reference): 2+ zones east offense −0.036 (t −2.4), defense +0.028 worse (t 1.9); over 2,000 miles
offense +0.006 (n.s.), defense +0.024 worse (t 2.5). Abroad: 15 games, no readable effect. Held out: miles +0.0002, long −0.0011,
zones +0.0026 [−0.002, +0.007], west +0.0012.

**Four terms with bye for days:** +0.0061 [+0.000, +0.012], MSE −0.77 (se 0.53); bye +1.45, west +1.6, cold +0.3, div −0.8 (shrunk).

**EPA note.** nflfastR's EP model has home and roof as inputs, so EPA is net of the average home and dome effect (home minus away
pass/run EPA ≈ 0.01 points per game against a 2.5-point margin). R/96's "indoors −0.017 pass EPA" is therefore not evidence that domes
don't help passing; see yards/completions instead (logged below).
Dome passing, teams and home field held fixed, vs good outdoor weather (≤ 10 mph, 50F+): completion +0.7 pct points (t 2.2), net yards
per pass play +0.06 (t 1.0); wind > 15 mph −2.9 pct points (t −6.7), −0.45 yards (t −5.4). So a small dome help, a large wind cost.
Nothing adopted; user's call.

## Adopted: four home-field terms in the blend (2026-12-15, user decision)

`R/_home_terms.R` (sourced by R/46) builds ht_bye, ht_west, ht_cold, ht_div; `stageB_smooth()` adds them, ridge-shrunk (lambda by inner
LOSO, 1000 in every fold), K picked on the blend without them. `options(home_terms = FALSE)` restores the earlier blend; the studies that
rebuild the blend by hand (R/53, 81, 82, 84–86, 88, 92, 96, 97) set it. R/97 asserts the adopted code equals its four_bye variant (< 1e-6).
`_variant_lib.R` now scores variants on the adopted blend.
- Weights (median over folds): bye +1.45, West Coast early +1.59, cold +0.30 per 10F below 60F, division −0.83, home 2.70 (2.54 without
  the terms). Blend: pre −0.37 + 1.24·h, xEPA 2.38 − 1.69·h, qbv 0.50, qbc −1.09; K 16 in 9 folds, 8 in 2011–14.
- 2003–15, weeks 1 / 2–4 / 5–8 / 9–12 / 13–17 / 1–17: 0.327 / 0.368 / 0.409 / 0.414 / 0.473 / 0.398 (was 0.392); spread 0.413.
- 2009–15: 0.308 / 0.391 / 0.414 / 0.406 / 0.469 / 0.398 (was 0.394); nfelo 0.419, gap −0.0215 [−0.042, +0.004].
- Third-down pull on the new blend: m 0.25 +0.0009, m 0.1 +0.0013, nested pick +0.0009 (se 0.0013). Same read as before.
- Stadium edges not adopted: if the estimates were right (sd 0.96, reliability about 0.4) the MSE should fall by about 0.4; held out it rose
  by 0.24 (se 0.32).

**Decisions (user, 2026-12-15):** third-down offense pull stays at 0.5. Side tests for VAL look #2 (ask before running): new_oc, d_wr, third-down
offense pull 0.25, stadium edges (R/97, shrunk).

## Rain and snow (2026-12-15, `R/98_rain.R`)

User: rain should suppress the pass offense and help the pass defense. Weather text, outdoor games 2001–15 (165 with rain falling, 43 snow,
2,399 dry; forecast-only descriptions left out), team-season offense and defense fixed effects, home, wind and cold held fixed.
- Rain: pass EPA −0.060 (t −4.1), completion −3.6 pct points (t −6.7), net yards per pass play −0.44 (t −4.5); INT, sacks, air yards no change;
  pass share −1.2 pct points (t −2.6). Runs: EPA −0.007 (n.s.), fumbles +0.3 pct points (t 1.8). Field goals worse (logit −0.37, t −3.2).
  Total points −2.9 (se 1.1), and −2.6 (1.05) against the closing total.
- Snow (43 games): pass EPA −0.041 (n.s.), yards per run +0.34 (t 2.2), total +3.1 (n.s.).
- Margin: home team vs the spread +0.9 in wet games (se 1.1), no edge. Favorites beat the spread by more when wet (slope +0.59, t 3.2; about 200
  games, one of many cuts and against the idea that rain levels teams): not used.
- Size in the ratings: 0.7 rain games per team-season (of those with usable weather text; max 5). A rain game costs each offense about 2.1 points
  of pass EPA in that game: over a season about −0.13 points per game on offense and +0.13 on defense. Both teams throw in the same rain, so the
  net rating moves by only 0.04 points per game (sd; max 0.19). Not adopted in xEPA for that reason. It matters more for totals, and for
  offense or defense ratings read on their own.

## Metric test, game by game (2026-12-18, `R/60_metric_cross.R`; user)

User: the team-level target (mean margin of the other half) is not adjusted for opponents. Added a game-level version of each window: each
game in the target window is predicted by home rating − away rating (same predictor ratings as before); r with the home margin within
season, averaged. Opponents are in the prediction, nothing is estimated on the target half; home field is a constant and drops out of r.
Team-level tables unchanged. HOU 2002 games left out of W3 (no 2001 rating). Paired differences: mean over seasons of the season
differences, se = sd / sqrt(seasons). Ratings cached in `metric_cross_ratings_dev.rds`, per-season r in `metric_cross_games_dev.parquet`.
(First summary had a wrong se column, r overwritten by its mean first; redone from the parquet, script fixed.)

Rest games out (all games within ±0.004):

| Window | margin | EPA | wEPA | DVOA | xEPA | xEPA − EPA (se) |
|---|---|---|---|---|---|---|
| Split half, 15 seasons (3,798 games) | 0.370 | 0.375 | 0.385 | – | 0.395 | +0.020 (0.010) |
| Late season, 15 seasons (926) | 0.412 | 0.425 | 0.441 | – | 0.448 | +0.023 (0.016) |
| Late season, 7 DVOA seasons (428) | 0.409 | 0.424 | 0.437 | 0.429 | 0.443 | +0.019 (0.027) |
| Next season, 14 pairs (3,534) | 0.247 | 0.256 | 0.253 | 0.263 | 0.265 | +0.008 (0.008) |

- Same order as the team-level test: xEPA > wEPA > plain EPA > margin > ypp. xEPA − wEPA +0.010 (0.007) split half, +0.006 (0.012) late,
  +0.012 (0.010) next season. xEPA − DVOA +0.015 (0.023) late, +0.001 (0.010) next season (DVOA finals recomputed in 2020: in-sample).
- Past margin is closer to EPA here than at team level (split half −0.004 vs −0.019). I had expected the team-level test to flatter
  margin (schedule shared by the halves); it is the other way round. The game-level test is the fairer one for all measures.
- r is lower than at team level (single games are noisier than 4–8 game averages): compare measures within a test, not across tests.

## Blend vs EPA, DVOA, nfelo and FiveThirtyEight, week by week (2026-12-18, `R/83_dvoa_weekly_compare.R` rerun; user)

Each game predicted from information before it (in-season measures through week w−1); r within season × week bucket, averaged;
rest games out. Current blend (pass/run/other xEPA, home terms). Added plain EPA (same opponent adjustment and ridge as xEPA) and
FiveThirtyEight's Elo (data/external/fte/nfl_elo.csv, Wayback copy 2023-04-27; matched 3,295 of 3,295 games, by teams and final
margin because 538 lists two 2005 games with the other home team): `fte_elo` plain Elo, market-free (week-1 rating = last final
reverted 1/3 to 1505, exact for all 478 team-seasons); `fte_qb` QB Elo, whose preseason rating is 2/3 Vegas win totals since 1990
(538 methodology page): market-informed. 538 tuned both on all of history. (A first attempt never ran: the wait loop matched its own
command line.)

All games, weeks 1–17 (EPA/xEPA have no week 1; their 1–17 value is weeks 2–17):

| | 1 | 2–4 | 5–8 | 9–12 | 13–17 | 1–17 |
|---|---|---|---|---|---|---|
| **2003–15** blend | 0.327 | 0.368 | 0.409 | 0.414 | 0.473 | 0.398 |
| plain EPA | – | 0.255 | 0.334 | 0.376 | 0.443 | 0.352 |
| 538 Elo (market-free) | 0.291 | 0.350 | 0.373 | 0.394 | 0.444 | 0.370 |
| 538 QB Elo (market preseason) | 0.338 | 0.388 | 0.386 | 0.406 | 0.460 | 0.396 |
| closing spread | 0.366 | 0.407 | 0.403 | 0.422 | 0.466 | 0.413 |
| **2009–15** blend | 0.308 | 0.391 | 0.414 | 0.406 | 0.469 | 0.398 |
| nfelo | 0.361 | 0.439 | 0.430 | 0.405 | 0.461 | 0.419 |
| 538 QB Elo | 0.321 | 0.425 | 0.395 | 0.399 | 0.446 | 0.397 |

Blend minus (1–17, 95% CI): EPA +0.064 [+0.042, +0.088]; 538 Elo +0.028 [+0.007, +0.054]; 538 QB Elo +0.002 [−0.013, +0.023];
spread −0.015 [−0.033, +0.006] (2003–15); nfelo −0.022 [−0.042, +0.004] (2009–15).
Games with a DVOA table the week before (weeks 2–17, 2,000 games, 2003–15): blend 0.430, DVOA 0.389, xEPA 0.386, EPA 0.377,
wEPA 0.393, 538 Elo 0.399, 538 QB Elo 0.423, spread 0.438. Blend − DVOA +0.041 [+0.007, +0.070]; xEPA − DVOA −0.003
[−0.026, +0.022] (was −0.009 before the pass/run/other change); xEPA − EPA +0.009 [−0.014, +0.032].
Read: the blend clearly beats every market-free benchmark (EPA, DVOA, 538 Elo); it is level with 538's QB Elo, whose preseason is
mostly the betting market, and behind nfelo and the spread only in weeks 1–4.

## Blend vs DAVE, not DVOA (2026-12-19, `R/83_dvoa_weekly_compare.R`; log `data/processed/logs/83_dvoa_weekly_compare.log`)

User: the blend's FO counterpart is DAVE (preseason projection + DVOA), not total DVOA. R/83 now reads DAVE and
weighted DVOA (as R/94) and pairs the blend with `fo` = DAVE, else weighted, else total DVOA; xEPA and wEPA stay
paired with total DVOA (all in-season only). DAVE printed through week 7, so games in weeks 2–8: 584 (529 in
2009–15; 2–4 only in 2009, 2010, 2012, 2014, 2015). Week in, rest games out, DEV; adopted blend (R/94 had the
2026-12-12 blend). Other R/83 numbers unchanged.

Games with DAVE, 2009–15:

| | 2–4 | 5–8 |
|---|---|---|
| DAVE | 0.121 | 0.382 |
| total DVOA | 0.159 | 0.354 |
| blend | 0.281 | 0.416 |
| 538 QB Elo | 0.335 | 0.390 |
| nfelo | 0.350 | 0.430 |
| spread | 0.358 | 0.407 |

- Blend − DAVE: 2–4 +0.161 [+0.059, +0.249]; 5–8 +0.034 [−0.017, +0.084]; 2–8 +0.087 [+0.037, +0.133].
  All seasons with DAVE (2006–15): 2–8 +0.066 [+0.013, +0.105].
- DAVE − DVOA: 5–8 +0.028 [+0.005, +0.052]; 2–4 −0.038 (n.s., 153 games). DAVE's preseason part helps only from
  week 5 on here; in weeks 2–4 it predicts worse than any other rating.
- Blend − FO forecast (DAVE / weighted / total), DVOA game set, weeks 2–17: 2009–15 +0.056 [+0.028, +0.083]
  (2–4 +0.161, 5–8 +0.033, 9–12 +0.043, 13–17 +0.016); 2003–15 +0.041 [+0.009, +0.068]. FO forecast − DVOA over
  weeks 2–17: 0.000 (weighted DVOA ≈ total DVOA after week 8).
- Read: against FO's own forecast the blend is ahead by about the same margin as against total DVOA (+0.041 both,
  2003–15); the gain is concentrated in weeks 2–4, where DAVE is weakest.

## Game-weighted scoring: RMSE in points and game-weighted r (2026-12-19, `R/_points_scorer.R`, R/83; log `data/processed/logs/83_dvoa_weekly_compare.log`, tables `points_scores_dev.parquet`)

User (checking 2014 by hand, R/99): the R/46 scorer averages r over season × week-bucket cells with equal weight, so
week 1 (16 games) counts as much as weeks 13–17 (~78). Proposed instead: every game counts once. New scorer:
- RMSE in points: each method calibrated to a home margin, margin ~ 0 + home + x, per week bucket, fit on the other
  seasons of the same game set (LOSO; neutral sites get no home edge). Closing spread also scored as quoted.
- Game-weighted r: r within season × bucket, averaged with weights = games per cell.
- Paired bootstrap, games resampled within cells, same draws for all methods (1000).
Same picture as the equal-weight scorer; no ordering changes.

All games, 2009–15 (1,781 games; EPA/xEPA weeks 2–17, 1,669):

| | RMSE 1–17 | RMSE 2–17 | r_w 1–17 | r_w 2–17 |
|---|---|---|---|---|
| home field only | 15.2 | 15.3 | – | – |
| blend | 13.8 | 13.9 | 0.420 | 0.427 |
| xEPA | – | 14.1 | – | 0.381 |
| plain EPA | – | 14.3 | – | 0.360 |
| 538 Elo | 14.0 | 14.0 | 0.392 | 0.401 |
| 538 QB Elo | 13.8 | 13.9 | 0.414 | 0.420 |
| nfelo | 13.7 | 13.8 | 0.432 | 0.437 |
| closing spread (as quoted) | 13.7 | 13.8 | 0.429 | 0.432 |

Blend − other, RMSE (points; negative = blend better) [95%]: EPA (2–17) −0.42 [−0.59, −0.25]; 538 Elo −0.19
[−0.34, −0.04]; 538 QB −0.04 [−0.18, +0.08]; nfelo +0.06 [−0.06, +0.19]; spread as quoted +0.06 [−0.06, +0.19].
Weeks 2–4: vs nfelo +0.34 [+0.01, +0.66], vs spread +0.22 (n.s.); from week 5 on, within ±0.07 of both.
xEPA − EPA (2–17): −0.14 [−0.24, −0.03]; r_w +0.020.
2003–15 (3,295 games): blend 13.6, spread 13.6, 538 QB 13.7, 538 Elo 13.8; blend − spread +0.07 [−0.02, +0.17],
− 538 QB −0.05 (n.s.), − 538 Elo −0.19 [−0.29, −0.08], − EPA (2–17) −0.36 [−0.47, −0.24].

DVOA game set, weeks 2–17, 2003–15 (2,000 games): RMSE blend 13.8, FO forecast 14.0, DVOA 14.0, xEPA 14.0.
Blend − FO forecast −0.20 [−0.35, −0.06] (r_w +0.032 [+0.009, +0.053]); blend − DVOA −0.25 [−0.40, −0.11];
xEPA − DVOA −0.03 [−0.14, +0.07]; FO forecast − DVOA −0.05 (n.s.).
DAVE game set, weeks 2–8, 2009–15 (529 games): RMSE blend 14.2, DAVE 14.6, DVOA 14.7, nfelo 14.0. Blend − DAVE
−0.37 [−0.63, −0.12] (weeks 2–4 −0.66 [−1.15, −0.25]); blend − nfelo +0.15 (n.s.). Game-weighted r of DAVE in
weeks 2–4 is 0.181 (equal-weight 0.121: two small-cell seasons were very low).

Read: in points, the blend is 1.4 points better than home field alone (15.2 → 13.8) and within 0.06 points of nfelo
and the closing spread over a full season; the gap is in weeks 1–4. Against market-free ratings it is ahead by
0.2 (538 Elo, FO's forecast) to 0.4 points (plain EPA). Which scorer becomes the headline is the user's decision.

## Decision: RMSE in points is the scoring measure (2026-12-20)

User: "switch the README to RMSE and adopt it for VAL". Headline score for game predictions from now on, including
VAL look #2 and TEST: RMSE in points over all regular-season games (each game once; rest games out), with ratings
not in points calibrated per week bucket on the other seasons (`R/_points_scorer.R`), closing spread as quoted.
Reported alongside: game-weighted r and the week-bucket breakdown. The equal-weight cell-average r (R/46 scorer)
stays in the DEV scripts for continuity but is no longer the headline. README comparison tables switched to RMSE.
For VAL the calibration lines are fit on DEV (2001–15) and frozen with the model, not refit on VAL.

## Preseason ratings compared (2026-12-20, `R/100_preseason_compare.R`; log `data/processed/logs/100_preseason_compare.log`)

User: how do our preseason ratings compare with market and non-market ones; how well do they predict week 1?
Team ratings fixed before week 1, home − away, scored by RMSE in points (R/_points_scorer.R; each calibrated with
home on the other seasons; spread as quoted). Test 1: week-1 games. Test 2: the same rating never updated, all games
weeks 1–17 (bigger sample). Rest games out, DEV. Ours: stage A (s−1 xEPA, s−2, qbp) with qbp frozen at each
team's week-1 starter. First run used the game-day qbp (the game's actual starter: 22% of team-games differ from
week 1), which flattered ours in test 2; R/74 now also writes team-side QB terms (rerun with tag _tg: game terms
identical to the adopted file, max diff 0), and the game-day version is kept as `ours_gameqb` for reference.

RMSE (points), 2003–15 (week 1: 208 games; season: 3,295):

| | market? | week 1 | held fixed, weeks 1–17 |
|---|---|---|---|
| home field only | – | 13.92 | 15.03 |
| ours | no | 13.26 | 14.40 |
| ours without QB projection | no | 13.24 | 14.49 |
| last season's xEPA | no | 13.38 | 14.54 |
| last season's margin per game | no | 13.60 | 14.58 |
| 538 Elo | no | 13.38 | 14.48 |
| 538 QB Elo | win totals | 13.22 | 14.30 |
| closing spread | yes | 12.93 | – |

2009–15 (112 / 1,781 games): ours 12.56 / 14.46; nfelo 12.44 / 14.38; 538 QB 12.57 / 14.34; spread 12.22 (week 1).
Ours minus (2003–15) [95%]:
- Week 1: 538 Elo −0.12 [−0.42, +0.17]; last margin −0.34 [−0.67, −0.01]; last xEPA −0.12 (n.s.); 538 QB +0.04
  [−0.20, +0.28]; spread +0.33 [+0.01, +0.65]; nfelo (2009–15) +0.11 [−0.25, +0.47]. Our week-1 blend (adds the
  home-field terms) = ours (0.00).
- Held fixed: 538 Elo −0.08 [−0.17, −0.00]; last xEPA −0.14 [−0.20, −0.06]; last margin −0.18 [−0.26, −0.09];
  538 QB +0.10 [+0.02, +0.17] (weeks 2–4 +0.32 [+0.12, +0.53]); nfelo (2009–15) +0.07 [−0.04, +0.19].
- QB projection: week 1 +0.02 (no help), held fixed −0.08 [−0.14, −0.03]. Game-day starter instead of the week-1
  starter: −0.14 [−0.20, −0.07], mostly weeks 13–17 (15.27 → 14.97).
- 538 QB Elo − 538 Elo (what the market win totals add to the same Elo): week 1 −0.16 (n.s.), held fixed −0.18
  [−0.24, −0.12].
Read: our preseason rating is the best market-free one (ahead of 538 Elo, last season's margin and last season's
xEPA) and about 0.1 points behind the market-informed preseason ratings (538 QB Elo, nfelo) over a season, most of
it in weeks 2–4; the closing spread is 0.33 ahead in week 1. Week 1 alone (208 games) cannot separate the
preseason ratings from each other; only the spread stands out.

## xEPA drop-one test (2026-12-20, `R/101_xepa_drop_one.R`; log `data/processed/logs/101_xepa_drop_one.log`)

User: lay out each xEPA adjustment's impact (walkthrough doc). The last ablation (R/32, 2026-12-07) predates the
third-down pull, inside-10 scale, game script, blocked kicks and the play-type opponent adjustment. Each variant drops
one piece of the adopted xEPA; weights refit (nested LOSO, R/_variant_lib.R). Scored on: full-season view A r
(XEPA_R's 0.4265), weekly xEPA alone weeks 2–17 RMSE, the preseason rating (s−1, s−2 rebuilt from the variant, stage A
refit) on week 1, and the adopted blend (stageB_smooth) refit with both, weeks 1–17, 2003–15, 3,295 games. QB terms
fixed. Checks: base reproduces XEPA_R (max diff 9e-15), the adopted p_xepa / p2_tot (1e-14), G$xepa (r 1.000000) and
the adopted blend (1e-13).

Worth of each piece (positive = it helps): blend = RMSE without − with, points [95%]; r = full-season r with − without.

| piece | blend | r | weekly xEPA alone |
|---|---|---|---|
| fumble recovery | +0.010 [−0.010, +0.031] | +0.0019 | +0.010 |
| INT return | −0.002 [−0.014, +0.011] | +0.0037 [−0.0002, +0.0075] | +0.003 |
| INT model | +0.005 [−0.010, +0.021] | +0.0043 [+0.0001, +0.0084] | −0.001 |
| sack depth | +0.001 | +0.0007 | +0.001 |
| FG make probability | 0.000 | +0.0020 | +0.004 |
| kneels and spikes out | +0.020 [+0.010, +0.030] | +0.0002 | +0.021 [+0.009, +0.032] |
| third downs | +0.006 [−0.037, +0.046] | −0.0007 [−0.0119, +0.0115] | +0.003 |
| inside both 10s | +0.005 [−0.010, +0.020] | +0.0006 | +0.007 |
| game script | +0.006 [−0.003, +0.016] | +0.0005 | +0.018 [+0.006, +0.029] |
| blocked kicks | +0.002 | +0.0021 | +0.002 |
| opp. adjustment by play type | −0.001 [−0.015, +0.013] | +0.0004 | +0.015 [−0.004, +0.034] |
| sack column | 0.000 | 0.0000 | 0.000 |
| incd column | +0.010 [+0.001, +0.020] | +0.0036 [+0.0012, +0.0060] | +0.015 [+0.005, +0.025] |
| all ten play-value pieces | +0.044 [−0.015, +0.097] | +0.0139 [−0.0003, +0.0308] | +0.044 [−0.027, +0.117] |

All ten off: preseason week 1 +0.067 [−0.071, +0.200]; the single pieces sum to about +0.053 on the blend, so the
effects are close to additive. Blend by part of the season (all ten off): week 1 +0.081, 2–4 +0.018, 5–8 −0.064,
9–12 +0.088, 13–17 +0.095.
Read: no single piece is worth more than 0.02 points; only kneels (blend, weekly), game script (weekly), the INT model
(full-season r) and the incd column (all three) clear zero. The sack column adds nothing (weight +0.5) and could be
dropped for simplicity; the play-type split adds nothing to the blend. No change made: adoption calls are the user's.
Doc: walkthrough Step 1 table got a "Worth" column; Steps 2 and 3 got the play-type and column results.
