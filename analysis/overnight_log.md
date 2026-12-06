# Overnight log — 2026-12-06/07

Plain-language running log of the unattended session. Newest entries at the bottom.
Rules followed: DEV seasons (2001–2015) only. VAL (2016–2020) not touched. TEST
(2021–2025) never loaded.

## Done before the overnight work started
- Week-13 DVOA snapshots parsed and validated (DEV: 2003–06, 08, 10, 12); last-4
  DVOA inferred by your play-weighting method. The inference checks out: inferred
  last-4 DVOA vs last-4 margin r = 0.87.
- Week-13 DVOA vs our ratings on those 7 seasons: DVOA 0.474, weighted DVOA 0.481,
  our plain opp-adj EPA 0.458, our EPA + nfelo weights 0.484. A statistical tie:
  seven seasons can't separate systems within about ±0.05.
- wEPA weight refit (honest LOSO): refitting nfelo's weights on DEV doesn't beat
  using nfelo's published weights (0.481–0.485 vs 0.501). The defensive pattern
  (trust defense less overall, downweight FGs/INTs/3rd-down conversions allowed)
  is consistent across folds; nfelo's offensive weights are not.

## Hypothesis program
- Harness `R/_harness.R`: weighted opponent adjustment, ~0.05 s per rating pass;
  reproduces the plain (0.4752) and nfelo (0.5010) baselines exactly.
- Two evaluation views: A = the agreed task (all but last 4 → last 4), and
  B = replication (games 1–8 → games 9–12). nfelo weights replicate on B
  (+0.037, p = 0.01).
- Screen: BH FDR q < 0.10 on A, plus Δ > 0 in both DEV halves, plus Δ > 0 on B.

## Screen results (DEV)
- Play level: 685 variants of ~75 ideas. Nothing survives the idea-level screen
  (nested parameter choice, BH q < 0.10, both halves, view B). Best play-level
  ideas add ≤ +0.015 on plain EPA and ≤ +0.012 on nfelo-weighted EPA; most are
  restatements of "trust defensive EPA less", which nfelo's weights already do.
- Team level, survivors: QB change in holdout games (+0.047 plain), holdout
  schedule strength (+0.041), and their combinations.
- Wave 2 (your list), no gain: non-QB star absences, team/QB age, team-specific
  home field, dome-in-cold, wind, cold, West-coast early kickoffs.
- QB value model (multi-season, aging curve, draft prior): predicts next-season
  QB EPA/db r = 0.54 (prior EPA alone 0.34). Aging: flat 25–29, −0.016 EPA/db
  at 34, −0.032 at 37. As in-season QB adjustment: +0.038–0.040.

## VAL check: pre-declared before loading any 2016–2020 data (authorized by user)
Task: view A on VAL 2016–2020 (train = all but last 4 games, target = last-4
margin/game); view B reported as secondary. One look; candidates and parameters
are frozen from DEV and will not be changed after seeing VAL.

Frozen from DEV: nfelo all-time weights (caveat: tuned on 1999–2019, overlaps
VAL 2016–19); team-feature coefficients = fit on all 15 DEV seasons (within-
season z-scores); QB model coefficients from DEV QB-seasons 2002–2015; k = 1600.

| id | rating |
|---|---|
| V0 | plain EPA, opp-adjusted (reference) |
| V1 | nfelo-weighted EPA, opp-adjusted (reference) |
| V2 | V0 + holdout schedule (opp_target) |
| V3 | V1 + holdout schedule |
| V4 | V0 + QB model + QB change + holdout schedule |
| V5 | V1 + QB model + QB change + holdout schedule (primary finalist) |
| DVOA | week-13 DVOA, 2017–2018 only (benchmark vs V1/V5 on those seasons) |

Primary claims tested: V5 > V1, V5 > V0. Secondary: V2 − V0 (schedule),
V4 − V2 (QB terms), V1 − V0 (nfelo weights, with the overlap caveat).

Frozen coefficients (view A, within-season z-scores; `R/19_val_check.R freeze`):
- V2: R 0.475, opp_target −0.198
- V3: R 0.493, opp_target −0.212
- V4: R 0.417, qb_delta_m 0.134, qb_change −0.159, opp_target −0.184
- V5: R 0.439, qb_delta_m 0.135, qb_change −0.138, opp_target −0.196

## VAL result (single look, 2026-12-06, `H_SPLIT=VAL RUN_VAL=1 Rscript R/19_val_check.R val`)

| id | VAL r (A) | by season 2016–2020 | view B r |
|---|---|---|---|
| V0 plain opp-adj | 0.485 | .551 .420 .518 .435 .501 | 0.366 |
| V1 nfelo opp-adj | 0.514 | .616 .352 .530 .504 .566 | 0.371 |
| V2 V0 + schedule | 0.539 | .573 .502 .525 .483 .612 | 0.392 |
| V3 V1 + schedule | 0.578 | .642 .425 .557 .588 .680 | 0.393 |
| V4 V0 + QB model + QB change + schedule | 0.577 | .653 .467 .522 .648 .596 | 0.427 |
| **V5 V1 + QB model + QB change + schedule** | **0.605** | .704 .401 .552 .706 .664 | 0.426 |

| comparison | Δ A | 95% CI | p | Δ B |
|---|---|---|---|---|
| V5 vs V1 (primary) | +0.092 | [+0.027, +0.157] | 0.003 | +0.056 |
| V5 vs V0 (primary) | +0.120 | [+0.041, +0.200] | 0.003 | +0.060 |
| V2 vs V0 (schedule) | +0.054 | [+0.003, +0.104] | 0.016 | +0.026 |
| V4 vs V2 (QB terms) | +0.038 | [−0.019, +0.096] | 0.095 | +0.035 |
| V1 vs V0 (nfelo weights) | +0.028 | [−0.025, +0.080] | 0.181 | +0.005 |

Week-13 DVOA, 2017–2018 only: DVOA 0.405; V0 0.469, V1 0.441, V5 0.476 (2
seasons, CIs ±0.1). Not like-for-like: V5 uses the holdout schedule, DVOA doesn't.

Reading:
- Both primary claims hold on VAL, with larger gains than on DEV (+0.079 there).
- The schedule term is the most solid single piece; QB terms add on top in both
  splits but aren't individually significant on 5 VAL seasons.
- nfelo weights: +0.028 on VAL, not significant, and VAL 2016–19 is inside
  nfelo's tuning window. Their honest value is still unknown; only TEST can settle it.
- VAL has now been used. Further changes should be judged on DEV; the next
  independent check is TEST at the end of the project.

## Like-for-like DVOA comparison (DEV, 7 snapshot seasons, `R/20_dvoa_fair.R`)
Every rating gets the same add-ons, fit the same way (LOSO over the 7 seasons):

| rating | alone | + schedule | + QB model + QB change + schedule |
|---|---|---|---|
| week-13 DVOA | 0.474 | 0.521 | 0.558 |
| week-13 weighted DVOA | 0.481 | 0.522 | 0.558 |
| plain EPA opp-adj | 0.458 | 0.526 | 0.564 |
| nfelo EPA opp-adj | 0.484 | 0.543 | 0.581 (+0.023 vs DVOA, [−0.015, +0.064]) |

The add-ons help DVOA as much as ours: the big gains are information (who
plays QB, who you play), not a better per-play metric. On the per-play metric
itself, our nfelo-weighted EPA and DVOA are within noise of each other.

## Questions for the morning
1. **Metric.** The schedule term's gain says the agreed metric (rating vs
   last-4 margin/game) rewards knowing the holdout opponents. Should the
   main metric become game-level (predict each holdout game's margin from
   both teams' ratings + home field)? It's more powerful, it's how nfelo/538
   are scored, and it separates "better rating" from "better schedule handling".
2. **What counts as "our rating".** The QB terms and schedule are prediction-layer
   information, not a per-play metric. Report two products: (a) the team rating
   (nfelo-weighted, opp-adjusted EPA), (b) the game predictor (rating + QB +
   schedule)?
3. **Rookie QB prior.** Draft pick only right now. College stats need a source
   (CFBD needs an API key; cfbfastR GitHub data likely starts ~2014). Want me to
   get a CFBD key or skip?
4. **Push.** All work is committed locally on master (b8d435a onward) but not
   pushed. OK to push? Raw DVOA/FTN pages are kept out of git (`data/external/`).

Not done / left open: injury-report data (QB "out" lists, 2009+), ST components
inside the final model, more play-level variants (screen says low yield).

## Morning follow-up (2026-12-06)
User: push (done, `d9060e3..95110f8`) and switch to the game-level metric (done).
Results on DEV in `analysis/methodology_log.md` ("Game-level metric"). In short:
schedule term → 0 (it was the metric); QB holdout averages leak future
starters, the honest per-game QB term adds +0.022; play-level screen still has
no survivors; nfelo + per-game QB is 0.444 vs closing spread 0.457.
