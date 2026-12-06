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
