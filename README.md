# Open Source NFL Team Ratings

NFL team ratings built from public play-by-play data, with open code and open weights. The goal is one number for team quality that predicts **future point margin** better than other public ratings, such as [nfelo](https://www.nfeloapp.com/) and DVOA. No betting-market data goes into the ratings.

The project has two parts:

| Part | Status |
|---|---|
| **Published ratings** (2010–2025): opponent-adjusted EPA for offense, defense and special teams | CSVs in [`output/ratings/`](output/ratings/) and the [website](https://navinsharma79.github.io/football_ratings/). Last built 2026-12-06 |
| **New model**: a weekly rating that blends a preseason rating, this season's play (xEPA), the quarterback and home field | In development on 2001–2015. Not in the published ratings yet |

Every test, adopted or not, is in [`analysis/methodology_log.md`](analysis/methodology_log.md).

---

## The new model

The predicted home margin for a game is a weighted sum of:

1. **Preseason rating.** The last two seasons' xEPA, plus the expected change at quarterback.
2. **xEPA.** The team's strength from this season's plays only.
3. **Quarterback.** The starter's value against what the team's numbers already reflect, plus a small cost when the starter changes.
4. **Home field.** About 2.7 points, adjusted for the game.

The weights move smoothly from the preseason rating to xEPA as games are played. xEPA has the larger effect from about week 4.

### xEPA

xEPA starts from nflfastR's EPA (expected points added per play) and changes it so that it predicts later games better:

- **Luck taken out:** fumble recoveries, interception return yards, blocked kicks, and whether a field goal of a given length was made.
- **Third downs:** conversions above or below expected are pulled halfway toward what the team's early downs suggest.
- **Goal-to-go:** plays are valued on a first-and-10 scale.
- **Game script:** adjusts for how teams play when far ahead or behind.
- **Opponent adjustment:** solved separately for passes, runs and other plays.

### Home-field terms

| Term | Points to the home team |
|---|---|
| Coming off a bye (reversed if the visitor is) | +1.5 |
| West Coast visitor kicking off at 1pm ET or earlier | +1.6 |
| Cold, per 10°F that the stadium's normal temperature is below 60°F | +0.3 |
| Division game | −0.8 |

### Accuracy so far

How well each measure predicts a team's **future point margin**. The numbers are correlations within each season, averaged over 2001–2015. Both measures are adjusted for opponents, and xEPA's weights are fitted without the season being predicted.

| Prediction | Plain EPA | xEPA | Gain |
|---|---|---|---|
| Odd weeks → even weeks, and the reverse | 0.533 | 0.562 | +0.029 |
| First 12–13 games → last 4 games | 0.476 | 0.506 | +0.030 |
| One season → the next | 0.409 | 0.424 | +0.015 |

Design choices were made on these same seasons, so expect somewhat smaller gains on new ones.

The weekly blend (preseason rating, xEPA, quarterback and home-field terms) against other public ratings. Each game is predicted only from information available before it. The numbers are correlations with the home team's margin, within each season and part of the season, averaged over 2009–2015 (the seasons with nfelo data). Regular season only; games where a team rested its starters are left out.

| Rating | Uses betting-market information | Week 1 | Weeks 2–4 | 5–8 | 9–12 | 13–17 | Season |
|---|---|---|---|---|---|---|---|
| **Blend (this project)** | No | 0.308 | 0.391 | 0.414 | 0.406 | 0.469 | **0.398** |
| xEPA alone | No | – | 0.292 | 0.332 | 0.383 | 0.462 | 0.367 |
| Plain EPA | No | – | 0.265 | 0.333 | 0.343 | 0.446 | 0.347 |
| FiveThirtyEight Elo | No | 0.255 | 0.406 | 0.363 | 0.386 | 0.432 | 0.368 |
| FiveThirtyEight QB Elo | Preseason (Vegas win totals) | 0.321 | 0.425 | 0.395 | 0.399 | 0.446 | 0.397 |
| nfelo | Not confirmed | 0.361 | 0.439 | 0.430 | 0.405 | 0.461 | 0.419 |
| Closing spread | Yes | 0.386 | 0.421 | 0.407 | 0.416 | 0.466 | 0.419 |

xEPA and plain EPA have no week-1 value, so their season figure covers weeks 2–17.

Football Outsiders' forecast, DAVE (its preseason projection blended with DVOA), was published only through week 7, and in 2009–2015 for 5 seasons in weeks 2–4 and all 7 in weeks 5–8. On those games:

| Rating | Weeks 2–4 | Weeks 5–8 |
|---|---|---|
| **Blend** | **0.281** | **0.416** |
| DAVE | 0.121 | 0.382 |
| DVOA | 0.159 | 0.354 |
| nfelo | 0.350 | 0.430 |
| Closing spread | 0.358 | 0.407 |

Over weeks 2–17, scored against FO's own forecast at each point (DAVE while published, then weighted DVOA), the blend is ahead by +0.056 (95% interval +0.028 to +0.083). It beats the ratings that use no market information. It is level with FiveThirtyEight's QB Elo, and behind nfelo and the closing spread, mainly in weeks 1–4. FiveThirtyEight and nfelo were also tuned on these seasons.

### How it is tested

| Set | Seasons | Use |
|---|---|---|
| Development | 2001–2015 | All experiments |
| Validation | 2016–2020 | Looked at rarely, and each look is logged. The current model has not been scored on it yet |
| Test | 2021–2026 | Locked, to be scored once at the end |

The published ratings and an early version of the validation used 2021–2025, so that part of the test set is not completely unseen.

### Tested and not adopted

Some ideas that make football sense but did not improve predictions:

- **Rain:** it clearly hurts passing (−3.6 points of completion percentage, −0.4 yards per pass play), but it barely changes a team's season rating.
- **Stadium-by-stadium home edges, travel distance and extra rest short of a bye**
- **Roster turnover, age, draft capital and coaching changes** in the preseason rating
- **Deep-pass share, big-play rates and drive consistency**

---

## Published ratings

| File | Contents |
|---|---|
| `output/ratings/ratings_{season}.csv` | One regular season, sorted by `rank_pred` |
| `output/ratings/final_ratings_all_seasons.csv` | All regular seasons |
| `output/ratings/with_playoffs/` | The same, playoffs included. Built earlier, with older column names |

Main columns in the regular-season files (EPA per play; higher is better, defense included):

| Column | Description |
|---|---|
| `off_epa_raw`, `def_epa_raw`, `st_epa_raw` | Unadjusted EPA |
| `off_pred_epa`, `off_pred_pass`, `off_pred_rush` | Opponent-adjusted offense |
| `def_pred_epa`, `def_pred_pass`, `def_pred_rush` | Opponent-adjusted defense |
| `st_pred_epa` | Special teams composite |
| `total_raw`, `rank_raw` | Unadjusted total: offense + defense + half of special teams |
| `total_pred`, `rank_pred` | The same total, opponent-adjusted |
| `total_pred_opt`, `rank_pred_opt` | Each part pulled toward average, with weights chosen to predict next season's win percentage |

In the `with_playoffs` files, `_pred_` is `_adj_`, `total_pred` is `total_descriptive` and `total_pred_opt` is `total_predictive`.

**Special teams** covers field goals (against the expected make rate), punts, kickoffs, returns and coverage. Kickoffs are handled separately from 2024 on, when the rules changed.

---

## Running the code

You need R 4.5 or later. For the published ratings:

```r
install.packages(c("nflreadr", "tidyverse", "arrow", "fixest", "broom", "glue", "cli"))
```

Set `FOOTBALL_RATINGS_ROOT` to your clone, then run the scripts in order. The first run downloads play-by-play for 2001–2025 into `data/raw/`; later runs use that cache.

```bash
export FOOTBALL_RATINGS_ROOT=/path/to/football_ratings
Rscript R/01_ingest.R
Rscript R/02_aggregations.R
Rscript R/03_opp_adjustments.R
Rscript R/04_special_teams.R
Rscript R/05_composite.R
```

The new model can't be rebuilt from a clone alone. Its scripts also read intermediate files and outside data (nfelo, DVOA, coaching staffs, rosters) that are not in the repository.

### Where things are

| Path | Contents |
|---|---|
| `R/01`–`R/05` | Published ratings |
| `R/xepa.R` | Current xEPA definition |
| `R/46_preseason_last.R` | Preseason rating and weekly blend |
| `R/74_qb_model_x.R` | Quarterback model |
| `R/_home_terms.R` | Home-field terms |
| `R/_split.R` | Development, validation and test seasons |
| Other numbered scripts | One experiment each, described in the log |
| `analysis/methodology_log.md` | Results and decisions |

---

## Data and prior work

- [nflverse](https://github.com/nflverse) and [nflfastR](https://www.nflfastr.com/): play-by-play data and the expected points model
- [nfelo](https://www.nfeloapp.com/): game predictions and weighted EPA, used as benchmarks
- DVOA (Football Outsiders, now FTN): the original opponent-adjusted rating, used as a benchmark
- [rbsdm.com](https://rbsdm.com): public EPA-based team and quarterback stats

## Contributing

Issues and pull requests are welcome, especially methodology errors and ideas for the first weeks of the season.

## License

The code is under the [MIT License](LICENSE). Data from nflverse and the other sources above keeps its own terms.
