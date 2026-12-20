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

The weekly blend (preseason rating, xEPA, quarterback and home-field terms) against other public ratings. Each game is predicted only from information available before it. The measure is **RMSE in points**: the typical miss on the home team's final margin, with every game counted once. Ratings that are not in points (DVOA, EPA) are first converted to a predicted margin by a straight line fitted on the other seasons, separately for each part of the season; the closing spread is used as quoted. Regular season, 2009–2015 (the seasons with nfelo data); games where a team rested its starters are left out. Lower is better.

| Rating | Uses betting-market information | Week 1 | Weeks 2–4 | 5–8 | 9–12 | 13–17 | Season |
|---|---|---|---|---|---|---|---|
| Home field only | – | 13.14 | 14.74 | 15.48 | 14.63 | 16.07 | 15.21 |
| **Blend (this project)** | No | 12.68 | 13.65 | 14.02 | 13.31 | 14.25 | **13.78** |
| xEPA alone | No | – | 14.21 | 14.52 | 13.49 | 14.30 | 14.14 |
| Plain EPA | No | – | 14.37 | 14.55 | 13.73 | 14.43 | 14.28 |
| FiveThirtyEight Elo | No | 12.77 | 13.55 | 14.37 | 13.49 | 14.50 | 13.97 |
| FiveThirtyEight QB Elo | Preseason (Vegas win totals) | 12.59 | 13.42 | 14.15 | 13.39 | 14.39 | 13.83 |
| nfelo | Not confirmed | 12.50 | 13.31 | 13.95 | 13.37 | 14.30 | 13.73 |
| Closing spread | Yes | 12.22 | 13.43 | 14.04 | 13.29 | 14.26 | 13.72 |

1,781 games (112, 326, 389, 405 and 549 by part of the season). xEPA and plain EPA have no week-1 value, so their season figure covers weeks 2–17 (the blend's is 13.86 over the same games).

Over the season the blend's miss is 0.42 points smaller than plain EPA's (95% interval 0.25 to 0.59) and 0.19 smaller than FiveThirtyEight Elo's (0.04 to 0.34). It is level with FiveThirtyEight's QB Elo (0.04 smaller, not significant) and 0.06 points behind nfelo and the closing spread (not significant). That gap is in weeks 1–4; from week 5 on the blend is within 0.07 points of both. The same comparison as a correlation (within each season and part of the season, weighted by games): blend 0.420, FiveThirtyEight QB Elo 0.414, nfelo 0.432, closing spread 0.429, FiveThirtyEight Elo 0.392.

Football Outsiders' forecast, DAVE (its preseason projection blended with DVOA), was published only through week 7, and in 2009–2015 for 5 seasons in weeks 2–4 and all 7 in weeks 5–8. RMSE in points on those 529 games:

| Rating | Weeks 2–4 | Weeks 5–8 | Weeks 2–8 |
|---|---|---|---|
| **Blend** | **14.37** | **14.11** | **14.19** |
| DAVE | 15.02 | 14.36 | 14.56 |
| DVOA | 15.27 | 14.51 | 14.73 |
| nfelo | 14.04 | 14.04 | 14.04 |
| Closing spread | 14.08 | 14.19 | 14.15 |

The blend's miss is 0.37 points smaller than DAVE's (0.12 to 0.63). Over weeks 2–17, against FO's own forecast at each point (DAVE while published, then weighted DVOA), it is 0.20 points smaller (2003–2015, 2,000 games; 0.06 to 0.35). FiveThirtyEight and nfelo were also tuned on these seasons.

**Preseason ratings.** Each team's rating as it stood before week 1, scored two ways: on week-1 games, and held fixed (never updated) over all of weeks 1–17, which gives about 16 times as many games. Our quarterback term is fixed at each team's week-1 starter, as FiveThirtyEight's is. RMSE in points, 2003–2015:

| Preseason rating | Uses betting-market information | Week 1 | Held fixed, weeks 1–17 |
|---|---|---|---|
| Home field only | – | 13.92 | 15.03 |
| **This project** | No | **13.26** | **14.40** |
| This project without the quarterback term | No | 13.24 | 14.49 |
| Last season's xEPA | No | 13.38 | 14.54 |
| Last season's point margin | No | 13.60 | 14.58 |
| FiveThirtyEight Elo | No | 13.38 | 14.48 |
| FiveThirtyEight QB Elo | Yes (Vegas win totals) | 13.22 | 14.30 |
| Closing spread | Yes | 12.93 | – |

208 week-1 games and 3,295 games held fixed. nfelo covers only 2009–2015, where it scores 12.44 in week 1 and 14.38 held fixed, against 12.56 and 14.46 for this project (neither gap significant).

Held fixed over the season, this project's preseason rating misses by less than every rating without market information: 0.08 points less than FiveThirtyEight Elo (95% interval 0.00 to 0.17), 0.14 less than last season's xEPA and 0.18 less than last season's margin. It is 0.10 points behind FiveThirtyEight's QB Elo (0.02 to 0.17), mostly in weeks 2–4. Week 1 alone is too few games to separate the preseason ratings from each other; only the closing spread is clearly better there, by 0.33 points (0.01 to 0.65).

### How it is tested

| Set | Seasons | Use |
|---|---|---|
| Development | 2001–2015 | All experiments |
| Validation | 2016–2020 | Looked at rarely, and each look is logged. The current model has not been scored on it yet |
| Test | 2021–2026 | Locked, to be scored once at the end |

The published ratings and an early version of the validation used 2021–2025, so that part of the test set is not completely unseen.

Game predictions are scored by RMSE in points over all regular-season games, each game counted once, with a game-weighted correlation alongside. Validation and test use the same measure.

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
