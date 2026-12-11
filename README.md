# NFL Rookie Fantasy Projections

Do college stats help predict which NFL rookies will produce, once you know where they were drafted? I tested it on 364 drafted players from the 2020-2024 classes.

**Not in this data.** A one-variable model using draft position beat or matched everything more complex, including XGBoost with college stats and a hand-built landing-spot grade.

![Model comparison](outputs/plots/model_comparison.png)

## Results

Each class is predicted using only earlier classes and only NFL seasons that had been played by that draft. The target is PPR fantasy points per game over a player's first three seasons. Scores are R-squared: the share of variation explained, where higher is better and below zero is worse than guessing the average.

| Model | QB | RB | WR | TE |
|---|---|---|---|---|
| **Draft position only** | **0.43** | 0.45 | **0.37** | 0.36 |
| Draft + college (ridge) | 0.35 | 0.45 | 0.29 | **0.38** |
| Draft + college (XGBoost) | 0.24 | 0.43 | 0.25 | 0.33 |
| College only | -0.17 | 0.04 | -0.02 | 0.11 |
| Draft position x landing spot | 0.41 | 0.39 | 0.35 | 0.28 |
| Players tested | 47 | 94 | 158 | 65 |

Across all 364 players, draft position alone had a lower squared error than each of the other four, and every 95% bootstrap interval for the difference excluded zero.

My reading is that NFL teams have already priced college production into the pick.

### The 2026 class so far

Version 1's board projected the 2026 rookies from data through the 2025 season. Through week 13, its average miss on 65 rookies was 2.91 points per game, against 3.07 for draft position alone. So version 1 is slightly ahead on this class, but one partial season is too little to tell that apart from luck.

The current projections are in [rookie_board_2026.csv](outputs/rookie_board_2026.csv).

## What was wrong in version 1

| Problem | Fix |
|---|---|
| **Receivers had almost no college yards.** CeeDee Lamb had 0 instead of 3,292. The code credited catches using a column that is only filled in on incomplete passes. | Uses the reception column. Tests check CeeDee Lamb, Justin Jefferson and Ja'Marr Chase against their official college totals. |
| **The backtest saw the future.** The model for the 2020 draft was trained on 2020 and 2021 NFL results. | Training stops at each draft date, and a test enforces it. |
| **No simple baseline.** Nothing showed whether the model beat draft position alone. | Every model is compared with it. |
| **Results changed on every run.** The README, methodology page and chart each reported different scores. | Fixed random seeds and one script that writes every number. |
| **The landing-spot grade was never tested,** ignored interceptions and counted expired contracts. | Bugs fixed, rebuilt as of each past draft, and tested. It made predictions worse, so it no longer changes the ranking. |

## How it works

1. **Load** 11 seasons of college play-by-play (about 2.1 million plays), NFL results and draft picks ([01_load.R](R/01_load.R)).
2. **Build features** for each player's final and best college season ([02_features.R](R/02_features.R)).
3. **Link players** from college to the NFL by ESPN id, then by name and draft year when the id is missing ([03_dataset.R](R/03_dataset.R)).
4. **Compare models** one draft class at a time ([04_model_validate.R](R/04_model_validate.R)).
5. **Project** the current class ([05_landing_predict.R](R/05_landing_predict.R)).

More detail is in [docs/methodology.md](docs/methodology.md).

## Run it

```r
source("setup.R")                   # install packages, once
source("run.R")                     # reproduce every result, about a minute
```

Run the tests with `Rscript tests/test_pipeline.R`. The processed tables are in `data/processed`. To rebuild them from raw data (about 750 MB), set `REBUILD <- TRUE` before running.

## Limitations

- Drafted players who never recorded an NFL stat have no score and are left out.
- The 2024 class has played less than three full seasons.
- The draft-position curve overshoots for the earliest picks, such as a running back taken third.
- There is no data on age, athletic testing, routes run or strength of schedule. Any of these could add something that these college stats don't.

## Built with AI

Version 2 was built with Claude, which audited version 1 against the raw data, found the problems above and rebuilt the pipeline with tests.

Data: [sportsdataverse](https://github.com/sportsdataverse) and [nflverse](https://github.com/nflverse). MIT license.
