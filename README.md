# NFL Rookie Fantasy Prediction Model

A reproducible R pipeline that grades and ranks incoming NFL skill-position
rookies (QB, RB, WR, TE) by combining their **college production** and **draft
capital** with their **NFL landing spot**, then forecasts fantasy output. It is
built to be re-run each draft season by changing a handful of settings.

```
Prospect Model            Landing Multiplier        Final Prediction
(college features    x    (0.75-1.25, by team)  =   (predicted 3-yr PPR PPG,
 + draft capital)                                    a 0-100 grade, a tier)
```

---

## What it does

- Pulls 11 seasons of college play-by-play (**cfbfastR**) and NFL outcomes (**nflreadr**), caching the heavy college data locally as parquet.
- Engineers position-specific college production features (efficiency, market share, a weighted dominator rating, YPRR/TPRR proxies, explosive-play rates).
- Trains a position-specific **XGBoost** model -- college features plus draft capital -- to predict each player's **3-year average PPR points per game**.
- Adjusts each prediction by a **team landing-spot multiplier** built from depth-chart density, QB quality, scheme fit, and team stability.
- Validates honestly with **walk-forward backtesting** on the 2020-2024 classes.
- Outputs a ranked board with predicted PPG, a 0-100 grade, and a fantasy tier.

## Why it's interesting

A few things here go beyond a standard regression notebook:

- **Cross-source entity resolution.** College data (cfbfastR, keyed on ESPN
  athlete ids) and NFL data (nflreadr, keyed on a sports-reference slug like
  `bryce-young-1`) use **incompatible player-id systems** -- a naive join returns
  *zero* matches. The pipeline bridges them through the nflverse players table
  (ESPN id -> GSIS id), with a normalized name + draft-year fallback for the
  unmatched remainder. QBs, which carry no player id in the play-by-play, are
  matched by name. This was the single hardest part of the build.
- **Walk-forward validation, not random k-fold.** Each test season is predicted
  by a model trained only on classes that *predate* it -- the same information a
  user would have had in real time. Random splits would leak future outcomes and
  inflate the scores.
- **Two-part design.** Talent (the prospect model) and opportunity (the landing
  multiplier) are modeled separately and combined multiplicatively, reflecting
  how a good situation compounds a good prospect rather than simply adding to it.
- **Honest about the ceiling.** Rookie fantasy production is genuinely noisy;
  even commercial models top out around R-squared ~ 0.5. Results below are
  out-of-sample walk-forward numbers, not in-sample fit.

## Results

Walk-forward backtest on the 2020–2024 draft classes. Each class is predicted using only the classes before it, so the model never sees the future.

| Position | R² | RMSE (PPR PPG) | Players tested |
|---|---|---|---|
| QB | 0.105 | 6.28 | 46 |
| RB | 0.270 | 4.12 | 90 |
| WR | 0.194 | 3.99 | 153 |
| TE | 0.248 | 2.52 | 63 |

Rookie fantasy output is noisy, and injuries, depth charts and coaching changes drive a lot of it. College production and landing spot explain roughly 10 to 27 percent of the variation in three-year PPR points per game. RB and TE are the most predictable. QB is the weakest, partly because the sample is small (46 players) and partly because QB outcomes depend heavily on situation.

![Predicted vs. actual](outputs/plots/pred_vs_actual.png)
![Feature importance](outputs/plots/feature_importance.png)

## Repository structure

```
.
|-- README.md
|-- LICENSE
|-- .gitignore
|-- config.R                 # season knobs + paths -- the only file you edit yearly
|-- setup.R                  # one-time: install packages
|-- run.R                    # source this to run the whole pipeline
|-- R/
|   |-- 01_load.R            # cached PBP, NFL outcomes, ID crosswalk
|   |-- 02_features.R        # player-game -> career features per position
|   |-- 03_dataset.R         # ESPN/QB bridge joins + 3-yr PPR PPG label
|   |-- 04_model_validate.R  # XGBoost + 0-100 grade + walk-forward backtest
|   |-- 05_landing_predict.R # landing multiplier + final ranked board
|-- data/
|   |-- cache/               # cfbfastR parquet (gitignored; regenerates on run)
|-- outputs/                 # landing inputs + ranked board + any plots
|-- docs/                    # methodology write-ups (PDF)
```

## Getting started

```r
# 1. install dependencies (once)
source("setup.R")

# 2. (optional) free CFBD API key for extra context endpoints:
#    add CFBD_API_KEY=your_key to a .Renviron file (gitignored)

# 3. run everything
source("run.R")

# 4. inspect
View(results$board)                                   # ranked board
purrr::map_dfr(results$validation, ~ .x$summary, .id = "position")  # accuracy
# also written to outputs/rookie_board_<year>.csv
```

Run from the repository root (open the project folder as your workspace so the
working directory is the repo).

## Re-running for a new season

Open `config.R`, change the season knobs, re-run `source("run.R")`. Nothing in
`R/` needs to change.

```r
PREDICT_YEAR     <- 2027
CFB_SEASONS      <- 2016:2026
NFL_SEASONS      <- 2016:2026
VALIDATION_YEARS <- 2021:2025
```

## Methodology

The prospect model predicts 3-year PPR PPG from sticky college metrics plus
draft capital; the landing-spot grade is a separate weighted model (depth-chart
density via a Gini concentration measure, QB quality, scheme fit, team
stability) that becomes a 0.75-1.25 multiplier. Two supporting analyses are in
[`docs/`](docs): a depth-chart-density study and the landing-spot grade design.

## Data sources

- **cfbfastR** -- college play-by-play (ESPN / CollegeFootballData)
- **nflreadr** -- NFL weekly stats, draft picks, and the player-id crosswalk
- Landing-spot inputs produced by the project's separate landing model

## Tech stack

R, tidyverse, xgboost, arrow (parquet), cfbfastR, nflreadr, here

## Limitations & future work

- YPRR/TPRR are **proxies** derived from play-by-play; true route-level data
  (PFF) would sharpen the receiving features.
- Small per-position samples cap achievable accuracy; QB is hardest.
- No strength-of-schedule adjustment yet.
- Landing-spot team-stability input currently uses a neutral placeholder; real
  coaching-tenure data would improve it.

## License

MIT -- see [LICENSE](LICENSE).
