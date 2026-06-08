# Methodology

This document explains how the rookie fantasy prediction model is built and
validated. The [README](../README.md) is the high-level tour; this is the
"how and why" for a technical reader.

## Problem

Forecast the fantasy production (3-year average PPR points per game) of incoming
NFL skill-position rookies, using only information available before their NFL
careers begin: their **college production** and, after the draft, their **draft
capital** and **landing spot**.

## Data

| Source | Used for |
|--------|----------|
| cfbfastR | College play-by-play (2015–present), ~10M rows |
| nflreadr `load_player_stats` | NFL weekly fantasy outcomes (the label) |
| nflreadr `load_draft_picks` | Draft round/pick/team |
| nflreadr `load_players` | The cross-source player-id crosswalk |

College play-by-play is cached locally as parquet, so only the first run pays
the ~10-minute API cost.

## The hard part: cross-source entity resolution

College and NFL data use **incompatible player-id systems**:

- cfbfastR play-by-play keys players on **ESPN athlete ids** (numeric).
- nflreadr `load_draft_picks()$cfb_player_id` is a **sports-reference slug**
  (e.g. `bryce-young-1`).

A direct join returns zero rows. The bridge runs through `load_players()`, which
carries both the ESPN id and the nflverse primary key (`gsis_id`):

```
cfbfastR athlete_id  ->  players$espn_id  ->  gsis_id  ->  NFL outcome
```

Two wrinkles are handled explicitly:

1. **CFBD placeholder ids** (negative numbers, used when ESPN lacked a player)
   never match and are dropped to a fallback.
2. **Quarterbacks have no player id** in the play-by-play — only a passer name.
   QBs are therefore matched by normalized name + draft year, and all positions
   use a name fallback for the ESPN-id remainder.

## Features

Career-level features are aggregated from player-game data, keeping a focused set
(rather than every metric × final/peak/mean/trajectory) to avoid overfitting the
modest per-position samples.

- **QB:** AY/A, EPA per dropback, completion %, TD/INT, sack rate
- **RB:** YPC, EPA per rush, explosive-run rate, stuff rate, rush market share, carries/game
- **WR/TE:** YPRR & TPRR proxies, yards/target, EPA/target, weighted dominator (80/20 yards/TD), target share, market share

YPRR/TPRR are **proxies** (receiving yards or targets per team pass play); true
route-level data would require PFF. **Draft capital** (round and overall pick) is
included as a feature — it is the single strongest predictor and is known at
prediction time, so it is not leakage. Draft *year* is excluded to avoid era
effects.

## Model

A per-position **XGBoost** regressor predicts 3-year PPR PPG, tuned conservatively
(shallow trees, low learning rate, subsampling, L2) for the small samples. Each
prediction is multiplied by a **landing-spot multiplier** (0.75–1.25) from a
separate model that scores depth-chart density, QB quality, scheme fit, and team
stability. Final predictions are also expressed as 0–100 percentile grades and
mapped to fantasy tiers.

## Validation

**Walk-forward backtesting.** For each test season 2020–2024, the model is trained
only on draft classes that predate it, then used to predict that season — exactly
the information a user would have had in real time. Random k-fold would leak future
outcomes and inflate the scores.

| Position | R² | RMSE | n |
|----------|-----|------|-----|
| QB | 0.07 | 6.39 | 46 |
| RB | 0.27 | 4.14 | 90 |
| WR | 0.18 | 4.02 | 153 |
| TE | 0.25 | 2.52 | 63 |

RB/TE sit in the range commercial models occupy; QB is weakest (small sample,
noisiest scoring).

## Known limitations

- Proxy receiving metrics instead of true route data.
- Heavy reliance on draft capital — a draft-only baseline would quantify the lift
  from college features.
- No strength-of-schedule adjustment.
- Small per-position samples cap achievable accuracy.
