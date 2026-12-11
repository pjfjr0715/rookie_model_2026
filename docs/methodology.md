# Methodology

The [README](../README.md) has the results. This page covers the choices behind them.

## Target

PPR fantasy points per game over a player's first three NFL regular seasons.

## Linking college players to the NFL

College play-by-play uses ESPN athlete ids, and NFL data uses its own ids. The nflverse player table holds both. About 80% of drafted players match by id. Most of the rest match by name, but only when the college career ended one or two seasons before the draft and the name is unique.

Some plays have a player's name with no id or a wrong one. Each name within a team and season is given its most common id, so those plays still count.

## College inputs

- **QB:** adjusted yards per attempt, completion rate, sack rate, EPA (expected points added) per dropback
- **RB:** yards and EPA per carry, explosive-run rate, share of team carries
- **WR and TE:** yards per team pass attempt, dominator rating (80% share of team receiving yards, 20% share of touchdowns), yards per catch
- **All:** number of college seasons

Targets are not used, because the share of incomplete passes with a named receiver drops sharply in recent seasons.

## Backtest

For each draft from 2020 to 2024, models train on earlier classes. Training labels use only NFL seasons completed before that draft. Missing values are filled with training averages.

Model differences are checked with a bootstrap that resamples players 5,000 times.

## Landing-spot grade

A multiplier from 0.75 to 1.25 for each team and position, built from:

- **Competition:** recent draft picks and the largest current contract at the position
- **Supporting cast:** quarterback production, or receiving yards for a rookie quarterback
- **Scheme:** pass rate and the position's share of targets

The weights were set by judgment, not fitted. It is listed on the board for context only.
