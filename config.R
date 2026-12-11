# Settings. Change these for a new draft class, then run source("run.R").
PREDICT_YEAR     <- 2026
CFB_SEASONS      <- 2015:2025   # college play-by-play
NFL_SEASONS      <- 2016:2026   # NFL results
VALIDATION_YEARS <- 2020:2024   # draft classes used in the backtest
N_OUTCOME_YEARS  <- 3           # label: fantasy points per game over first 3 years
SKILL_POS        <- c("QB", "RB", "WR", "TE")
SEED             <- 2026

CACHE_DIR     <- file.path("data", "cache")
PROCESSED_DIR <- file.path("data", "processed")
OUT_DIR       <- "outputs"
