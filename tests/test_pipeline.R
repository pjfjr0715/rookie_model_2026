# Run from the repo root: Rscript tests/test_pipeline.R
library(testthat)
source("config.R")
for (f in list.files("R", full.names = TRUE)) source(f)
players   <- read_csv(file.path(PROCESSED_DIR, "players.csv"), show_col_types = FALSE, guess_max = 1e5)
nfl_games <- read_csv(file.path(PROCESSED_DIR, "nfl_games.csv"), show_col_types = FALSE)

test_that("receivers are credited with their catches", {
  # Official college totals. Version 1 had all three at 0.
  known <- c("CeeDee Lamb" = 3292, "Justin Jefferson" = 2415, "Ja'Marr Chase" = 2093)
  for (p in names(known)) {
    expect_equal(players$rec_yds[players$player == p], known[[p]], tolerance = 0.02)
  }
  early_wr <- filter(players, position == "WR", draft_pick <= 64)
  expect_true(all(early_wr$rec_yds > 500))
})

test_that("each drafted player appears once", {
  expect_false(any(duplicated(players[c("player", "position", "draft_year", "draft_pick")])))
})

test_that("labels use no season at or after the cutoff", {
  altered <- mutate(nfl_games, ppr = ifelse(season >= 2021, 999, ppr))
  expect_equal(add_label(players, nfl_games, as_of = 2021)$ppg,
               add_label(players, altered, as_of = 2021)$ppg)
})

test_that("backtest predictions ignore results from the test year onward", {
  only <- list(draft_only = predict_draft_only)
  altered <- mutate(nfl_games, ppr = ifelse(season >= 2021, ppr + 50, ppr))
  expect_equal(walk_forward(players, nfl_games, 2021, only)$draft_only,
               walk_forward(players, altered, 2021, only)$draft_only)
})

test_that("results are repeatable", {
  one <- walk_forward(players, nfl_games, 2022)
  two <- walk_forward(players, nfl_games, 2022)
  expect_equal(one, two)
})

test_that("draft position and outcomes are never college inputs", {
  expect_false(any(c("ppg", "nfl_games", "draft_pick", "draft_round", "draft_year") %in%
                     unlist(COLLEGE_INPUTS)))
})
