# Run from the repo root: source("run.R") or Rscript run.R
#
# Uses the small tables in data/processed, so it takes about a minute.
# To rebuild those tables from raw data (about 750 MB of downloads), run:
#   REBUILD <- TRUE; source("run.R")

if (!exists("REBUILD")) REBUILD <- FALSE
source("config.R")
for (f in list.files("R", full.names = TRUE)) source(f)
dir.create(PROCESSED_DIR, showWarnings = FALSE, recursive = TRUE)

if (REBUILD) {
  players <- build_players(load_draftees(), build_college_features(load_college_pbp()))
  nfl_games <- filter(load_nfl_games(), gsis_id %in% players$gsis_id)
  inputs <- load_landing_inputs((min(VALIDATION_YEARS) - 2):(PREDICT_YEAR - 1))
  landing <- map_dfr(c(VALIDATION_YEARS, PREDICT_YEAR), function(yr) {
    build_landing(yr, inputs$stats, inputs$picks, inputs$contracts, inputs$teams)
  })
  round_all <- function(df) mutate(df, across(where(is.double), ~ round(.x, 5)))
  write_csv(round_all(players), file.path(PROCESSED_DIR, "players.csv"))
  write_csv(round_all(nfl_games), file.path(PROCESSED_DIR, "nfl_games.csv"))
  write_csv(round_all(landing), file.path(PROCESSED_DIR, "landing.csv"))
}

read_table <- function(name) {
  read_csv(file.path(PROCESSED_DIR, name), show_col_types = FALSE, guess_max = 1e5)
}
players   <- read_table("players.csv")
nfl_games <- read_table("nfl_games.csv")
landing   <- read_table("landing.csv")

# Backtest
preds <- walk_forward(players, nfl_games) %>%
  left_join(landing, by = c("draft_year", "draft_team" = "team", "position")) %>%
  mutate(draft_landing = draft_only * multiplier)
scores <- score(preds, c(names(MODELS), "draft_landing"))
tests <- map_dfr(c("draft_college", "xgboost", "college_only", "draft_landing"),
                 ~ compare(preds, "draft_only", .x))
board <- build_board(players, nfl_games, landing)

round3 <- function(df) mutate(df, across(where(is.double), ~ round(.x, 3)))
write_csv(round3(preds), file.path(OUT_DIR, "backtest_predictions.csv"))
write_csv(round3(scores), file.path(OUT_DIR, "backtest_scores.csv"))
write_csv(round3(tests), file.path(OUT_DIR, "backtest_comparisons.csv"))
write_csv(round3(board), file.path(OUT_DIR, sprintf("rookie_board_%d.csv", PREDICT_YEAR)))
write_csv(round3(filter(landing, draft_year == PREDICT_YEAR)),
          file.path(OUT_DIR, sprintf("all_landing_grades_%d.csv", PREDICT_YEAR)))
make_plots(preds, filter(scores, model %in% names(MODELS)))

print(scores %>% select(-rmse) %>% pivot_wider(names_from = model, values_from = r2))
print(tests)
