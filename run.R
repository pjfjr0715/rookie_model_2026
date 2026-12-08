# =============================================================================
# run.R  --  Run the full pipeline.
# =============================================================================
# From the repo root, in the R console:
#   source("run.R")
# Outputs land in `results` and in outputs/rookie_board_<year>.csv
# =============================================================================

if (!file.exists("config.R"))
  stop("Run this from the repo root (the folder containing config.R and run.R).")

source("config.R")   # season knobs + paths

ROOT <- getOption("rookie.project_root")
src  <- function(f) source(file.path(ROOT, "R", f), encoding = "UTF-8")
src("00_landing.R")
src("01_load.R")
src("02_features.R")
src("03_dataset.R")
src("04_model_validate.R")
src("05_landing_predict.R")

run_pipeline <- function(write_outputs = TRUE, regen_landing = TRUE) {
  if (regen_landing) {
    message("== 0. Build landing-spot multipliers ==")
    build_landing_grades()
  }
  message("== 1. Load data ==")
  pbp       <- load_cfb_pbp_cached()
  outcomes  <- load_nfl_outcomes()
  crosswalk <- build_crosswalk()

  message("== 2. Build college features ==")
  features  <- build_all_features(pbp)

  message("== 3. Assemble model frames (ESPN bridge + QB name bridge) ==")
  label     <- build_outcome_label(outcomes, crosswalk)
  frames    <- assemble_frames(features, crosswalk, label)
  for (pos in names(frames)) {
    n_lab <- sum(!is.na(frames[[pos]]$ppr_ppg))
    message(sprintf("   %s: %d rows joined, %d with NFL outcome label",
                    pos, nrow(frames[[pos]]), n_lab))
  }

  message("== 4. Walk-forward validation ==")
  validation <- validate_all(frames, test_years = VALIDATION_YEARS)

  message("== 5. Fit final models + build board ==")
  models <- purrr::imap(frames, function(df, pos) {
    lab <- dplyr::filter(df, !is.na(ppr_ppg))
    if (nrow(lab) < 30) { message("   skip ", pos, " (too few labeled rows)"); return(NULL) }
    fit_position_model(lab, feature_cols(df))
  })
  board <- build_board(frames, models, label, crosswalk)

  if (write_outputs && nrow(board) > 0) {
    out <- file.path(OUT_DIR, sprintf("rookie_board_%d.csv", PREDICT_YEAR))
    readr::write_csv(board, out)
    message("   wrote ", out)
  }

  list(frames = frames, validation = validation, models = models,
       board = board, label = label, crosswalk = crosswalk)
}

results <- run_pipeline()
