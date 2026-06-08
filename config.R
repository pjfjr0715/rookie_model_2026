# =============================================================================
# config.R  --  Project settings. Edit the SEASON knobs each year, then re-run.
# =============================================================================
# Sourced first by run.R, which guarantees the working directory is the repo
# root, so all paths anchor on getwd().

# ---- Season knobs (the only things to change for a new draft class) ---------
PREDICT_YEAR     <- 2026
CFB_SEASONS      <- 2015:2025
NFL_SEASONS      <- 2015:2025
N_OUTCOME_YEARS  <- 3
VALIDATION_YEARS <- 2020:2024
SKILL_POS        <- c("QB", "RB", "WR", "TE")

# ---- Paths (repo-relative; data/ and outputs/ live inside the project) ------
PROJECT_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
options(
  rookie.project_root = PROJECT_ROOT,
  rookie.cache_dir    = file.path(PROJECT_ROOT, "data", "cache"),
  rookie.out_dir      = file.path(PROJECT_ROOT, "outputs")
)