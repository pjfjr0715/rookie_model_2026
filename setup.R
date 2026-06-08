# =============================================================================
# setup.R  --  One-time environment setup. Run once after cloning:
#   source("setup.R")
# =============================================================================

pkgs <- c(
  "here",        # project-relative paths
  "arrow",       # parquet caching
  "cfbfastR",    # college play-by-play
  "nflreadr",    # NFL outcomes, draft, player ids
  "dplyr", "tidyr", "stringr", "purrr", "readr", "tibble",  # tidyverse core
  "xgboost"      # models
)

to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install)) {
  message("Installing: ", paste(to_install, collapse = ", "))
  install.packages(to_install)
} else {
  message("All packages already installed.")
}

# Optional but recommended for a reproducible portfolio repo:
#   install.packages("renv"); renv::init(); renv::snapshot()
# This records exact package versions in renv.lock so anyone can reproduce
# your environment with renv::restore().

# Optional: a free CFBD API key adds context endpoints. Store it in .Renviron
# (which is gitignored) as a line:  CFBD_API_KEY=your_key_here
# Get one at https://collegefootballdata.com/key
