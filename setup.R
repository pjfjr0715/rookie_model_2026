# Install packages once: source("setup.R")
pkgs <- c("dplyr", "tidyr", "purrr", "readr", "ggplot2", "glmnet", "xgboost",
          "nflreadr", "testthat")
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing)) install.packages(missing)
