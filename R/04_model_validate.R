# =============================================================================
# 04_model_validate.R  --  XGBoost college grade + walk-forward backtest
# =============================================================================
# Model target: expected 3-year NFL PPR PPG from college production.
# Output grade: percentile rank (0-100) within position for interpretability.
# Validation : walk-forward -- train on classes strictly BEFORE the test year,
#              predict the test year, measure R^2 / RMSE / tier hit-rate.
#
# Small-N reality: ~100-180 labeled rows per position. XGBoost is configured
# conservatively (shallow trees, low eta, subsampling, L2) to resist overfit.
# A ridge/linear baseline would be competitive; swap in if R^2 disappoints.
# =============================================================================

suppressPackageStartupMessages(library(xgboost))

XGB_PARAMS <- list(
  objective        = "reg:squarederror",
  eta              = 0.03,
  max_depth        = 3,
  min_child_weight = 5,
  subsample        = 0.8,
  colsample_bytree = 0.8,
  lambda           = 1.5,
  alpha            = 0.0
)
XGB_NROUNDS_MAX <- 600

# Fit one position model. Returns the booster + the feature set used.
fit_position_model <- function(train_df, feats) {
  train_df <- train_df %>% filter(!is.na(ppr_ppg))
  X <- as.matrix(train_df[, feats, drop = FALSE]); X[is.na(X)] <- 0
  y <- train_df$ppr_ppg
  dtrain <- xgb.DMatrix(X, label = y)

  # pick nrounds by CV (guard against tiny N)
  nfold <- max(3, min(5, floor(nrow(train_df) / 20)))
  cv <- xgb.cv(XGB_PARAMS, dtrain, nrounds = XGB_NROUNDS_MAX, nfold = nfold,
               early_stopping_rounds = 30, verbose = 0)
  best <- cv$best_iteration
  bst <- xgb.train(XGB_PARAMS, dtrain, nrounds = best, verbose = 0)
  list(booster = bst, feats = feats, nrounds = best)
}

predict_ppg <- function(model, df) {
  X <- as.matrix(df[, model$feats, drop = FALSE]); X[is.na(X)] <- 0
  predict(model$booster, X)
}

# Convert predicted PPG to a 0-100 percentile grade within position.
to_grade <- function(pred_ppg, reference = pred_ppg) {
  f <- ecdf(reference)
  round(100 * f(pred_ppg), 1)
}

# ---- Walk-forward backtest --------------------------------------------------
# test_years default 2020:2024 (need >=3 NFL seasons for a stable label, so
# 2025+ classes don't yet have a full outcome window as of 2026).
walk_forward <- function(frame, feats, test_years = 2020:2024) {
  labeled <- frame %>% filter(!is.na(ppr_ppg))
  out <- purrr::map_dfr(test_years, function(ty) {
    tr <- labeled %>% filter(draft_year < ty)
    te <- labeled %>% filter(draft_year == ty)
    if (nrow(tr) < 30 || nrow(te) < 3) return(NULL)
    m  <- fit_position_model(tr, feats)
    pred <- predict_ppg(m, te)
    tibble::tibble(test_year = ty, pfr_id = te$pfr_id,
                   actual = te$ppr_ppg, pred = pred)
  })
  if (nrow(out) == 0) return(list(preds = out, summary = tibble::tibble()))

  summ <- out %>%
    summarise(
      n    = dplyr::n(),
      r2   = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2),
      rmse = sqrt(mean((actual - pred)^2)),
      .groups = "drop"
    )
  list(preds = out, summary = summ)
}

# Tier hit-rate: of our predicted top-k, how many landed in the actual top-k.
tier_hit_rate <- function(preds, k = 12) {
  preds %>%
    group_by(test_year) %>%
    mutate(pred_top = rank(-pred) <= k, act_top = rank(-actual) <= k) %>%
    summarise(hit_rate = sum(pred_top & act_top) / k, .groups = "drop")
}

# Run validation across all positions; returns per-position summaries + preds.
validate_all <- function(frames, test_years = 2020:2024) {
  purrr::imap(frames, function(df, pos) {
    feats <- feature_cols(df)
    wf <- walk_forward(df, feats, test_years)
    hit <- if (nrow(wf$preds)) tier_hit_rate(wf$preds) else tibble::tibble()
    message(sprintf("  [%s] %s", pos,
            if (nrow(wf$summary)) sprintf("R2=%.3f RMSE=%.2f (n=%d)",
                 wf$summary$r2, wf$summary$rmse, wf$summary$n)
            else "insufficient data"))
    list(summary = wf$summary, preds = wf$preds, hit_rate = hit, feats = feats)
  })
}
