# Four ways to predict fantasy points per game, and a fair test between them.

suppressPackageStartupMessages(library(glmnet))

# Fill gaps with the training average so test data never informs training.
make_matrix <- function(df, inputs, means = NULL) {
  x <- df %>% mutate(log_pick = log(draft_pick)) %>% select(all_of(inputs)) %>% as.matrix()
  if (is.null(means)) means <- colMeans(x, na.rm = TRUE)
  for (j in seq_len(ncol(x))) x[is.na(x[, j]), j] <- means[j]
  list(x = x, means = means)
}

# Draft position alone: the bar every other model has to clear.
predict_draft_only <- function(train, test, college) {
  fit <- lm(ppg ~ log(draft_pick), train)
  unname(predict(fit, test))
}

predict_ridge <- function(train, test, inputs) {
  tr <- make_matrix(train, inputs)
  te <- make_matrix(test, inputs, tr$means)
  set.seed(SEED)
  fit <- cv.glmnet(tr$x, train$ppg, alpha = 0, nfolds = 5)
  as.vector(predict(fit, te$x, s = "lambda.min"))
}

predict_college_only  <- function(train, test, college) predict_ridge(train, test, college)
predict_draft_college <- function(train, test, college) {
  predict_ridge(train, test, c("log_pick", college))
}

# Version 1's model, with a fixed seed.
predict_xgboost <- function(train, test, college) {
  inputs <- c("log_pick", college)
  tr <- make_matrix(train, inputs)
  te <- make_matrix(test, inputs, tr$means)
  params <- list(objective = "reg:squarederror", eta = 0.03, max_depth = 3,
                 min_child_weight = 5, subsample = 0.8, colsample_bytree = 0.8, lambda = 1.5)
  dtrain <- xgboost::xgb.DMatrix(tr$x, label = train$ppg)
  set.seed(SEED)
  cv <- xgboost::xgb.cv(params = params, data = dtrain, nrounds = 400, nfold = 5, verbose = 0)
  rounds <- which.min(cv$evaluation_log$test_rmse_mean)
  set.seed(SEED)
  fit <- xgboost::xgb.train(params = params, data = dtrain, nrounds = rounds, verbose = 0)
  predict(fit, xgboost::xgb.DMatrix(te$x))
}

MODELS <- list(college_only = predict_college_only, xgboost = predict_xgboost,
               draft_college = predict_draft_college, draft_only = predict_draft_only)

# Predict each draft class from earlier classes, using only NFL seasons that had
# been played by that draft.
walk_forward <- function(players, nfl_games, years = VALIDATION_YEARS, models = MODELS) {
  actual <- add_label(players, nfl_games)
  map_dfr(years, function(yr) {
    known <- add_label(players, nfl_games, as_of = yr)
    map_dfr(SKILL_POS, function(pos) {
      train <- filter(known, position == pos, draft_year < yr, !is.na(ppg))
      test  <- filter(actual, position == pos, draft_year == yr, !is.na(ppg))
      preds <- map_dfc(models, ~ .x(train, test, COLLEGE_INPUTS[[pos]]))
      bind_cols(select(test, player, position, draft_year, draft_pick, draft_team, ppg), preds)
    })
  })
}

r_squared <- function(actual, pred) {
  1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2)
}

score <- function(preds, models = names(MODELS)) {
  preds %>%
    pivot_longer(all_of(models), names_to = "model", values_to = "pred") %>%
    group_by(position, model) %>%
    summarise(n = n(), r2 = r_squared(ppg, pred), rmse = sqrt(mean((ppg - pred)^2)),
              .groups = "drop")
}

# Bootstrap the change in squared error between two models, resampling players.
compare <- function(preds, a, b, draws = 5000) {
  gain <- (preds$ppg - preds[[b]])^2 - (preds$ppg - preds[[a]])^2
  set.seed(SEED)
  boot <- replicate(draws, mean(sample(gain, replace = TRUE)))
  tibble(better = a, than = b, mse_gain = mean(gain),
         low = quantile(boot, 0.025), high = quantile(boot, 0.975))
}
