# Projection board for the current class.

# `projected_ppg` uses draft position alone, the best model in the backtest.
# The college-only projection and the landing multiplier are shown for context
# and do not change the ranking, because neither improved the backtest.
build_board <- function(players, nfl_games, landing) {
  train_all <- add_label(players, nfl_games, as_of = PREDICT_YEAR)
  rookies <- add_label(players, nfl_games) %>% filter(draft_year == PREDICT_YEAR)
  map_dfr(SKILL_POS, function(pos) {
    train <- filter(train_all, position == pos, draft_year < PREDICT_YEAR, !is.na(ppg))
    test  <- filter(rookies, position == pos)
    test %>% mutate(
      projected_ppg = predict_draft_only(train, test, NULL),
      college_only_ppg = predict_college_only(train, test, COLLEGE_INPUTS[[pos]]))
  }) %>%
    left_join(landing, by = c("draft_year", "draft_team" = "team", "position")) %>%
    arrange(desc(projected_ppg)) %>%
    transmute(rank = row_number(), player, position, draft_team, draft_round, draft_pick,
              projected_ppg, college_only_ppg, landing_multiplier = multiplier,
              games_so_far = nfl_games, ppg_so_far = ppg)
}
