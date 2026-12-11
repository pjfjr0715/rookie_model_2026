# Join college features to draftees, and build the NFL label.

# College inputs per position. A short, fixed list: there are only 60-200
# training players per position.
COLLEGE_INPUTS <- list(
  QB = c("adj_yds_per_att_final", "adj_yds_per_att_peak", "comp_pct_final",
         "sack_rate_final", "epa_per_dropback_final", "college_seasons"),
  RB = c("yds_per_car_final", "epa_per_car_final", "explosive_rate_final",
         "carry_share_final", "carry_share_peak", "college_seasons"),
  WR = c("yds_per_team_att_final", "yds_per_team_att_peak", "dominator_final",
         "dominator_peak", "yds_per_rec_final", "college_seasons"),
  TE = c("yds_per_team_att_final", "yds_per_team_att_peak", "dominator_final",
         "dominator_peak", "yds_per_rec_final", "college_seasons")
)

# Match on ESPN id first. For the rest, match on name, but only if the college
# career ended one or two seasons before the draft and the name is unique.
match_players <- function(draftees, features) {
  by_id <- inner_join(draftees, features, by = c("espn_id" = "id"), na_matches = "never") %>%
    mutate(matched_by = "id")
  candidates <- features %>%
    mutate(name_key = nflreadr::clean_player_names(name, lowercase = TRUE))
  by_name <- draftees %>%
    anti_join(by_id, by = c("player", "draft_year")) %>%
    inner_join(candidates, by = "name_key", relationship = "many-to-many") %>%
    filter(draft_year - last_college_season >= 1, draft_year - last_college_season <= 2) %>%
    group_by(player, draft_year) %>%
    filter(n() == 1) %>%
    ungroup() %>%
    mutate(matched_by = "name")
  bind_rows(by_id, by_name)
}

build_players <- function(draftees, features) {
  source_for <- c(QB = "passing", RB = "rushing", WR = "receiving", TE = "receiving")
  map_dfr(names(source_for), function(pos) {
    match_players(filter(draftees, position == pos), features[[source_for[[pos]]]])
  }) %>%
    select(-any_of(c("name", "id", "name_key"))) %>%
    arrange(draft_year, draft_pick)
}

# PPR fantasy points per game over a player's first three seasons, using only
# NFL seasons before `as_of`. The backtest sets `as_of` to the test draft year,
# because later seasons had not been played on that draft night.
add_label <- function(players, nfl_games, as_of = Inf) {
  label <- nfl_games %>%
    filter(season < as_of) %>%
    inner_join(distinct(players, gsis_id, draft_year), by = "gsis_id",
               na_matches = "never") %>%
    filter(season >= draft_year, season < draft_year + N_OUTCOME_YEARS) %>%
    group_by(gsis_id) %>%
    summarise(nfl_games = n(), ppg = mean(ppr, na.rm = TRUE), .groups = "drop")
  left_join(players, label, by = "gsis_id", na_matches = "never")
}
