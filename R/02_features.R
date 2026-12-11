# Turn college plays into one row of career features per player.
#
# Column note: in this data `target_player_id` is filled in ONLY on incomplete
# passes. Catches are credited through `reception_player_id`. Version 1 used the
# target column, so receivers had almost no college yards.
# tests/test_pipeline.R checks known players to stop that happening again.

safe_div <- function(a, b) ifelse(b > 0, a / b, NA_real_)

# Final-season and best-season value for each metric.
career_rollup <- function(season_stats, metrics) {
  season_stats %>%
    arrange(id, season) %>%
    group_by(id) %>%
    summarise(
      across(all_of(metrics), list(final = last, peak = ~ suppressWarnings(max(.x, na.rm = TRUE)))),
      college_seasons = n(),
      last_college_season = max(season),
      .groups = "drop"
    ) %>%
    mutate(across(where(is.numeric), ~ ifelse(is.finite(.x), .x, NA_real_)))
}

most_common <- function(x) names(sort(table(x), decreasing = TRUE))[1]

# Some plays carry a player's name with no id, and a few carry a wrong id. Give
# every play for a team-season name that name's most common id. `name` is the
# column holding the display name.
fill_ids <- function(plays, name) {
  plays <- plays %>% rename(name = all_of(name)) %>% filter(!is.na(name))
  key <- plays %>%
    filter(!is.na(id)) %>%
    count(season, pos_team, name, id) %>%
    group_by(season, pos_team, name) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(season, pos_team, name, key_id = id)
  plays %>%
    left_join(key, by = c("season", "pos_team", "name")) %>%
    mutate(id = key_id) %>%
    filter(!is.na(id)) %>%
    select(-key_id)
}

receiving_features <- function(pbp) {
  team <- pbp %>%
    filter(pass == 1) %>%
    group_by(season, pos_team, game_id) %>%
    summarise(team_att = sum(pass_attempt, na.rm = TRUE),
              team_yds = sum(yds_receiving, na.rm = TRUE),
              team_td = sum(touchdown * completion, na.rm = TRUE), .groups = "drop")
  games <- pbp %>%
    filter(completion == 1) %>%
    mutate(id = reception_player_id) %>%
    fill_ids("receiver_player_name") %>%
    group_by(id, season, pos_team, game_id) %>%
    summarise(name = first(name), rec = n(),
              yds = sum(yds_receiving, na.rm = TRUE),
              td = sum(touchdown, na.rm = TRUE), .groups = "drop") %>%
    left_join(team, by = c("season", "pos_team", "game_id"))
  seasons <- games %>%
    group_by(id, season) %>%
    summarise(name = first(name), games = n_distinct(game_id),
              across(c(rec, yds, td, team_att, team_yds, team_td), sum), .groups = "drop") %>%
    mutate(
      yds_per_team_att = safe_div(yds, team_att),
      dominator = 0.8 * safe_div(yds, team_yds) + 0.2 * safe_div(td, team_td),
      yds_per_rec = safe_div(yds, rec)
    )
  seasons %>%
    career_rollup(c("yds_per_team_att", "dominator", "yds_per_rec")) %>%
    left_join(seasons %>% group_by(id) %>%
                summarise(name = most_common(name), rec_yds = sum(yds)), by = "id")
}

rushing_features <- function(pbp) {
  runs <- filter(pbp, rush == 1)
  team <- count(runs, season, pos_team, game_id, name = "team_car")
  seasons <- runs %>%
    mutate(id = rush_player_id) %>%
    fill_ids("rusher_player_name") %>%
    group_by(id, season, pos_team, game_id) %>%
    summarise(name = first(name), car = n(), yds = sum(yds_rushed, na.rm = TRUE),
              epa = sum(EPA, na.rm = TRUE),
              explosive = sum(yds_rushed >= 15, na.rm = TRUE), .groups = "drop") %>%
    left_join(team, by = c("season", "pos_team", "game_id")) %>%
    group_by(id, season) %>%
    summarise(name = first(name), across(c(car, yds, epa, explosive, team_car), sum),
              .groups = "drop") %>%
    mutate(yds_per_car = safe_div(yds, car), epa_per_car = safe_div(epa, car),
           explosive_rate = safe_div(explosive, car), carry_share = safe_div(car, team_car))
  seasons %>%
    career_rollup(c("yds_per_car", "epa_per_car", "explosive_rate", "carry_share")) %>%
    left_join(seasons %>% group_by(id) %>%
                summarise(name = most_common(name), rush_yds = sum(yds)), by = "id")
}

# Passers have an id on completions and incompletions, but only a name on sacks
# and interceptions.
passing_features <- function(pbp) {
  seasons <- pbp %>%
    filter(pass == 1) %>%
    mutate(id = coalesce(completion_player_id, incompletion_player_id)) %>%
    fill_ids("passer_player_name") %>%
    group_by(id, season) %>%
    summarise(name = first(name),
              att = sum(pass_attempt, na.rm = TRUE), cmp = sum(completion, na.rm = TRUE),
              yds = sum(yds_receiving, na.rm = TRUE),
              td = sum(touchdown * completion, na.rm = TRUE),
              ints = sum(int, na.rm = TRUE), sacks = sum(sack, na.rm = TRUE),
              epa = sum(EPA, na.rm = TRUE), .groups = "drop") %>%
    mutate(adj_yds_per_att = safe_div(yds + 20 * td - 45 * ints, att),
           comp_pct = safe_div(cmp, att),
           sack_rate = safe_div(sacks, att + sacks),
           epa_per_dropback = safe_div(epa, att + sacks))
  seasons %>%
    career_rollup(c("adj_yds_per_att", "comp_pct", "sack_rate", "epa_per_dropback")) %>%
    left_join(seasons %>% group_by(id) %>%
                summarise(name = most_common(name), pass_yds = sum(yds)), by = "id")
}

build_college_features <- function(pbp) {
  flags <- c("pass", "rush", "completion", "pass_attempt", "sack", "int", "touchdown")
  pbp <- mutate(pbp, across(all_of(flags), ~ coalesce(as.numeric(.x), 0)))
  list(receiving = receiving_features(pbp), rushing = rushing_features(pbp),
       passing = passing_features(pbp))
}
