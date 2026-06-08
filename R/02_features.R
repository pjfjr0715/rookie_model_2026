# =============================================================================
# 02_features.R  --  College production features from play-by-play
# =============================================================================
# Pipeline: raw PBP -> player-game -> player-season -> career features.
#
# COLUMN-NAME NOTES (confirmed in handover doc / cfbfastR):
#   receivers : target_player_id (numeric ESPN id), target_player (name)
#   rushers   : rush_player_id   (numeric ESPN id), rush_player   (name)
#   passers   : passer_player_name ONLY (no id -> QBs join by name)
#   yards     : yds_receiving, yds_rushed, yards_gained
#   epa       : EPA (capital)
#   flags     : pass, rush, target, completion, pass_attempt, sack, int, touchdown
#   context   : year (season), week, game_id, pos_team   <-- CONFIRM these 4
#               against your parquet if anything errors; everything else is
#               from the verified list.
# Feature philosophy: with ~100-180 training rows per position, final/peak/avg/
# trajectory on every metric (~32 cols) would overfit. We keep a focused,
# regularization-friendly set: career rate + final-season + peak for the
# headline sticky metrics. Expand later once N grows.
# =============================================================================

# Resolve the season/team/game columns defensively so a rename doesn't break us.
.pick_col <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0) stop("None of these columns found: ",
                             paste(candidates, collapse = ", "))
  hit[1]
}

prep_pbp <- function(pbp) {
  season_col <- .pick_col(pbp, c("year", "season"))
  team_col   <- .pick_col(pbp, c("pos_team", "offense_play", "offense"))
  game_col   <- .pick_col(pbp, c("game_id", "game_id_x"))

  pbp %>%
    mutate(
      .season = .data[[season_col]],
      .team   = .data[[team_col]],
      .game   = .data[[game_col]],
      # normalize flag columns to 0/1 integers
      across(any_of(c("pass","rush","target","completion","pass_attempt",
                      "sack","int","touchdown")),
             ~ ifelse(is.na(.x), 0L, as.integer(.x)))
    )
}

# Team pass plays per game -- denominator for the YPRR / TPRR proxies.
team_pass_plays <- function(pbp) {
  pbp %>%
    group_by(.season, .team, .game) %>%
    summarise(team_pass_plays = sum(.data$pass, na.rm = TRUE), .groups = "drop")
}

# ---- Receiving player-game (WR / TE / pass-catching RB) ---------------------
receiving_player_game <- function(pbp, tpp) {
  pbp %>%
    filter(!is.na(.data$target_player_id)) %>%
    mutate(player_id = as.character(.data$target_player_id),
           player    = .data$target_player) %>%
    group_by(player_id, player, .season, .team, .game) %>%
    summarise(
      targets    = sum(.data$target, na.rm = TRUE),
      receptions = sum(.data$completion * .data$target, na.rm = TRUE),
      rec_yards  = sum(.data$yds_receiving, na.rm = TRUE),
      rec_tds    = sum(.data$touchdown * .data$target, na.rm = TRUE),
      rec_epa    = sum(.data$EPA, na.rm = TRUE),
      .groups    = "drop"
    ) %>%
    left_join(tpp, by = c(".season", ".team", ".game"))
}

# ---- Rushing player-game (RB) ----------------------------------------------
rushing_player_game <- function(pbp) {
  pbp %>%
    filter(!is.na(.data$rush_player_id)) %>%
    mutate(player_id = as.character(.data$rush_player_id),
           player    = .data$rush_player) %>%
    group_by(player_id, player, .season, .team, .game) %>%
    summarise(
      carries     = sum(.data$rush, na.rm = TRUE),
      rush_yards  = sum(.data$yds_rushed, na.rm = TRUE),
      rush_tds    = sum(.data$touchdown * .data$rush, na.rm = TRUE),
      rush_epa    = sum(.data$EPA * .data$rush, na.rm = TRUE),
      explosive   = sum(.data$yds_rushed >= 15, na.rm = TRUE),
      stuffed     = sum(.data$yds_rushed <= 0 & .data$rush == 1, na.rm = TRUE),
      .groups     = "drop"
    )
}

# ---- Passing player-game (QB, keyed by NAME) --------------------------------
passing_player_game <- function(pbp) {
  pbp %>%
    filter(!is.na(.data$passer_player_name)) %>%
    mutate(merge_name = nflreadr::clean_player_names(.data$passer_player_name,
                                                     lowercase = TRUE)) %>%
    group_by(merge_name, .season, .team, .game) %>%
    summarise(
      attempts    = sum(.data$pass_attempt, na.rm = TRUE),
      completions = sum(.data$completion, na.rm = TRUE),
      sacks       = sum(.data$sack, na.rm = TRUE),
      ints        = sum(.data$int, na.rm = TRUE),
      pass_yards  = sum(.data$yds_receiving, na.rm = TRUE),   # air yards credited on completions
      pass_tds    = sum(.data$touchdown * .data$pass, na.rm = TRUE),
      pass_epa    = sum(.data$EPA * .data$pass, na.rm = TRUE),
      dropbacks   = sum(.data$pass_attempt, na.rm = TRUE) + sum(.data$sack, na.rm = TRUE),
      .groups     = "drop"
    )
}

# ---- Career rollups ---------------------------------------------------------
# Helper: collapse player-season values to career final / peak / mean.
.season_rollup <- function(df, group, value, prefix) {
  df %>%
    group_by(across(all_of(group))) %>%
    arrange(.season, .by_group = TRUE) %>%
    summarise(
      "{prefix}_final" := dplyr::last(.data[[value]]),
      "{prefix}_peak"  := max(.data[[value]], na.rm = TRUE),
      "{prefix}_mean"  := mean(.data[[value]], na.rm = TRUE),
      .groups = "drop"
    )
}

# Receiving career features (per ESPN player_id) ------------------------------
receiving_career <- function(rec_pg) {
  # per player-season aggregates
  season <- rec_pg %>%
    group_by(player_id, player, .season) %>%
    summarise(
      games        = n_distinct(.game),
      targets      = sum(targets),
      receptions   = sum(receptions),
      rec_yards    = sum(rec_yards),
      rec_tds      = sum(rec_tds),
      rec_epa      = sum(rec_epa),
      tm_pass      = sum(team_pass_plays, na.rm = TRUE),
      .groups      = "drop"
    ) %>%
    mutate(
      yprr_proxy   = rec_yards / pmax(tm_pass, 1),     # yards / team pass plays
      tprr_proxy   = targets   / pmax(tm_pass, 1),     # targets / team pass plays
      ypt          = rec_yards / pmax(targets, 1),
      epa_target   = rec_epa   / pmax(targets, 1),
      dominator    = 0.8 * rec_yards + 0.2 * rec_tds   # weighted (80/20) raw; scaled below
    )

  # Market share within team-season:
  ms <- rec_pg %>%
    group_by(.season, .team) %>%
    summarise(tm_rec_yards = sum(rec_yards), tm_rec_tds = sum(rec_tds),
              tm_targets = sum(targets), .groups = "drop")
  season_ms <- rec_pg %>%
    group_by(player_id, .season, .team) %>%
    summarise(p_yards = sum(rec_yards), p_tds = sum(rec_tds),
              p_targets = sum(targets), .groups = "drop") %>%
    left_join(ms, by = c(".season", ".team")) %>%
    mutate(
      rec_ms      = p_yards / pmax(tm_rec_yards, 1),
      target_share= p_targets / pmax(tm_targets, 1),
      dom_rating  = 0.8 * (p_yards / pmax(tm_rec_yards, 1)) +
                    0.2 * (p_tds   / pmax(tm_rec_tds, 1))
    ) %>%
    group_by(player_id, .season) %>%
    summarise(rec_ms = max(rec_ms), target_share = max(target_share),
              dom_rating = max(dom_rating), .groups = "drop")

  season <- season %>% left_join(season_ms, by = c("player_id", ".season"))

  # career: final / peak / mean of the headline metrics
  metrics <- c("yprr_proxy","tprr_proxy","ypt","epa_target",
               "dom_rating","target_share","rec_ms")
  roll <- purrr::reduce(metrics, function(acc, m) {
    left_join(acc, .season_rollup(season, "player_id", m, m), by = "player_id")
  }, .init = distinct(season, player_id, player))

  roll %>%
    left_join(
      season %>% group_by(player_id) %>%
        summarise(rec_seasons = n(), rec_games = sum(games),
                  career_rec_yards = sum(rec_yards), .groups = "drop"),
      by = "player_id"
    )
}

# Rushing career features (per ESPN player_id) --------------------------------
rushing_career <- function(rush_pg) {
  season <- rush_pg %>%
    group_by(player_id, player, .season, .team) %>%
    summarise(games = n_distinct(.game), carries = sum(carries),
              rush_yards = sum(rush_yards), rush_tds = sum(rush_tds),
              rush_epa = sum(rush_epa), explosive = sum(explosive),
              stuffed = sum(stuffed), .groups = "drop")
  # team rush market share
  tm <- season %>% group_by(.season, .team) %>%
    summarise(tm_carries = sum(carries), .groups = "drop")
  season <- season %>% left_join(tm, by = c(".season", ".team")) %>%
    mutate(
      ypc            = rush_yards / pmax(carries, 1),
      epa_rush       = rush_epa / pmax(carries, 1),
      explosive_rate = explosive / pmax(carries, 1),
      stuff_rate     = stuffed / pmax(carries, 1),
      rush_ms        = carries / pmax(tm_carries, 1),
      carries_g      = carries / pmax(games, 1)
    )
  metrics <- c("ypc","epa_rush","explosive_rate","stuff_rate","rush_ms","carries_g")
  roll <- purrr::reduce(metrics, function(acc, m) {
    left_join(acc, .season_rollup(season, "player_id", m, m), by = "player_id")
  }, .init = distinct(season, player_id, player))
  roll %>% left_join(
    season %>% group_by(player_id) %>%
      summarise(rush_seasons = n(), rush_games = sum(games),
                career_carries = sum(carries), .groups = "drop"),
    by = "player_id")
}

# Passing career features (per QB merge_name) ---------------------------------
passing_career <- function(pass_pg) {
  season <- pass_pg %>%
    group_by(merge_name, .season) %>%
    summarise(games = n_distinct(.game), attempts = sum(attempts),
              completions = sum(completions), sacks = sum(sacks),
              ints = sum(ints), pass_yards = sum(pass_yards),
              pass_tds = sum(pass_tds), pass_epa = sum(pass_epa),
              dropbacks = sum(dropbacks), .groups = "drop") %>%
    mutate(
      aya          = (pass_yards + 20 * pass_tds - 45 * ints) / pmax(attempts, 1),
      epa_db       = pass_epa / pmax(dropbacks, 1),
      comp_pct     = completions / pmax(attempts, 1),
      td_int       = pass_tds / pmax(ints, 1),
      sack_rate    = sacks / pmax(dropbacks, 1)
    )
  metrics <- c("aya","epa_db","comp_pct","td_int","sack_rate")
  roll <- purrr::reduce(metrics, function(acc, m) {
    left_join(acc, .season_rollup(season, "merge_name", m, m), by = "merge_name")
  }, .init = distinct(season, merge_name))
  roll %>% left_join(
    season %>% group_by(merge_name) %>%
      summarise(pass_seasons = n(), pass_games = sum(games),
                career_attempts = sum(attempts), .groups = "drop"),
    by = "merge_name")
}

# Orchestrator: returns a named list of career feature tables.
build_all_features <- function(pbp_raw) {
  pbp <- prep_pbp(pbp_raw)
  tpp <- team_pass_plays(pbp)

  message("  - receiving features"); rec  <- receiving_career(receiving_player_game(pbp, tpp))
  message("  - rushing features");   rush <- rushing_career(rushing_player_game(pbp))
  message("  - passing features");   pass <- passing_career(passing_player_game(pbp))

  list(receiving = rec, rushing = rush, passing = pass)
}
