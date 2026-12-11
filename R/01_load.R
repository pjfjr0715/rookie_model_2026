# Load college play-by-play, NFL results and the player-id crosswalk.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
})

CFB_URL <- paste0("https://github.com/sportsdataverse/sportsdataverse-data/releases/",
                  "download/cfbfastR_cfb_pbp/play_by_play_%d.rds")

CFB_COLS <- c(
  "season", "game_id", "pos_team", "EPA", "pass", "rush", "completion", "pass_attempt",
  "sack", "int", "touchdown", "yds_receiving", "yds_rushed", "passer_player_name",
  "receiver_player_name", "reception_player_id", "rusher_player_name", "rush_player_id",
  "completion_player_id", "incompletion_player_id"
)

# About 750 MB on the first run, cached after that.
load_college_pbp <- function(seasons = CFB_SEASONS) {
  dir.create(CACHE_DIR, showWarnings = FALSE, recursive = TRUE)
  map_dfr(seasons, function(s) {
    path <- file.path(CACHE_DIR, sprintf("cfb_%d.rds", s))
    if (!file.exists(path)) {
      message("Downloading ", s, " college play-by-play")
      raw <- file.path(tempdir(), "cfb.rds")
      download.file(sprintf(CFB_URL, s), raw, mode = "wb", quiet = TRUE)
      slim <- readRDS(raw) %>%
        as_tibble() %>%
        select(all_of(CFB_COLS)) %>%
        mutate(across(ends_with("_id"), as.character))
      saveRDS(slim, path)
    }
    readRDS(path)
  })
}

# One row per player per regular-season NFL game.
load_nfl_games <- function(seasons = NFL_SEASONS) {
  nflreadr::load_player_stats(seasons) %>%
    as_tibble() %>%
    filter(season_type == "REG", !is.na(player_id)) %>%
    transmute(gsis_id = player_id, season, week, ppr = fantasy_points_ppr)
}

# One row per drafted skill player, with the ids that link college to the NFL.
# College ids are ESPN athlete ids; nflverse maps those to its own gsis_id.
load_draftees <- function() {
  ids <- nflreadr::load_players() %>%
    as_tibble() %>%
    filter(!is.na(pfr_id)) %>%
    distinct(pfr_id, .keep_all = TRUE) %>%
    transmute(pfr_id, espn_id = as.character(espn_id), player_gsis = gsis_id)
  nflreadr::load_draft_picks() %>%
    as_tibble() %>%
    filter(season > min(CFB_SEASONS), season <= PREDICT_YEAR, position %in% SKILL_POS) %>%
    transmute(pfr_id = pfr_player_id, draft_gsis = gsis_id, player = pfr_player_name,
              position, draft_year = season, draft_round = round, draft_pick = pick,
              draft_team = nflreadr::clean_team_abbrs(team)) %>%
    left_join(ids, by = "pfr_id", na_matches = "never") %>%
    mutate(gsis_id = coalesce(player_gsis, draft_gsis),
           name_key = nflreadr::clean_player_names(player, lowercase = TRUE)) %>%
    select(-player_gsis, -draft_gsis)
}
