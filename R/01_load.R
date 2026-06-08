# =============================================================================
# 01_load.R  --  Package loading and raw data ingestion
# =============================================================================
# Responsibilities:
#   * Resolve paths (set in config.R) and ensure data/output dirs exist
#   * Cached load of cfbfastR college play-by-play (parquet)
#   * Load NFL weekly outcomes (regular season) for the 3-yr PPR PPG label
#   * Build the ID crosswalk that bridges college -> NFL
#
# The crosswalk bridges two incompatible id systems:
#   cfbfastR  : ESPN athlete ids (numeric), in *_player_id columns
#   nflreadr  : load_draft_picks()$cfb_player_id is a sports-reference SLUG.
# We bridge through nflverse load_players() (espn_id <-> gsis_id). Draft
# capital comes from load_draft_picks() joined on the stable pfr id.
# =============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(cfbfastR)
  library(nflreadr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readr)
})

# ---- Paths (from config.R; safe fallbacks if run standalone) ----------------
PROJECT_ROOT <- getOption("rookie.project_root", default = getwd())
CACHE_DIR    <- getOption("rookie.cache_dir", default = file.path(PROJECT_ROOT, "data", "cache"))
OUT_DIR      <- getOption("rookie.out_dir",   default = file.path(PROJECT_ROOT, "outputs"))
dir.create(CACHE_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(OUT_DIR,   showWarnings = FALSE, recursive = TRUE)

# ---- Season params (from config.R; safe fallbacks) --------------------------
if (!exists("CFB_SEASONS"))     CFB_SEASONS     <- 2015:2025
if (!exists("NFL_SEASONS"))     NFL_SEASONS     <- 2015:2025
if (!exists("SKILL_POS"))       SKILL_POS       <- c("QB", "RB", "WR", "TE")
if (!exists("PREDICT_YEAR"))    PREDICT_YEAR    <- 2026
if (!exists("N_OUTCOME_YEARS")) N_OUTCOME_YEARS <- 3

# Cache filename tracks the season span, so changing seasons makes a new cache.
PBP_CACHE <- file.path(CACHE_DIR,
  sprintf("cfb_pbp_%d_%d.parquet", min(CFB_SEASONS), max(CFB_SEASONS)))

# -----------------------------------------------------------------------------
# load_cfb_pbp_cached(): read the parquet if present, else pull from cfbfastR
# and write the cache. The API pull is ~10 min; the parquet read is ~30 s.
# -----------------------------------------------------------------------------
load_cfb_pbp_cached <- function(seasons = CFB_SEASONS, cache_path = PBP_CACHE) {
  if (file.exists(cache_path)) {
    message("Reading cached college PBP: ", cache_path)
    return(arrow::read_parquet(cache_path))
  }
  message("No cache found -- pulling cfbfastR PBP (this is slow)...")
  pbp <- cfbfastR::load_cfb_pbp(seasons = seasons)
  arrow::write_parquet(pbp, cache_path)
  message("Cached PBP to ", cache_path)
  pbp
}

# -----------------------------------------------------------------------------
# load_nfl_outcomes(): weekly regular-season player stats. Aggregated to the
# 3-year PPR PPG label in 03_dataset.R.
# -----------------------------------------------------------------------------
load_nfl_outcomes <- function(seasons = NFL_SEASONS) {
  ps <- nflreadr::load_player_stats(seasons = seasons)
  if ("season_type" %in% names(ps)) ps <- dplyr::filter(ps, .data$season_type == "REG")
  ps %>%
    transmute(
      gsis_id  = .data$player_id,
      position = .data$position,
      season   = .data$season,
      week     = .data$week,
      ppr      = .data$fantasy_points_ppr
    ) %>%
    filter(!is.na(gsis_id), gsis_id != "")
}

# -----------------------------------------------------------------------------
# build_crosswalk(): one row per drafted skill player with every key we need.
# -----------------------------------------------------------------------------
build_crosswalk <- function() {
  players <- nflreadr::load_players()
  draft   <- nflreadr::load_draft_picks()

  players_x <- players %>%
    transmute(
      gsis_id   = .data$gsis_id,
      pfr_id    = .data$pfr_id,
      espn_id   = as.character(.data$espn_id),
      full_name = dplyr::coalesce(.data$display_name, .data$first_name)
    ) %>%
    filter(!is.na(gsis_id), gsis_id != "")

  draft %>%
    filter(.data$season >= min(CFB_SEASONS), .data$position %in% SKILL_POS) %>%
    transmute(
      pfr_id      = .data$pfr_player_id,
      draft_year  = .data$season,
      draft_round = .data$round,
      draft_pick  = .data$pick,
      draft_team  = .data$team,
      position    = .data$position,
      pfr_name    = .data$pfr_player_name
    ) %>%
    left_join(players_x, by = "pfr_id") %>%
    mutate(
      espn_id    = as.character(espn_id),
      merge_name = nflreadr::clean_player_names(
                     dplyr::coalesce(full_name, pfr_name), lowercase = TRUE)
    )
}