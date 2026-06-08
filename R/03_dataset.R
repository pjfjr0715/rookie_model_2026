# =============================================================================
# 03_dataset.R  --  Join college features to NFL outcomes; build model frames
# =============================================================================
# Two join paths:
#   WR / TE / RB : ESPN-id bridge. cfbfastR player_id (ESPN) == players$espn_id
#                  -> gsis_id -> NFL outcome. CFBD placeholder ids (negative)
#                  and ESPN drift fall to a name + draft-year fallback.
#   QB           : name bridge only (no passer id in PBP). merge_name.
#
# Draft capital (round + overall pick) is KEPT as a model feature -- it is the
# single strongest predictor of rookie production (per the depth-chart study)
# and is known at prediction time, so it is not leakage. Only draft_year is
# excluded (it would leak era effects).
# =============================================================================

# ---- 3-year PPR PPG label per drafted player --------------------------------
build_outcome_label <- function(outcomes, crosswalk, n_years = N_OUTCOME_YEARS) {
  ow <- outcomes %>%
    inner_join(distinct(crosswalk, gsis_id, draft_year), by = "gsis_id") %>%
    filter(season >= draft_year, season < draft_year + n_years)

  ow %>%
    group_by(gsis_id) %>%
    summarise(
      nfl_games = dplyr::n(),
      nfl_ppr   = sum(ppr, na.rm = TRUE),
      ppr_ppg   = nfl_ppr / pmax(nfl_games, 1),
      seasons_observed = n_distinct(season),
      .groups = "drop"
    )
}

# ---- ESPN-id bridge for receivers / rushers ---------------------------------
join_espn_bridge <- function(features_tbl, crosswalk, positions) {
  cw <- crosswalk %>%
    filter(position %in% positions, !is.na(espn_id), espn_id != "")

  feat <- features_tbl %>%
    mutate(espn_id = as.character(player_id)) %>%
    filter(!str_starts(espn_id, "-"))            # drop CFBD placeholder ids

  matched <- cw %>% inner_join(feat, by = "espn_id")

  # name+draft-year fallback for the unmatched remainder
  unmatched <- cw %>% anti_join(matched, by = "pfr_id")
  feat_named <- feat %>%
    mutate(merge_name = nflreadr::clean_player_names(player, lowercase = TRUE))
  fb <- unmatched %>%
    inner_join(feat_named, by = "merge_name", relationship = "many-to-many") %>%
    distinct(pfr_id, .keep_all = TRUE)

  bind_rows(matched, fb) %>% distinct(pfr_id, .keep_all = TRUE)
}

# ---- name bridge for QBs ----------------------------------------------------
join_qb_bridge <- function(passing_tbl, crosswalk) {
  crosswalk %>%
    filter(position == "QB") %>%
    inner_join(passing_tbl, by = "merge_name") %>%
    distinct(pfr_id, .keep_all = TRUE)
}

# ---- assemble per-position modeling frames ----------------------------------
assemble_frames <- function(features, crosswalk, label) {
  cw <- crosswalk %>% left_join(label, by = "gsis_id")

  wr <- join_espn_bridge(features$receiving, cw, "WR")
  te <- join_espn_bridge(features$receiving, cw, "TE")
  rb <- join_espn_bridge(features$rushing,   cw, "RB") %>%
    # give RBs their receiving profile too
    left_join(select(features$receiving, espn_id = player_id,
                     starts_with("yprr_proxy"), starts_with("epa_target"),
                     starts_with("target_share")) %>%
                mutate(espn_id = as.character(espn_id)),
              by = "espn_id")
  qb <- join_qb_bridge(features$passing, cw)

  list(QB = qb, RB = rb, WR = wr, TE = te)
}

# Numeric feature columns per position (drops identifiers, label, draft_year).
# draft_round and draft_pick are intentionally KEPT.
feature_cols <- function(df) {
  id_like <- c("gsis_id","pfr_id","espn_id","player_id","player","merge_name",
               "full_name","pfr_name","position","draft_team",
               "draft_year",                       # drop (era leakage)
               "nfl_games","nfl_ppr","ppr_ppg","seasons_observed")
  setdiff(names(df)[vapply(df, is.numeric, logical(1))], id_like)
}