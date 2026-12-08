# =============================================================================
# 05_landing_predict.R  --  Apply landing multipliers, build final 2026 board
# =============================================================================
# base_ppg (model: college features + draft capital) x landing_multiplier
#   = final_ppg. Then express as 0-100 grades and assign data-driven tiers.
# Landing multipliers come from your landing model output
# (outputs_2026/all_landing_grades_2026.csv), which is WIDE: one row per team
# with QB_mult / RB_mult / WR_mult / TE_mult columns.
# =============================================================================

# Load + reshape the (wide) landing multiplier table to long (team, pos, mult).
load_landing_multipliers <- function(path = file.path(OUT_DIR,
                                       "all_landing_grades_2026.csv")) {
  if (!file.exists(path)) { warning("Landing file not found: ", path); return(NULL) }
  lm <- readr::read_csv(path, show_col_types = FALSE)
  needed <- c("team","QB_mult","RB_mult","WR_mult","TE_mult")
  if (!all(needed %in% names(lm))) {
    warning("Landing file missing expected columns. Present: ",
            paste(names(lm), collapse = ", "), ". Using neutral 1.0.")
    return(NULL)
  }
  lm %>%
    dplyr::transmute(draft_team = nflreadr::clean_team_abbrs(team),
                     QB = QB_mult, RB = RB_mult, WR = WR_mult, TE = TE_mult) %>%
    tidyr::pivot_longer(c(QB, RB, WR, TE), names_to = "position",
                        values_to = "multiplier")
}

# Data-driven tier thresholds from historical 3-yr PPR PPG per position.
tier_thresholds <- function(label, crosswalk) {
  crosswalk %>%
    inner_join(label, by = "gsis_id") %>%
    filter(!is.na(ppr_ppg)) %>%
    group_by(position) %>%
    summarise(
      t1 = quantile(ppr_ppg, 0.90, na.rm = TRUE),  # ~top tier
      t2 = quantile(ppr_ppg, 0.75, na.rm = TRUE),
      t3 = quantile(ppr_ppg, 0.55, na.rm = TRUE),
      .groups = "drop"
    )
}

assign_tier <- function(pos, ppg, thr) {
  row <- thr[thr$position == pos, ]
  if (nrow(row) == 0 || is.na(ppg)) return(NA_character_)
  if (ppg >= row$t1) paste0(pos, "1")
  else if (ppg >= row$t2) paste0(pos, "2")
  else if (ppg >= row$t3) paste0(pos, "3")
  else paste0(pos, "4+")
}

# Build the final ranked board for the prediction class.
build_board <- function(frames, models, label, crosswalk,
                        predict_year = PREDICT_YEAR) {
  mult <- load_landing_multipliers()
  thr  <- tier_thresholds(label, crosswalk)

  board <- purrr::imap_dfr(frames, function(df, pos) {
    rookies <- dplyr::filter(df, draft_year == predict_year)
    if (nrow(rookies) == 0) return(NULL)
    m <- models[[pos]]; if (is.null(m)) return(NULL)
    rookies$base_ppg <- predict_ppg(m, rookies)
    dplyr::transmute(rookies, position = pos,
      player     = dplyr::coalesce(pfr_name, merge_name),
      draft_team = nflreadr::clean_team_abbrs(draft_team),
      draft_round, draft_pick, base_ppg)
  })

  if (is.null(board) || nrow(board) == 0) {
    warning("No ", predict_year, " prospects found -- is the class in load_draft_picks() yet?")
    return(tibble::tibble())
  }

  if (!is.null(mult)) {
    board <- dplyr::left_join(board, mult, by = c("draft_team", "position"))
  } else {
    board$multiplier <- NA_real_
  }

  # Grade against the HISTORICAL PPR PPG distribution per position (smooth and
  # absolute) rather than the tiny within-class set, which bucketed at 10s.
  hist <- crosswalk %>% dplyr::inner_join(label, by = "gsis_id") %>%
    dplyr::filter(!is.na(ppr_ppg)) %>% dplyr::select(position, ppr_ppg)
  ecdfs <- lapply(split(hist$ppr_ppg, hist$position), stats::ecdf)
  grade_one <- function(pos, val) {
    e <- ecdfs[[pos]]
    if (is.null(e) || is.na(val)) return(NA_real_)
    round(100 * e(val), 1)
  }

  board %>%
    dplyr::mutate(multiplier = dplyr::coalesce(multiplier, 1.0),
                  final_ppg      = base_ppg * multiplier,
                  prospect_grade = mapply(grade_one, position, base_ppg),
                  final_grade    = mapply(grade_one, position, final_ppg)) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(tier = assign_tier(position, final_ppg, thr)) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(dplyr::desc(final_ppg)) %>%
    dplyr::mutate(overall_rank = dplyr::row_number())
}