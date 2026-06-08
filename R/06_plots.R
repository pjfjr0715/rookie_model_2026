# =============================================================================
# 06_plots.R  --  Generate the figures used in the README.
# =============================================================================
# Run after a pipeline run:
#   source("R/06_plots.R"); make_plots(results)
# Saves PNGs to outputs/plots/ which the README embeds.
# =============================================================================

suppressPackageStartupMessages(library(ggplot2))

make_plots <- function(results, out_dir = file.path(OUT_DIR, "plots")) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  # --- 1. Predicted vs. actual (walk-forward, out-of-sample) -----------------
  pv <- purrr::imap_dfr(results$validation, function(v, pos) {
    if (is.null(v$preds) || nrow(v$preds) == 0) return(NULL)
    dplyr::mutate(v$preds, position = pos)
  })
  if (nrow(pv) > 0) {
    r2lab <- purrr::imap_dfr(results$validation, function(v, pos) {
      if (is.null(v$summary) || nrow(v$summary) == 0) return(NULL)
      tibble::tibble(position = pos, label = sprintf("R^2 = %.2f", v$summary$r2))
    })
    p1 <- ggplot(pv, aes(actual, pred)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") +
      geom_point(aes(colour = position), alpha = 0.6, size = 1.8) +
      facet_wrap(~ position, scales = "free") +
      geom_text(data = r2lab, aes(x = -Inf, y = Inf, label = label),
                hjust = -0.1, vjust = 1.5, size = 3.3, inherit.aes = FALSE) +
      labs(title = "Walk-forward validation: predicted vs. actual 3-yr PPR PPG",
           subtitle = "Out-of-sample (2020-2024 test classes)",
           x = "Actual PPR PPG", y = "Predicted PPR PPG") +
      theme_minimal(base_size = 12) + theme(legend.position = "none")
    ggsave(file.path(out_dir, "pred_vs_actual.png"), p1, width = 8, height = 6, dpi = 150)
  }

  # --- 2. Top of the projected board -----------------------------------------
  if (!is.null(results$board) && nrow(results$board) > 0) {
    top <- results$board %>% dplyr::slice_min(overall_rank, n = 15)
    p2 <- ggplot(top, aes(stats::reorder(player, final_ppg), final_ppg, fill = position)) +
      geom_col() +
      coord_flip() +
      labs(title = sprintf("Top 15 projected rookies (%d)", PREDICT_YEAR),
           x = NULL, y = "Projected 3-yr PPR PPG", fill = "Pos") +
      theme_minimal(base_size = 12)
    ggsave(file.path(out_dir, "top_board.png"), p2, width = 8, height = 6, dpi = 150)
  }

  # --- 3. Feature importance per position ------------------------------------
  imp <- purrr::imap_dfr(results$models, function(m, pos) {
    if (is.null(m)) return(NULL)
    xgboost::xgb.importance(model = m$booster) %>%
      utils::head(8) %>%
      dplyr::mutate(position = pos)
  })
  if (nrow(imp) > 0) {
    p3 <- ggplot(imp, aes(stats::reorder(Feature, Gain), Gain)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      facet_wrap(~ position, scales = "free") +
      labs(title = "What drives each model (XGBoost gain)",
           x = NULL, y = "Importance (gain)") +
      theme_minimal(base_size = 11)
    ggsave(file.path(out_dir, "feature_importance.png"), p3, width = 9, height = 7, dpi = 150)
  }

  message("Saved plots to ", out_dir)
}