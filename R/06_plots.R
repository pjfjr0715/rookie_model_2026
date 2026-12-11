# Figures for the README.

suppressPackageStartupMessages(library(ggplot2))

MODEL_LABELS <- c(draft_only = "Draft position only", draft_college = "Draft + college (ridge)",
                  xgboost = "Draft + college (XGBoost)", college_only = "College only")

chart_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        strip.text = element_text(face = "bold"), legend.position = "none")

make_plots <- function(preds, scores, dir = file.path(OUT_DIR, "plots")) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)

  bars <- scores %>%
    mutate(model = factor(MODEL_LABELS[model], rev(MODEL_LABELS)),
           position = factor(position, SKILL_POS))
  p <- ggplot(bars, aes(r2, model, fill = model == "Draft position only")) +
    geom_col(width = 0.65) +
    geom_vline(xintercept = 0, colour = "grey40") +
    geom_text(aes(label = sprintf("%.2f", r2), x = pmax(r2, 0)), hjust = -0.15, size = 3.4) +
    facet_wrap(~position) +
    scale_fill_manual(values = c("#b9c4d0", "#257de0")) +
    scale_x_continuous(limits = c(-0.2, 0.55)) +
    labs(title = "Draft position alone is hard to beat",
         subtitle = "Out-of-sample R-squared, 2020-2024 draft classes (higher is better)",
         x = NULL, y = NULL) +
    chart_theme + theme(panel.grid.major.y = element_blank())
  ggsave(file.path(dir, "model_comparison.png"), p, width = 9, height = 5.5, dpi = 150,
         bg = "white")

  p <- ggplot(mutate(preds, position = factor(position, SKILL_POS)), aes(draft_only, ppg)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
    geom_point(colour = "#257de0", alpha = 0.55, size = 1.8) +
    facet_wrap(~position) +
    labs(title = "Predicted vs. actual fantasy points per game",
         subtitle = "Draft-position model, 2020-2024 classes. The dashed line is a perfect prediction.",
         x = "Predicted", y = "Actual") +
    chart_theme
  ggsave(file.path(dir, "pred_vs_actual.png"), p, width = 9, height = 6, dpi = 150, bg = "white")
}
