#!/usr/bin/env Rscript

source("scripts/mortality/paper_figure_helpers.R")

message("Building Figure S6: age-specific exploratory causes")
results <- read_paper_results()
exploratory_causes <- c("Infectious diseases", "Renal diseases", "Neoplasms")
plot_data <- results[
  cause %chin% exploratory_causes & age_group %chin% paper_age_specific_levels
]
if (nrow(plot_data) != 36L) stop("Figure S6 requires 36 exploratory age-specific rows.")

plot_data[, cause := factor(cause, levels = exploratory_causes)]
plot_data[, age_group := factor(age_group, levels = paper_age_specific_levels)]
plot_data[, period := factor(period, levels = rev(paper_period_levels))]
plot_data[, fdr_supported := !is.na(main_fdr_q_all_cause_specific) &
  main_fdr_q_all_cause_specific < 0.05]
plot_data[, fill_key := paste(age_group, fdr_supported, sep = "__")]

age_point_shapes <- c("<65" = 21, "65-74" = 22, "75+" = 24)
age_fill_values <- c(
  "<65__FALSE" = "white", "<65__TRUE" = paper_age_colors[["<65"]],
  "65-74__FALSE" = "white", "65-74__TRUE" = paper_age_colors[["65-74"]],
  "75+__FALSE" = "white", "75+__TRUE" = paper_age_colors[["75+"]]
)

dodge <- position_dodge(width = 0.58)
figure_s6 <- ggplot(
  plot_data,
  aes(x = rate_ratio, y = period, color = age_group, shape = age_group)
) +
  geom_vline(xintercept = 1, color = "grey50", linewidth = 0.5, linetype = "22") +
  geom_errorbar(
    aes(xmin = ci_lower, xmax = ci_upper),
    orientation = "y",
    position = dodge,
    width = 0.16,
    linewidth = 0.65
  ) +
  geom_point(
    aes(fill = fill_key),
    position = dodge,
    size = 3.0,
    stroke = 0.85
  ) +
  facet_wrap(~ cause, ncol = 3) +
  scale_color_manual(values = paper_age_colors) +
  scale_shape_manual(values = age_point_shapes) +
  scale_fill_manual(values = age_fill_values, guide = "none") +
  scale_x_log10(
    breaks = c(0.65, 0.80, 1.00, 1.20, 1.45),
    labels = label_number(accuracy = 0.01),
    limits = c(0.60, 1.55)
  ) +
  labs(
    title = "Age-specific associations for exploratory causes",
    subtitle = "Filled points satisfy q<0.05 across all 112 retained cause-specific tests",
    x = "Rate ratio (log scale)",
    y = NULL,
    color = "Age group",
    shape = "Age group",
    caption = "Points are rate ratios and horizontal lines are 95% confidence intervals from separate age-specific fixed-effects Poisson models."
  ) +
  paper_theme(10) +
  theme(panel.spacing = unit(6, "mm"))

output_dir <- "figs/mortality/environmental_research_supplement_v1_2026-11-21"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
ggsave(
  file.path(output_dir, "figure_s06_exploratory_age.png"),
  figure_s6,
  width = 12,
  height = 6.8,
  units = "in",
  dpi = 400,
  bg = "white"
)
ggsave(
  file.path(output_dir, "figure_s06_exploratory_age.pdf"),
  figure_s6,
  width = 12,
  height = 6.8,
  units = "in",
  device = "pdf",
  family = "Helvetica",
  bg = "white"
)

