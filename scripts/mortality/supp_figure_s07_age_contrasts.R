#!/usr/bin/env Rscript

source("scripts/mortality/paper_figure_helpers.R")

message("Building Figure S7: older-versus-younger age contrasts")
contrast_path <- paste0(
  "outputs/mortality/paper_master_34kt/amended_v2_2026-11-18/",
  "age_interaction_contrasts_34kt_amended_v2.csv"
)
if (!file.exists(contrast_path)) stop("Missing frozen age contrasts: ", contrast_path)

contrasts <- fread(contrast_path)
retained_causes <- c(
  "Cardiovascular",
  "Respiratory",
  "Infectious diseases",
  "Injuries",
  "Neuropsychiatric disorders",
  "Renal diseases",
  "Neoplasms"
)
plot_data <- contrasts[
  cause %chin% retained_causes &
    reference_group == "<65" &
    comparison_group %chin% c("65-74", "75+")
]
if (nrow(plot_data) != 56L) stop("Figure S7 requires 56 focused age contrasts.")

plot_data[, cause := factor(cause, levels = retained_causes)]
plot_data[, period := factor(period, levels = rev(paper_period_levels))]
plot_data[, comparison_group := factor(comparison_group, levels = c("65-74", "75+"))]
plot_data[, fdr_supported := !is.na(contrast_fdr_q_age_focus_56) &
  contrast_fdr_q_age_focus_56 < 0.05]
plot_data[, fill_key := paste(comparison_group, fdr_supported, sep = "__")]

comparison_colors <- c("65-74" = "#D55E00", "75+" = "#6A3D9A")
comparison_shapes <- c("65-74" = 22, "75+" = 24)
comparison_fills <- c(
  "65-74__FALSE" = "white", "65-74__TRUE" = comparison_colors[["65-74"]],
  "75+__FALSE" = "white", "75+__TRUE" = comparison_colors[["75+"]]
)

dodge <- position_dodge(width = 0.50)
figure_s7 <- ggplot(
  plot_data,
  aes(
    x = contrast_ratio_of_rate_ratios,
    y = period,
    color = comparison_group,
    shape = comparison_group
  )
) +
  geom_vline(xintercept = 1, color = "grey50", linewidth = 0.45, linetype = "22") +
  geom_errorbar(
    aes(xmin = contrast_ci_lower, xmax = contrast_ci_upper),
    orientation = "y",
    position = dodge,
    width = 0.15,
    linewidth = 0.58
  ) +
  geom_point(
    aes(fill = fill_key),
    position = dodge,
    size = 2.7,
    stroke = 0.8
  ) +
  facet_wrap(~ cause, ncol = 4) +
  scale_color_manual(values = comparison_colors) +
  scale_shape_manual(values = comparison_shapes) +
  scale_fill_manual(values = comparison_fills, guide = "none") +
  scale_x_log10(
    breaks = c(0.65, 0.80, 1.00, 1.25, 1.60, 2.00),
    labels = label_number(accuracy = 0.01),
    limits = c(0.60, 2.10)
  ) +
  labs(
    title = "Older-versus-younger contrasts across retained causes",
    subtitle = "No focused contrast satisfied q<0.05 across the prespecified family of 56 tests",
    x = "Ratio of rate ratios (log scale)",
    y = NULL,
    color = "Comparison with <65",
    shape = "Comparison with <65",
    caption = "Points are ratios of rate ratios and horizontal lines are 95% confidence intervals from jointly fitted stacked-age models."
  ) +
  paper_theme(9.2) +
  theme(panel.spacing = unit(4.5, "mm"))

output_dir <- "figs/mortality/environmental_research_supplement_v1_2026-11-21"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
ggsave(
  file.path(output_dir, "figure_s07_age_contrasts.png"),
  figure_s7,
  width = 13.5,
  height = 7.6,
  units = "in",
  dpi = 400,
  bg = "white"
)
ggsave(
  file.path(output_dir, "figure_s07_age_contrasts.pdf"),
  figure_s7,
  width = 13.5,
  height = 7.6,
  units = "in",
  device = "pdf",
  family = "Helvetica",
  bg = "white"
)

