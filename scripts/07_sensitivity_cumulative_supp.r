# Supplementary figure: ACC/AHA and ESC guidelines
#   A : prognostic sensitivity and specificity of ACC/AHA hypertension
#       thresholds (clinic, 24-h, daytime, night-time)
#   B1: cumulative mortality by ACC/AHA category (clinic | ambulatory) + aHR
#   B2: cumulative mortality by ESC category (clinic | ambulatory) + aHR
#
# Categories (acc_*_cat, esc_*_cat) are defined in 01_residual_calc.r.
# Adjusted HRs (Hypertension vs Normal) are pooled across the 20 imputed
# datasets with cox_mi() (cox_mi_helper.r).
#
# Object names are prefixed (supp_) so this script does not overwrite p / q
# from 06_prognostic_sensitivity_table_graph.r, which 08_bp_kernel_density.r
# reuses.

library(tidyverse)
library(survival)
library(survminer)
library(patchwork)
library(gridExtra)
library(ggtext)

source("scripts/cox_mi_helper.r")

# =============================================================================
# Panel A: ACC/AHA prognostic sensitivity and specificity
# =============================================================================

# Test positive = SBP or DBP at/above the ACC/AHA hypertension threshold
supp_acc_thresholds <- list(
  Clinic = c(130, 80),
  `24hr` = c(125, 75),
  Daytime = c(130, 80),
  Nighttime = c(110, 65)
)

supp_bp_vars <- list(
  Clinic = c("spot_bp_sys", "spot_bp_dys"),
  `24hr` = c("idaco_sbpbr_avg", "idaco_dia_avg"),
  Daytime = c("idaco_day_sbpbr", "idaco_day_dia"),
  Nighttime = c("idaco_night_sbpbr", "idaco_night_dia")
)

# Sensitivity / specificity with exact (Clopper-Pearson) 95% CIs, as in
# 06_prognostic_sensitivity_table_graph.r
supp_accuracy <- imap_dfr(supp_bp_vars, function(vars, measurement) {
  cuts <- supp_acc_thresholds[[measurement]]
  test_pos <- updated_combined_data[[vars[1]]] >= cuts[1] |
    updated_combined_data[[vars[2]]] >= cuts[2]
  died <- updated_combined_data$vital_status == "died"

  tp <- sum(test_pos & died, na.rm = TRUE)
  fn <- sum(!test_pos & died, na.rm = TRUE)
  tn <- sum(!test_pos & !died, na.rm = TRUE)
  fp <- sum(test_pos & !died, na.rm = TRUE)

  sens_ci <- binom.test(tp, tp + fn)$conf.int
  spec_ci <- binom.test(tn, tn + fp)$conf.int

  tibble(
    Definition = "ACC/AHA",
    Measurement = measurement,
    metric = c("Sensitivity", "Specificity"),
    estimate = 100 * c(tp / (tp + fn), tn / (tn + fp)),
    CI_Lower = 100 * c(sens_ci[1], spec_ci[1]),
    CI_Upper = 100 * c(sens_ci[2], spec_ci[2])
  )
}) |>
  mutate(
    Measurement = factor(
      Measurement,
      levels = c("Clinic", "24hr", "Nighttime", "Daytime")
    ),
    metric = factor(metric, levels = c("Sensitivity", "Specificity"))
  )

cat("\nACC/AHA prognostic accuracy (%):\n")
print(
  supp_accuracy |>
    mutate(across(where(is.numeric), ~ round(.x))) |>
    as.data.frame()
)

# Colour = metric (same as script 06). Okabe-Ito blue / vermillion are
# distinguishable with red-green colour blindness; shapes differ too so the
# plot also reads in greyscale.
supp_metric_colors <- c(
  "Sensitivity" = "#0072B2", # Okabe-Ito blue
  "Specificity" = "#D55E00" # Okabe-Ito vermillion
)
supp_metric_shapes <- c("Sensitivity" = 15, "Specificity" = 16) # square, circle

supp_theme_panel_a <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(
    text = element_text(family = "serif"),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(
      colour = "grey85",
      linetype = "dashed",
      linewidth = 0.35
    ),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.4),
    axis.text = element_text(family = "serif", size = 8, color = "black"),
    axis.title = element_text(family = "serif", size = 9, color = "black"),
    # Plain header (no coloured banner) above the panel, as in script 06
    strip.background = element_blank(),
    strip.text = element_markdown(
      family = "serif",
      face = "bold",
      colour = "black",
      size = 9.5
    ),
    legend.position = "none",
    plot.title = element_text(
      family = "serif",
      size = 10,
      face = "bold",
      hjust = 0.5
    )
  )

# Shared y axis for sensitivity and specificity: full 0-100% scale (no
# truncation), same as script 06
supp_y_axis <- list(
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = expansion(mult = c(0, 0.02))
  ),
  coord_cartesian(ylim = c(0, 100))
)

# Sensitivity and specificity in ONE plot (same style as pq in script 06)
supp_dodge <- position_dodge(width = 0.45)

supp_pq <- ggplot(
  supp_accuracy,
  aes(x = Measurement, y = estimate, colour = metric, shape = metric)
) +
  geom_errorbar(
    aes(ymin = CI_Lower, ymax = CI_Upper),
    width = 0.15,
    linewidth = 0.5,
    position = supp_dodge
  ) +
  geom_point(size = 1.6, position = supp_dodge) +
  facet_wrap(
    ~Definition,
    labeller = as_labeller(c(`ACC/AHA` = "ACC/AHA Diagnostic criteria"))
  ) +
  labs(
    title = "Prognostic Sensitivity and Specificity",
    x = "Measurement Method",
    y = "Estimate (%)",
    colour = NULL,
    shape = NULL
  ) +
  scale_colour_manual(values = supp_metric_colors) +
  scale_shape_manual(values = supp_metric_shapes) +
  supp_y_axis +
  supp_theme_panel_a +
  theme(
    # Legend inside the empty lower part of the panel
    legend.position = "inside",
    legend.position.inside = c(0.5, 0.12),
    legend.direction = "horizontal",
    legend.background = element_rect(
      fill = "white",
      colour = "grey70",
      linewidth = 0.3
    ),
    legend.text = element_text(family = "serif", size = 8),
    legend.key.size = unit(0.35, "cm"),
    legend.margin = margin(2, 5, 2, 5)
  )

# =============================================================================
# Panels B1 / B2: cumulative mortality by ACC/AHA and ESC category
# =============================================================================

# Same red-green colour-blind-safe palette as 05_rates_nelson_aalen.r
supp_colours <- c(
  "Normal" = "#0072B2", # Blue (Okabe-Ito)
  "Elevated BP" = "#E69F00", # Amber (Okabe-Ito orange)
  "Hypertension" = "#B2182B" # Deep red
)

supp_covariates <- "age + sex + bmi + on_med_htn + current_smoke + a1c_imp + sod_pot_imp"

# One cumulative-mortality panel (curve + risk table) with the pooled aHR for
# Hypertension vs Normal, in the same style as 05_rates_nelson_aalen.r
supp_cum_mortality_panel <- function(bp_cat, guideline, measure_label) {
  plot_data <- updated_combined_data
  plot_data[[bp_cat]] <- droplevels(plot_data[[bp_cat]])
  strata_levels <- levels(plot_data[[bp_cat]])

  # Unadjusted curves (observed data). do.call() stores the actual formula in
  # the fit's call; ggsurvplot() re-evaluates that call outside this function.
  fit <- do.call(
    survfit,
    list(
      formula = as.formula(paste(
        "Surv(time_to_event, mortality_event) ~",
        bp_cat
      )),
      data = plot_data
    )
  )

  # Adjusted Cox model, pooled over the 20 imputed datasets
  cox_fit <- cox_mi(
    as.formula(paste(
      "Surv(time_to_event, mortality_event) ~",
      bp_cat,
      "+",
      supp_covariates
    )),
    data = plot_data
  )
  htn_row <- generics::tidy(cox_fit, conf.int = TRUE, exponentiate = TRUE) |>
    filter(term == paste0(bp_cat, "Hypertension"))

  p_str <- ifelse(
    htn_row$p.value < 0.001,
    "p<0.001",
    sprintf("p=%.2f", htn_row$p.value)
  )
  hr_label <- sprintf(
    "aHR %.2f [95%% CI %.2f - %.2f] %s",
    htn_row$estimate,
    htn_row$conf.low,
    htn_row$conf.high,
    p_str
  )
  message(guideline, " - ", measure_label, ": ", hr_label)

  p <- ggsurvplot(
    fit,
    data = plot_data,
    fun = "event",
    surv.scale = "percent",
    # Panel titled by measurement only; the guideline is the row header
    title = measure_label,
    xlab = "Time (years)",
    ylab = "Cumulative Mortality (%)",
    ylim = c(0, 0.2),
    legend.title = "",
    legend.labs = strata_levels,
    risk.table = TRUE,
    risk.table.y.text.col = FALSE,
    fontsize = 2.8,
    tables.height = 0.25,
    tables.theme = theme_cleantable(),
    ggtheme = theme_survminer(base_size = 9, base_family = "serif"),
    palette = unname(supp_colours[strata_levels]),
    xscale = 365.25,
    break.x.by = 365.25 * 2,
    font.family = "serif",
    # Explicit font sizes: ggsurvplot's defaults are too large for a
    # 3.75-inch-wide panel
    font.x = 9,
    font.y = 9,
    font.tickslab = 8
  )

  p$plot <- p$plot +
    scale_y_continuous(
      labels = function(x) format(x * 100, scientific = FALSE, trim = TRUE),
      limits = c(0, 0.2)
    ) +
    annotate(
      "text",
      x = 365.25 * 0.5,
      y = 0.19,
      label = hr_label,
      hjust = 0,
      size = 3.0,
      family = "serif",
      fontface = "bold"
    ) +
    theme(
      text = element_text(family = "serif"),
      plot.title = element_text(size = 10, face = "bold"),
      legend.text = element_text(size = 8),
      legend.key.size = unit(0.4, "cm"),
      plot.margin = margin(5, 5, 2, 12)
    )

  p$table <- p$table +
    theme(
      legend.position = "none",
      text = element_text(family = "serif", size = 8),
      axis.text.y = element_text(size = 8),
      plot.title = element_text(size = 8)
    )

  arrangeGrob(p$plot, p$table, ncol = 1, heights = c(3, 1.2))
}

# One row per guideline: a single header over the Clinic | Ambulatory panels
supp_guideline_row <- function(header, clinic_panel, amb_panel) {
  wrap_elements(
    full = arrangeGrob(
      clinic_panel,
      amb_panel,
      ncol = 2,
      top = grid::textGrob(
        header,
        gp = grid::gpar(fontfamily = "serif", fontsize = 11, fontface = "bold")
      )
    )
  )
}

supp_acc_row <- supp_guideline_row(
  "ACC/AHA Diagnostic criteria",
  supp_cum_mortality_panel("acc_clinic_cat", "ACC/AHA", "Clinic BP"),
  supp_cum_mortality_panel("acc_amb_cat", "ACC/AHA", "Ambulatory BP")
)
supp_esc_row <- supp_guideline_row(
  "ESC Diagnostic criteria",
  supp_cum_mortality_panel("esc_clinic_cat", "ESC", "Clinic BP"),
  supp_cum_mortality_panel("esc_amb_cat", "ESC", "Ambulatory BP")
)

# =============================================================================
# Combine: A (top), B1 (middle), B2 (bottom)
# =============================================================================

supp_figure <- supp_pq /
  supp_acc_row /
  supp_esc_row +
  plot_layout(heights = c(0.8, 1.1, 1.1)) +
  plot_annotation(tag_levels = list(c("A", "B1", "B2"))) &
  theme(plot.tag = element_text(family = "serif", size = 11, face = "bold"))

# PLOS: TIFF, 300 dpi, LZW, max 7.5 x 8.75 in
ggsave(
  filename = "supp_acc_esc_sensitivity_cumulative_mortality.tiff",
  plot = supp_figure,
  path = "results/figures",
  device = "tiff",
  width = 7.5,
  height = 8.75,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)
