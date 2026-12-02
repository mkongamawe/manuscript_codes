library(tidyverse)
library(gt)
library(survival)
library(survminer)
library(ggpubr)
library(patchwork)
library(ggplotify)
library(gridExtra)

library(mice)

# BP categories ----------------------------------------------------------
# ESH/ISH categories (esh_clinic_cat, esh_amb_cat) are defined in
# 01_residual_calc.r as factors with "Normal" as the reference level.
def <- "ESH/ISH"
categorized_data <- updated_combined_data

bp_categories <- list(
  esh_clinic_cat = "Clinic BP",
  esh_amb_cat = "Ambulatory BP"
)

# Multiply imputed data for the adjusted Cox models ----------------------
# The Nelson-Aalen curves are unadjusted and use observed data only.
# The aHR adjusts for a1c and sod_pot (multiply imputed, m = 20), so it is
# estimated in each imputed dataset and pooled with Rubin's rules.
imp_obj <- readRDS(file.path("data", "manuscript_imputations.rds"))

# Rows of the imputation object are in the same order as manuscript_data.csv
stopifnot(
  nrow(imp_obj$data) == nrow(categorized_data),
  identical(
    as.character(imp_obj$data$study_no),
    as.character(categorized_data$study_no)
  )
)

# Add follow-up time and BP categories (not imputed) to every imputed dataset;
# .id is the original row number, so values are matched by row.
imp_long <- complete(imp_obj, action = "long", include = TRUE)
imp_long <- bind_cols(
  imp_long,
  as.data.frame(categorized_data)[
    imp_long$.id,
    c("time_to_event", names(bp_categories))
  ]
)
imp_mids <- as.mids(imp_long)

# Initialize a list to store plots
plots <- list()

# Colour palette safe for red-green colour blindness (checked by simulating
# deuteranopia/protanopia with colorspace). Pure red #FF0000 is nearly
# indistinguishable from amber for deuteranopes; the deeper red #B2182B is not.
custom_colours <- c(
  "Normal" = "#0072B2", # Blue (Okabe-Ito)
  "Elevated BP" = "#E69F00", # Amber (Okabe-Ito orange)
  "Hypertension" = "#B2182B" # Deep red
)

# One shared header for the figure; each panel is titled by measurement only
figure_header <- "ESH/ISH Diagnostic criteria (PASCAR)"

for (bp_cat in names(bp_categories)) {
  # 1. Keep only the levels present (esh_amb_cat has no "Elevated BP");
  # "Normal" stays the reference level
  categorized_data[[bp_cat]] <- droplevels(categorized_data[[bp_cat]])
  strata_levels <- levels(categorized_data[[bp_cat]])

  # 2. Subset your master palette to *just* those names:
  this_palette <- unname(custom_colours[strata_levels])

  # 3. Fit unadjusted survival curve for plotting
  formula_str <- paste("Surv(time_to_event, mortality_event) ~", bp_cat)
  fit <- survfit(as.formula(formula_str), data = categorized_data)

  # 4. Adjusted Cox PH model for Hypertension vs Normal, fitted in each of
  # the 20 imputed datasets and pooled (a1c and sod_pot are the imputed values)
  cox_formula <- as.formula(paste(
    "Surv(time_to_event, mortality_event) ~",
    bp_cat,
    "+ age + sex + bmi + on_med_htn + current_smoke + a1c + sod_pot"
  ))
  cox_fit <- as.mira(lapply(
    seq_len(imp_mids$m),
    function(i) coxph(cox_formula, data = complete(imp_mids, i))
  ))
  # dfcom = Inf: large-sample (z-based) inference for Cox models
    cox_pooled <- summary(
      pool(cox_fit, dfcom = Inf),
      conf.int = TRUE,
      exponentiate = TRUE
    )

  # Extract metrics specifically for the "Hypertension" term
  htn_row <- cox_pooled[cox_pooled$term == paste0(bp_cat, "Hypertension"), ]
  hr <- htn_row$estimate
  ci_lo <- htn_row$`2.5 %`
  ci_hi <- htn_row$`97.5 %`
  pval <- htn_row$p.value

  # Format p-value and annotation text
  p_str <- ifelse(pval < 0.001, "p<0.001", sprintf("p=%.2f", pval))
  hr_label <- sprintf(
    "aHR %.2f [95%% CI %.2f - %.2f] %s",
    hr,
    ci_lo,
    ci_hi,
    p_str
  )

  # 5. Generate the survival plot
  p <- ggsurvplot(
    fit,
    data = categorized_data,
    fun = "event",
    surv.scale = "percent",
    title = bp_categories[[bp_cat]],
    xlab = "Time (years)",
    ylab = "Cumulative Mortality (%)",
    ylim = c(0, 0.2),
    legend.title = "",
    legend.labs = strata_levels,
    risk.table = TRUE,
    risk.table.y.text.col = FALSE,
    fontsize = 3,
    tables.height = 0.22,
    tables.theme = theme_cleantable(),
    ggtheme = theme_survminer(
      base_size = 9,
      base_family = "serif"
    ),
    palette = this_palette,
    xscale = 365.25,
    break.x.by = 365.25 * 2,
    font.family = "serif"
  )

  # 6. Customize y-axis and add the aHR text annotation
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
      size = 3.2,
      family = "serif",
      fontface = "bold"
    ) +
    theme(
      text = element_text(family = "serif"),
      plot.title = element_text(size = 10, face = "bold"),
      legend.text = element_text(size = 8),
      legend.key.size = unit(0.4, "cm")
    )

  p$table <- p$table +
    theme(
      legend.position = "none",
      text = element_text(family = "serif", size = 8),
      axis.text.y = element_text(size = 8) # Strata names on left of risk table
    )

  # Combine plot and risk table into a single plot
  combined <- arrangeGrob(
    p$plot,
    p$table,
    ncol = 1,
    heights = c(3, 1)
  )

  # Store combined grob in the list
  plots[[paste(def, bp_cat, sep = "_")]] <- combined
}

# Arrange all plots in a grid
n_plots <- length(plots)
n_cols <- 2
n_rows <- 1
combined_plot <- wrap_plots(plots, ncol = n_cols, nrow = n_rows) +
  plot_annotation(
    title = figure_header,
    theme = theme(
      plot.title = element_text(
        family = "serif",
        size = 11,
        face = "bold",
        hjust = 0.5
      )
    )
  )

# Save the combined plot as a PNG
ggsave(
  filename = "combined_nelson_aalen_main_plos.tiff",
  plot = combined_plot,
  path = "results/figures",
  device = "tiff",
  width = 7.5, # PLOS max width is 7.5 inches
  height = 5.0,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)
