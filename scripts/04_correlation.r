library(dplyr)
library(ggplot2)
library(ggtext)
library(ggcorrplot)
library(patchwork)

# 1. Generate Correlation Matrix
correlation_result <- as.data.frame(
  round(
    cor(
      updated_combined_data[, c(
        "spot_bp_sys",
        "idaco_sbpbr_avg",
        "idaco_day_sbpbr",
        "idaco_night_sbpbr",
        "spot_bp_dys",
        "idaco_dia_avg",
        "idaco_day_dia",
        "idaco_night_dia"
      )],
      use = "complete.obs"
    ),
    2
  )
)

custom_labels <- list(
  spot_bp_sys = "Clinic SBP",
  spot_bp_dys = "Clinic DBP",
  idaco_day_sbpbr = "Daytime SBP",
  idaco_day_dia = "Daytime DBP",
  idaco_night_sbpbr = "Nighttime SBP",
  idaco_night_dia = "Nighttime DBP",
  idaco_sbpbr_avg = "24h SBP",
  idaco_dia_avg = "24h DBP"
)

# 2. Plot with PLOS formatting
corr_plot <- ggcorrplot(
  correlation_result,
  type = "upper",
  lab = TRUE,
  lab_size = 3,
  outline.color = "black",
  ggtheme = theme_minimal(base_family = "serif")
) +
  scale_fill_gradient2(
    low = "#00AFBB",
    high = "#FC4E07",
    mid = "white",
    midpoint = 0.5,
    limit = c(0, 1),
    space = "Lab",
    name = "Pearson r"
  ) +
  scale_x_discrete(labels = custom_labels) +
  scale_y_discrete(labels = custom_labels) +
  labs(
    title = "Correlation of Blood Pressure Indices"
  ) +
  theme(
    text = element_text(family = "serif"),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    axis.text.x = element_text(
      family = "serif",
      color = "black",
      size = 9,
      angle = 45,
      hjust = 1
    ),
    axis.text.y = element_text(family = "serif", color = "black", size = 9),
    plot.title = element_text(
      family = "serif",
      face = "bold",
      size = 12,
      hjust = 0.5,
      vjust = 2
    ),
    legend.text = element_text(family = "serif", size = 8),
    legend.title = element_text(family = "serif", size = 9, face = "bold"),
    legend.key.size = unit(0.5, "cm"),
    plot.margin = margin(1, 1, 1, 1, "cm")
  )

# 3. Save as PLOS TIFF
ggsave(
  filename = "Correlation_Matrix_plos.tiff",
  plot = corr_plot,
  path = "results/figures",
  device = "tiff",
  height = 6.5,
  width = 6.5,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

################################
# -- Compare correlation after residualisation
###############################
# 1. Define common theme
common_theme <- theme_minimal(base_size = 9, base_family = "serif") +
  theme(
    text = element_text(family = "serif", color = "black"),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    panel.grid.major = element_line(colour = "grey85", linewidth = 0.3),
    panel.grid.minor = element_line(
      colour = "grey90",
      linewidth = 0.2,
      linetype = "dotted"
    ),
    axis.line = element_line(colour = "black", linewidth = 0.4),
    axis.text = element_text(colour = "black", size = 8),
    axis.title = element_text(colour = "black", size = 9),
    plot.title = element_text(
      face = "bold",
      colour = "black",
      size = 9,
      hjust = 0.5
    ),
    plot.caption = element_text(
      colour = "black",
      size = 7,
      hjust = 1,
      face = "italic"
    ),
    axis.title.x = element_text(margin = margin(t = 5)),
    axis.title.y = element_text(margin = margin(r = 5)),
    plot.margin = margin(0.2, 0.2, 0.2, 0.2, "cm")
  )

# 2. Define the pairs (No changes here)
var_pairs <- list(
  list(
    y_var = "idaco_sbpbr_avg",
    res_var = "idaco_sbpbr_avg_res1",
    title = "Clinic vs 24h SBP",
    y_label = "24h SBP (mmHg)",
    res_title = "Residuals of 24h SBP on Clinic SBP",
    res_y_label = "Residuals of 24h SBP"
  ),
  list(
    y_var = "idaco_day_sbpbr",
    res_var = "idaco_day_sbpbr_res1",
    title = "Clinic vs Daytime SBP",
    y_label = "Daytime SBP (mmHg)",
    res_title = "Residuals of Daytime SBP on Clinic SBP",
    res_y_label = "Residuals of Daytime SBP"
  ),
  list(
    y_var = "idaco_night_sbpbr",
    res_var = "idaco_night_sbpbr_res1",
    title = "Clinic vs Nighttime SBP",
    y_label = "Nighttime SBP (mmHg)",
    res_title = "Residuals of Nighttime SBP on Clinic SBP",
    res_y_label = "Residuals of Nighttime SBP"
  )
)

# 3. Build the plots
plot_list <- list()

for (i in seq_along(var_pairs)) {
  y_var <- var_pairs[[i]]$y_var
  res_var <- var_pairs[[i]]$res_var
  title <- var_pairs[[i]]$title
  y_label <- var_pairs[[i]]$y_label
  res_title <- var_pairs[[i]]$res_title
  res_y_label <- var_pairs[[i]]$res_y_label

  # Main scatter plot (Raw Correlation)
  cor_coefs <- cor.test(
    updated_combined_data$spot_bp_sys,
    updated_combined_data[[y_var]],
    method = "pearson"
  )

  p <- updated_combined_data |>
    ggplot(aes(x = spot_bp_sys, y = .data[[y_var]])) +
    geom_point(colour = "#1c5c8f", size = 0.6, alpha = 0.5) + # Scaled down for 7.5"
    geom_smooth(method = "lm", color = "#d70505", linewidth = 0.7) +
    labs(
      title = title,
      caption = paste0(
        "r = ",
        sprintf("%.2f", cor_coefs$estimate),
        ", p = ",
        format.pval(cor_coefs$p.value, eps = 0.001)
      ),
      x = "Clinic SBP (mmHg)",
      y = y_label
    ) +
    common_theme

  # Residual scatter plot
  cor_coefs_res <- cor.test(
    updated_combined_data$spot_bp_sys,
    updated_combined_data[[res_var]],
    method = "pearson"
  )

  q <- updated_combined_data |>
    ggplot(aes(x = spot_bp_sys, y = .data[[res_var]])) +
    geom_point(colour = "#1c5c8f", size = 0.6, alpha = 0.5) +
    geom_smooth(method = "lm", color = "#d70505", linewidth = 0.7) +
    labs(
      title = res_title,
      caption = paste0(
        "r = ",
        sprintf("%.2f", cor_coefs_res$estimate),
        ", p = ",
        format.pval(cor_coefs_res$p.value, eps = 0.001)
      ),
      x = "Clinic SBP (mmHg)",
      y = res_y_label
    ) +
    common_theme

  plot_list[[paste0("p_", i)]] <- p
  plot_list[[paste0("q_", i)]] <- q
}

# 4. Combine with patchwork (tags A-F automatically)
combined_plot <- (plot_list$p_1 | plot_list$q_1) /
  (plot_list$p_2 | plot_list$q_2) /
  (plot_list$p_3 | plot_list$q_3) +
  plot_annotation(tag_levels = 'A') &
  theme(plot.tag = element_text(family = "serif", size = 11, face = "bold"))

# 5. Save as PLOS TIFF (Full page dimensions)
ggsave(
  filename = "Correlation_SBP_Plots_plos.tiff",
  plot = combined_plot,
  path = "results/figures",
  device = "tiff",
  width = 7.5,
  height = 8.75,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)
