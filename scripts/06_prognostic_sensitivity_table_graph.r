# prognostic accuracy tables and figures
#################test##########################
library(tidyverse)
library(flextable)
library(officer)
library(ggtext)
library(patchwork)
library(grid)
library(ggbreak)

# Results without KILIFI and JHS
# Define thresholds
bp_thresholds <- list(
    `ESH/ISH` = list(
        Clinic = c(140, 90),
        `24hr` = c(130, 80),
        Daytime = c(135, 85),
        Nighttime = c(120, 70)
    )
)

# Map measurement types to variable names
bp_vars <- list(
    Clinic = c("spot_bp_sys", "spot_bp_dys"),
    `24hr` = c("idaco_sbpbr_avg", "idaco_dia_avg"),
    Daytime = c("idaco_day_sbpbr", "idaco_day_dia"),
    Nighttime = c("idaco_night_sbpbr", "idaco_night_dia")
)

# Function to calculate and format sensitivity, specificity, PPV, and NPV
get_sens_spec <- function(data, sys_var, dia_var, sys_cut, dia_cut) {
    test_pos <- data[[sys_var]] >= sys_cut | data[[dia_var]] >= dia_cut
    true_pos <- data$vital_status == "died"

    pred <- ifelse(test_pos, 1, 0)
    actual <- ifelse(true_pos, 1, 0)

    TP <- sum(pred == 1 & actual == 1, na.rm = TRUE)
    FP <- sum(pred == 1 & actual == 0, na.rm = TRUE)
    TN <- sum(pred == 0 & actual == 0, na.rm = TRUE)
    FN <- sum(pred == 0 & actual == 1, na.rm = TRUE)

    # Sensitivity
    sens <- TP / (TP + FN)
    sens_ci <- binom.test(TP, TP + FN)$conf.int
    sens_fmt <- sprintf(
        "%d(%d, %d)",
        round(100 * sens),
        round(100 * sens_ci[1]),
        round(100 * sens_ci[2])
    )

    # Specificity
    spec <- TN / (TN + FP)
    spec_ci <- binom.test(TN, TN + FP)$conf.int
    spec_fmt <- sprintf(
        "%d(%d, %d)",
        round(100 * spec),
        round(100 * spec_ci[1]),
        round(100 * spec_ci[2])
    )

    # Positive Predictive Value (PPV)
    ppv <- TP / (TP + FP)
    ppv_ci <- binom.test(TP, TP + FP)$conf.int
    ppv_fmt <- sprintf(
        "%d(%d, %d)",
        round(100 * ppv),
        round(100 * ppv_ci[1]),
        round(100 * ppv_ci[2])
    )

    # Negative Predictive Value (NPV)
    npv <- TN / (TN + FN)
    npv_ci <- binom.test(TN, TN + FN)$conf.int
    npv_fmt <- sprintf(
        "%d(%d, %d)",
        round(100 * npv),
        round(100 * npv_ci[1]),
        round(100 * npv_ci[2])
    )

    return(list(
        sens = sens_fmt,
        spec = spec_fmt,
        ppv = ppv_fmt,
        npv = npv_fmt
    ))
}

# Initialize output tables
sensitivity_tbl <- tibble()
specificity_tbl <- tibble()
ppv_tbl <- tibble()
npv_tbl <- tibble()

# Loop over definitions and measurement types
for (def in names(bp_thresholds)) {
    sens_row <- list(Definition = def)
    spec_row <- list(Definition = def)
    ppv_row <- list(Definition = def)
    npv_row <- list(Definition = def)

    for (type in names(bp_vars)) {
        vars <- bp_vars[[type]]
        cuts <- bp_thresholds[[def]][[type]]

        result <- get_sens_spec(
            updated_combined_data,
            vars[1],
            vars[2],
            cuts[1],
            cuts[2]
        )

        sens_row[[type]] <- result$sens
        spec_row[[type]] <- result$spec
        ppv_row[[type]] <- result$ppv
        npv_row[[type]] <- result$npv
    }

    sensitivity_tbl <- bind_rows(sensitivity_tbl, sens_row)
    specificity_tbl <- bind_rows(specificity_tbl, spec_row)
    ppv_tbl <- bind_rows(ppv_tbl, ppv_row)
    npv_tbl <- bind_rows(npv_tbl, npv_row)
}

# Function to build flextable with spacer columns
make_section_table <- function(df, title) {
    # Add spacer columns
    df$spA <- ""
    df$sp0 <- ""
    df$sp1 <- ""
    df$sp2 <- ""
    df$sp3 <- ""

    # Reorder columns
    df <- df[, c(
        "Definition",
        "spA",
        "24hr",
        "sp0",
        "Nighttime",
        "sp1",
        "Daytime",
        "sp2",
        "Clinic",
        "sp3"
    )]

    # Create flextable
    ft <- flextable(df) |>
        set_header_labels(
            Definition = "HTN Definition",
            `24hr` = "24hr",
            Nighttime = "Nighttime",
            Daytime = "Daytime",
            Clinic = "Clinic",
            spA = "",
            sp0 = "",
            sp1 = "",
            sp2 = "",
            sp3 = "" # spacer columns have no labels
        ) |>
        add_header_row(values = title, colwidths = 10) |>
        merge_h(part = "header") |>
        align(align = "center", part = "all") |>
        width(j = c("spA", "sp0", "sp1", "sp2", "sp3"), width = 0.03) |>

        # Remove all borders first
        border_remove() |>

        # Add border under the title row and header row
        hline(i = 1, border = fp_border(width = 1), part = "header") |>
        hline(i = 2, border = fp_border(width = 1), part = "header") |>

        # Add bottom border to last row in body
        hline_bottom(border = fp_border(width = 1), part = "body") |>

        # FIX: Use flextable::surround() instead of border() to avoid ggpubr conflict
        flextable::surround(
            j = c("spA", "sp0", "sp1", "sp2", "sp3"),
            border = fp_border(color = "white"),
            part = "all"
        ) |>

        # Add bottom border to spacer columns on the first row of the header
        hline(
            i = 1,
            j = c("spA", "sp0", "sp1", "sp2", "sp3"),
            border = fp_border(width = 1),
            part = "header"
        ) |>

        # Add bottom border to spacer columns on the last row of the body
        hline(
            i = nrow(df),
            j = c("spA", "sp0", "sp1", "sp2", "sp3"),
            border = fp_border(width = 1),
            part = "body"
        ) |>

        autofit()

    return(ft)
}

# Create flextables for all 4 metrics
ft_sens <- make_section_table(sensitivity_tbl, "Prognostic Sensitivity")
ft_spec <- make_section_table(specificity_tbl, "Prognostic Specificity")
ft_ppv <- make_section_table(ppv_tbl, "Positive Predictive Value (PPV)")
ft_npv <- make_section_table(npv_tbl, "Negative Predictive Value (NPV)")

# Export all 4 tables into the SAME Word document
doc <- read_docx() |>
    body_add_flextable(ft_sens) |>
    body_add_par("", style = "Normal") |>
    body_add_flextable(ft_spec) |>
    body_add_par("", style = "Normal") |>
    body_add_flextable(ft_ppv) |>
    body_add_par("", style = "Normal") |>
    body_add_flextable(ft_npv)

print(doc, target = "results/tables/prognostic_accuracy_tables.docx")


###################################################################
##### PART 1: Generate plot for Sensitivity and Specificity (comb)
###################################################################

custom_colors <- c(
    "24hr" = "#0072B2",
    "Nighttime" = "#e31a1c",
    "Daytime" = "#33a02c",
    "Clinic" = "#ff7f00"
)

# Reshape the sensitivity table to long format by definition
sensitivity_long <- sensitivity_tbl |>
    pivot_longer(
        cols = -Definition,
        names_to = "Measurement",
        values_to = "Sensitivity_CI"
    ) |>
    mutate(
        Sensitivity = as.numeric(str_extract(Sensitivity_CI, "^[0-9]+")),
        CI_Lower = as.numeric(str_extract(Sensitivity_CI, "(?<=\\().+?(?=,)")),
        CI_Upper = as.numeric(str_extract(Sensitivity_CI, "(?<=, ).+?(?=\\))")),
        Measurement = factor(
            Measurement,
            levels = c("24hr", "Nighttime", "Daytime", "Clinic")
        ),
        Definition = factor(
            Definition,
            levels = c("ESH/ISH", "ACC/AHA")
        )
    )

# A custom theme for the plot in the journal
theme_plos_panel_a <- theme_minimal(base_size = 9, base_family = "serif") +
    theme(
        text = element_text(family = "serif"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(
            color = "black",
            fill = NA,
            linewidth = 0.5
        ),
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
        # Plain header (no coloured banner) above the panel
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
            hjust = 0.5,
            vjust = 0.5
        )
    )

# Shared y axis for the sensitivity and specificity plots --------------------
# Full 0-100% scale (no truncation), as requested by the reviewer
shared_y_axis <- list(
    scale_y_continuous(
        breaks = seq(0, 100, by = 20),
        expand = expansion(mult = c(0, 0.02))
    ),
    coord_cartesian(ylim = c(0, 100))
)

# Sensitivity and specificity in ONE plot ------------------------------------
# Colour = metric. Okabe-Ito blue / vermillion are distinguishable with
# red-green colour blindness; shapes differ too so the plot also reads in
# greyscale. Clinic BP is shown first, then the ambulatory measurements.
measurement_order <- c("Clinic", "24hr", "Nighttime", "Daytime")

metric_colors <- c(
    "Sensitivity" = "#0072B2", # Okabe-Ito blue
    "Specificity" = "#D55E00" # Okabe-Ito vermillion
)
metric_shapes <- c("Sensitivity" = 15, "Specificity" = 16) # square, circle

sens_spec_long <- bind_rows(
    Sensitivity = sensitivity_tbl,
    Specificity = specificity_tbl,
    .id = "Metric"
) |>
    pivot_longer(
        cols = -c(Metric, Definition),
        names_to = "Measurement",
        values_to = "CI"
    ) |>
    mutate(
        Estimate = as.numeric(str_extract(CI, "^[0-9]+")),
        CI_Lower = as.numeric(str_extract(CI, "(?<=\\().+?(?=,)")),
        CI_Upper = as.numeric(str_extract(CI, "(?<=, ).+?(?=\\))")),
        Metric = factor(Metric, levels = names(metric_colors)),
        Measurement = factor(as.character(Measurement), levels = measurement_order)
    )

dodge <- position_dodge(width = 0.45)

# Prognostic sensitivity and specificity plot (pq), reused in 08_bp_kernel_density.r
pq <- ggplot(
    sens_spec_long,
    aes(
        x = Measurement,
        y = Estimate,
        colour = Metric,
        shape = Metric
    )
) +
    geom_errorbar(
        aes(ymin = CI_Lower, ymax = CI_Upper),
        width = 0.15,
        linewidth = 0.5,
        position = dodge
    ) +
    geom_point(size = 1.6, position = dodge) +
    # Header label only; "ESH/ISH" stays the value used in the Word tables
    facet_wrap(
        ~Definition,
        labeller = as_labeller(c(
            `ESH/ISH` = "ESH/ISH Diagnostic criteria (PASCAR)"
        ))
    ) +
    labs(
        title = "Prognostic Sensitivity and Specificity",
        x = "Measurement Method",
        y = "Estimate (%)",
        colour = NULL,
        shape = NULL
    ) +
    scale_colour_manual(values = metric_colors) +
    scale_shape_manual(values = metric_shapes) +
    shared_y_axis +
    theme_plos_panel_a +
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

ggsave(
    filename = "prognostic_sensitivity_plot_main_plos.png",
    plot = pq,
    height = 3.5,
    width = 7.5,
    dpi = 300,
    path = "results/figures"
)

###################################################################
##### PART 2: Generate separate plot for PPV and NPV (comb_pv)
###################################################################

# Reshape the PPV table to long format by definition
ppv_long <- ppv_tbl |>
    pivot_longer(
        cols = -Definition,
        names_to = "Measurement",
        values_to = "PPV_CI"
    ) |>
    mutate(
        PPV = as.numeric(str_extract(PPV_CI, "^[0-9]+")),
        CI_Lower = as.numeric(str_extract(PPV_CI, "(?<=\\().+?(?=,)")),
        CI_Upper = as.numeric(str_extract(PPV_CI, "(?<=, ).+?(?=\\))")),
        Measurement = factor(
            Measurement,
            levels = c("24hr", "Nighttime", "Daytime", "Clinic")
        ),
        Definition = factor(
            Definition,
            levels = c("ESH/ISH", "ACC/AHA")
        )
    )

r <- ggplot(
    ppv_long,
    aes(x = Measurement, y = PPV, color = Measurement)
) +
    geom_point(size = 3, shape = 15) +
    geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.1) +
    facet_wrap(~Definition, ncol = 2) +
    labs(
        title = "Positive Predictive Value by Measurement Method",
        x = "Measurement Method",
        y = "Positive Predictive Value (%)"
    ) +
    scale_colour_manual(values = custom_colors) +
    theme_minimal(base_size = 13) +
    theme(
        plot.background = element_rect(fill = "white"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(colour = "white", linewidth = 0.4),
        panel.grid.minor = element_blank(),
        axis.line = element_line(color = "black"),
        strip.background = element_rect(fill = "oldlace"),
        strip.text = element_markdown(
            face = "bold",
            colour = "black",
            size = 15
        ),
        legend.position = "none",
        plot.title = element_text(hjust = 0.5, vjust = 0.5)
    )

# Reshape the NPV table to long format by definition
npv_long <- npv_tbl |>
    pivot_longer(
        cols = -Definition,
        names_to = "Measurement",
        values_to = "NPV_CI"
    ) |>
    mutate(
        NPV = as.numeric(str_extract(NPV_CI, "^[0-9]+")),
        CI_Lower = as.numeric(str_extract(NPV_CI, "(?<=\\().+?(?=,)")),
        CI_Upper = as.numeric(str_extract(NPV_CI, "(?<=, ).+?(?=\\))")),
        Measurement = factor(
            Measurement,
            levels = c("24hr", "Nighttime", "Daytime", "Clinic")
        ),
        Definition = factor(
            Definition,
            levels = c("ESH/ISH", "ACC/AHA")
        )
    )

s <- ggplot(
    npv_long,
    aes(x = Measurement, y = NPV, color = Measurement)
) +
    geom_point(size = 3, shape = 15) +
    geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.1) +
    facet_wrap(~Definition, ncol = 2) +
    labs(
        title = "Negative Predictive Value by Measurement Method",
        x = "Measurement Method",
        y = "Negative Predictive Value (%)"
    ) +
    scale_colour_manual(values = custom_colors) +
    theme_minimal(base_size = 13) +
    theme(
        plot.background = element_rect(fill = "white"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(colour = "white", linewidth = 0.4),
        panel.grid.minor = element_blank(),
        axis.line = element_line(color = "black"),
        strip.background = element_rect(fill = "oldlace"),
        strip.text = element_markdown(
            face = "bold",
            colour = "black",
            size = 15
        ),
        legend.position = "none",
        plot.title = element_text(hjust = 0.5, vjust = 0.5)
    )

# Combine PPV and NPV into a separate Plot 2
comb_pv <- wrap_plots(r, s, ncol = 2) +
    plot_layout(guides = "collect")

ggsave(
    filename = "prognostic_ppv_npv_plot_main_plos.png",
    plot = comb_pv,
    height = 8,
    width = 20,
    path = "results/figures"
)
