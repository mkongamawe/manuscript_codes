library(tidyverse)
library(survival)
library(gt)

# Define the confounders
confounders <- "age + sex + bmi + on_med_htn + current_smoke + a1c_imp + sod_pot_imp"

# Function to calculate bootstrapped informativeness
get_bootstrapped_informativeness <- function(
  data,
  measures,
  reference_measure,
  outcome_surv,
  n_boot = 1000
) {
  # 1. Calculate the point estimates on the original dataset
  point_results <- list()
  for (measure in measures) {
    formula <- as.formula(paste(outcome_surv, "~", measure, "+", confounders))
    model <- coxph(formula, data = data)
    point_results[[measure]] <- (summary(model)$coefficients[measure, "z"])^2
  }

  ref_chi2_point <- point_results[[reference_measure]]

  # Initialize a matrix to store bootstrap results
  boot_ratios <- matrix(NA, nrow = n_boot, ncol = length(measures))
  colnames(boot_ratios) <- measures

  # 2. Run the Bootstrap Loop
  set.seed(123) # For reproducibility
  for (i in 1:n_boot) {
    # Sample with replacement
    boot_data <- data[sample(nrow(data), replace = TRUE), ]

    # Temporarily store chi2 for this iteration
    iter_chi2 <- list()

    for (measure in measures) {
      formula <- as.formula(paste(outcome_surv, "~", measure, "+", confounders))

      # tryCatch prevents the loop from crashing if a specific bootstrap sample fails to converge
      iter_chi2[[measure]] <- tryCatch(
        {
          model <- coxph(formula, data = boot_data)
          (summary(model)$coefficients[measure, "z"])^2
        },
        error = function(e) NA
      )
    }

    # Calculate ratios if the reference measure successfully converged
    if (
      !is.na(iter_chi2[[reference_measure]]) &&
        iter_chi2[[reference_measure]] > 0
    ) {
      for (measure in measures) {
        if (!is.na(iter_chi2[[measure]])) {
          boot_ratios[i, measure] <- (iter_chi2[[measure]] /
            iter_chi2[[reference_measure]]) *
            100
        }
      }
    }
  }

  # 3. Compile the final table with point estimates and 95% CIs
  final_res <- data.frame(
    measure = measures,
    chi2_stat = round(unlist(point_results), 1),
    info_point = round((unlist(point_results) / ref_chi2_point) * 100)
  )

  # Calculate 2.5% and 97.5% quantiles (ignoring NAs from failed convergence)
  ci_lower <- apply(boot_ratios, 2, function(x) {
    round(quantile(x, 0.025, na.rm = TRUE))
  })
  ci_upper <- apply(boot_ratios, 2, function(x) {
    round(quantile(x, 0.975, na.rm = TRUE))
  })

  final_res$informativeness <- sprintf(
    "%d%% (%d-%d%%)",
    final_res$info_point,
    ci_lower,
    ci_upper
  )

  # Clean up reference row display (Optional: just show "100% (Reference)")
  final_res$informativeness[
    final_res$measure == reference_measure
  ] <- "100% (Reference)"

  return(final_res[, c("measure", "chi2_stat", "informativeness")])
}

# ==============================================================================
# Apply the function to all 4 quadrants of the analysis
# ==============================================================================

measures_sys <- c(
  "idaco_night_sbpbr",
  "idaco_day_sbpbr",
  "idaco_sbpbr_avg",
  "spot_bp_sys"
)
measures_dia <- c(
  "idaco_night_dia",
  "idaco_day_dia",
  "idaco_dia_avg",
  "spot_bp_dys"
)

# 1. All-Cause Mortality - Systolic
informative1_sys <- get_bootstrapped_informativeness(
  data = updated_combined_data,
  measures = measures_sys,
  reference_measure = "spot_bp_sys",
  outcome_surv = "Surv(time_to_event, mortality_event)",
  n_boot = 1000
)

# 2. All-Cause Mortality - Diastolic
informative1_dys <- get_bootstrapped_informativeness(
  data = updated_combined_data,
  measures = measures_dia,
  reference_measure = "spot_bp_dys",
  outcome_surv = "Surv(time_to_event, mortality_event)",
  n_boot = 1000
)

# 3. Cardiovascular Events - Systolic
informative2_sys <- get_bootstrapped_informativeness(
  data = updated_combined_data,
  measures = measures_sys,
  reference_measure = "spot_bp_sys",
  outcome_surv = "Surv(time_to_all_cardio, all_cardio_event)",
  n_boot = 1000
)

# 4. Cardiovascular Events - Diastolic
informative2_dys <- get_bootstrapped_informativeness(
  data = updated_combined_data,
  measures = measures_dia,
  reference_measure = "spot_bp_dys",
  outcome_surv = "Surv(time_to_all_cardio, all_cardio_event)",
  n_boot = 1000
)

# ==============================================================================
informative1_sys <- informative1_sys |>
  rename(confounder_adjusted_chi2_statistic = chi2_stat)
informative2_sys <- informative2_sys |>
  rename(confounder_adjusted_chi2_statistic = chi2_stat)
informative1_dys <- informative1_dys |>
  rename(confounder_adjusted_chi2_statistic = chi2_stat)
informative2_dys <- informative2_dys |>
  rename(confounder_adjusted_chi2_statistic = chi2_stat)

# Now your full_join() and gt() blocks will run exactly as written!

################################
systolic_informativenes <- full_join(
  informative1_sys,
  informative2_sys,
  by = "measure"
)

systolic_informativenes |>
  gt() |>
  text_case_match(
    "idaco_night_sbpbr" ~ "Nighttime systolic",
    "idaco_day_sbpbr" ~ "Daytime systolic",
    "idaco_sbpbr_avg" ~ "24-h systolic",
    "spot_bp_sys" ~ "Clinic systolic"
  ) |>
  cols_label(
    measure = md(""),
    confounder_adjusted_chi2_statistic.x = md(
      "Confounder-adjusted _&chi;<sup>2</sup>_ statistic "
    ),
    informativeness.x = md("Informativeness "),
    confounder_adjusted_chi2_statistic.y = md(
      "Confounder-adjusted _&chi;<sup>2</sup>_ statistic"
    ),
    informativeness.y = md("Informativeness")
  ) |>
  tab_spanner(
    label = md("**All-cause Mortality**"),
    columns = c(confounder_adjusted_chi2_statistic.x, informativeness.x)
  ) |>
  tab_spanner(
    label = md("**Cardiovascular Events**"),
    columns = c(confounder_adjusted_chi2_statistic.y, informativeness.y)
  ) |>
  tab_footnote(
    footnote = "The model is adjusted for age, sex, BMI, smoking status, use of hypertension medication and Diabetes Status",
    locations = cells_column_labels(c(
      confounder_adjusted_chi2_statistic.x,
      confounder_adjusted_chi2_statistic.y
    ))
  ) |>
  tab_footnote(
    footnote = md(
      "Informativeness of the given measure(as indicated by the confounder-adjusted &chi;<sup>2</sup> statistic)
                 as a percentage of the informativeness of the clinic systolic blood pressure"
    ),
    locations = cells_column_labels(c(informativeness.x, informativeness.y))
  ) |>
  tab_caption(
    caption = md(
      "Relative informativeness of different systolic blood pressure indices for all-cause mortality and all cardiovascular events"
    )
  ) |>
  gt::gtsave(
    filename = "informativeness_systolic_a.docx",
    path = "results/tables"
  )

############################################################################
diastolic_informativeness <- full_join(
  informative1_dys,
  informative2_dys,
  by = "measure"
)

diastolic_informativeness |>

  gt() |>
  text_case_match(
    "idaco_night_dia" ~ "Nighttime diastolic",
    "idaco_day_dia" ~ "Daytime diastolic",
    "idaco_dia_avg" ~ "24-h diastolic",
    "spot_bp_dys" ~ "Clinic diastolic"
  ) |>
  cols_label(
    measure = md(""),
    confounder_adjusted_chi2_statistic.x = md(
      "Confounder-adjusted _&chi;<sup>2</sup>_ statistic "
    ),
    informativeness.x = md("Informativeness "),
    confounder_adjusted_chi2_statistic.y = md(
      "Confounder-adjusted _&chi;<sup>2</sup>_ statistic"
    ),
    informativeness.y = md("Informativeness")
  ) |>
  tab_spanner(
    label = md("**All-cause Mortality**"),
    columns = c(confounder_adjusted_chi2_statistic.x, informativeness.x)
  ) |>
  tab_spanner(
    label = md("**Cardiovascular Events**"),
    columns = c(confounder_adjusted_chi2_statistic.y, informativeness.y)
  ) |>
  tab_footnote(
    footnote = "The model is adjusted for age, sex, BMI, smoking status, use of hypertension medication and diabetes status",
    locations = cells_column_labels(c(
      confounder_adjusted_chi2_statistic.x,
      confounder_adjusted_chi2_statistic.y
    ))
  ) |>
  tab_footnote(
    footnote = md(
      "Informativeness of the given measure(as indicated by the confounder-adjusted &chi;<sup>2</sup> statistic)
                 as a percentage of the informativeness of the clinic systolic blood pressure"
    ),
    locations = cells_column_labels(c(informativeness.x, informativeness.y))
  ) |>
  tab_caption(
    caption = md(
      "Relative informativeness of different diastolic blood pressure indices for all-cause mortality and all cardiovascular events"
    )
  ) |>
  gt::gtsave(
    filename = "informativeness_diastolic_a.docx",
    path = "results/tables"
  )
