library(tidyverse)

#Calculating residuals for 24 hr BP components.
model1 <- lm(idaco_sbpbr_avg ~ spot_bp_sys, data = updated_combined_data)
model2 <- lm(idaco_day_sbpbr ~ spot_bp_sys, data = updated_combined_data)
model3 <- lm(idaco_night_sbpbr ~ spot_bp_sys, data = updated_combined_data)
model4 <- lm(spot_bp_sys ~ idaco_sbpbr_avg, data = updated_combined_data)
model5 <- lm(idaco_dia_avg ~ spot_bp_dys, data = updated_combined_data)
model6 <- lm(idaco_day_dia ~ spot_bp_dys, data = updated_combined_data)
model7 <- lm(idaco_night_dia ~ spot_bp_dys, data = updated_combined_data)
model8 <- lm(spot_bp_dys ~ idaco_dia_avg, data = updated_combined_data)

# Calculate raw residuals (in the original scale, e.g., mmHg)
idaco_sbpbr_avg_res1 <- residuals(model1)
idaco_day_sbpbr_res1 <- residuals(model2)
idaco_night_sbpbr_res1 <- residuals(model3)
spot_bp_sys_res1 <- residuals(model4)
idaco_dia_avg_res1 <- residuals(model5)
idaco_day_dia_res1 <- residuals(model6)
idaco_night_dia_res1 <- residuals(model7)
spot_bp_dys_res1 <- residuals(model8)


updated_combined_data <- cbind(
  updated_combined_data,
  idaco_sbpbr_avg_res1,
  idaco_day_sbpbr_res1,
  idaco_night_sbpbr_res1,
  spot_bp_sys_res1,
  idaco_dia_avg_res1,
  idaco_day_dia_res1,
  idaco_night_dia_res1,
  spot_bp_dys_res1
)

# Calculate the z-scores for the bp measurements
updated_combined_data <- updated_combined_data %>%
  mutate(
    idaco_sbpbr_avg_z = scale(idaco_sbpbr_avg, center = TRUE, scale = TRUE),
    idaco_day_sbpbr_z = scale(idaco_day_sbpbr, center = TRUE, scale = TRUE),
    idaco_night_sbpbr_z = scale(idaco_night_sbpbr, center = TRUE, scale = TRUE),
    spot_bp_sys_z = scale(spot_bp_sys, center = TRUE, scale = TRUE),
    idaco_dia_avg_z = scale(idaco_dia_avg, center = TRUE, scale = TRUE),
    idaco_day_dia_z = scale(idaco_day_dia, center = TRUE, scale = TRUE),
    idaco_night_dia_z = scale(idaco_night_dia, center = TRUE, scale = TRUE),
    spot_bp_dys_z = scale(spot_bp_dys, center = TRUE, scale = TRUE)
  )

# ESH/ISH blood pressure categories
updated_combined_data <- updated_combined_data %>%
  mutate(
    esh_clinic_cat = case_when(
      spot_bp_sys >= 140 | spot_bp_dys >= 90 ~ "Hypertension",
      spot_bp_sys >= 130 | spot_bp_dys >= 85 ~ "Elevated BP",
      spot_bp_sys < 130 & spot_bp_dys < 85 ~ "Normal"
    ),
    esh_amb_cat = case_when(
      idaco_sbpbr_avg >= 130 |
        idaco_dia_avg >= 80 |
        idaco_day_sbpbr >= 135 |
        idaco_day_dia >= 85 |
        idaco_night_sbpbr >= 120 |
        idaco_night_dia >= 70 ~ "Hypertension",
      idaco_sbpbr_avg < 130 &
        idaco_dia_avg < 80 &
        idaco_day_sbpbr < 135 &
        idaco_day_dia < 85 &
        idaco_night_sbpbr < 120 &
        idaco_night_dia < 70 ~ "Normal"
    ),
    esh_clinic_cat = factor(
      esh_clinic_cat,
      levels = c("Normal", "Elevated BP", "Hypertension")
    ),
    esh_amb_cat = factor(esh_amb_cat, levels = c("Normal", "Hypertension")),
    # Binary yes/no versions for Table 1 and proportions
    esh_clin_htn = if_else(esh_clinic_cat == "Hypertension", "yes", "no"),
    esh_amb_htn = if_else(esh_amb_cat == "Hypertension", "yes", "no")
  )

# ESC 2024 and ACC/AHA 2017 blood pressure categories
# Same logic as ESH/ISH: within each case_when() the highest category met by
# EITHER systolic or diastolic BP wins. Ambulatory: Hypertension if ANY window
# (24-h, awake, asleep) is at/above its hypertension cut-off; Elevated if any
# window is in the elevated range; Normal only if ALL windows are below the
# elevated cut-offs.
#
#              Office       24-h        Awake       Asleep
# ESC     HTN  140/90       130/80      135/85      120/70
#         Elev 120/70       115/65      120/70      110/60
# ACC/AHA HTN  130/80       125/75      130/80      110/65
#         Elev 120/80       115/75      120/80      100/65

bp_levels <- c("Normal", "Elevated BP", "Hypertension")

updated_combined_data <- updated_combined_data %>%
  mutate(
    # ESC 2024
    esc_clinic_cat = case_when(
      spot_bp_sys >= 140 | spot_bp_dys >= 90 ~ "Hypertension",
      spot_bp_sys >= 120 | spot_bp_dys >= 70 ~ "Elevated BP",
      spot_bp_sys < 120 & spot_bp_dys < 70 ~ "Normal"
    ),
    esc_amb_cat = case_when(
      idaco_sbpbr_avg >= 130 |
        idaco_dia_avg >= 80 |
        idaco_day_sbpbr >= 135 |
        idaco_day_dia >= 85 |
        idaco_night_sbpbr >= 120 |
        idaco_night_dia >= 70 ~ "Hypertension",
      idaco_sbpbr_avg >= 115 |
        idaco_dia_avg >= 65 |
        idaco_day_sbpbr >= 120 |
        idaco_day_dia >= 70 |
        idaco_night_sbpbr >= 110 |
        idaco_night_dia >= 60 ~ "Elevated BP",
      idaco_sbpbr_avg < 115 &
        idaco_dia_avg < 65 &
        idaco_day_sbpbr < 120 &
        idaco_day_dia < 70 &
        idaco_night_sbpbr < 110 &
        idaco_night_dia < 60 ~ "Normal"
    ),
    # ACC/AHA 2017: elevated BP is defined on systolic BP only
    acc_clinic_cat = case_when(
      spot_bp_sys >= 130 | spot_bp_dys >= 80 ~ "Hypertension",
      spot_bp_sys >= 120 ~ "Elevated BP",
      spot_bp_sys < 120 & spot_bp_dys < 80 ~ "Normal"
    ),
    acc_amb_cat = case_when(
      idaco_sbpbr_avg >= 125 |
        idaco_dia_avg >= 75 |
        idaco_day_sbpbr >= 130 |
        idaco_day_dia >= 80 |
        idaco_night_sbpbr >= 110 |
        idaco_night_dia >= 65 ~ "Hypertension",
      idaco_sbpbr_avg >= 115 |
        idaco_day_sbpbr >= 120 |
        idaco_night_sbpbr >= 100 ~ "Elevated BP",
      idaco_sbpbr_avg < 115 &
        idaco_dia_avg < 75 &
        idaco_day_sbpbr < 120 &
        idaco_day_dia < 80 &
        idaco_night_sbpbr < 100 &
        idaco_night_dia < 65 ~ "Normal"
    ),
    across(
      c(esc_clinic_cat, esc_amb_cat, acc_clinic_cat, acc_amb_cat),
      ~ factor(.x, levels = bp_levels)
    )
  )
