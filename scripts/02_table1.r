###########################################################################
library(gtsummary)
library(gt)

#view(project_table_1)
project_table_1 <- updated_combined_data |>
    mutate(
        vital_status = as.factor(vital_status),
        weight = case_when(
            bmi < 18.5 ~ "Underweight",
            bmi > 24.9 ~ "Overweight",
            TRUE ~ "Normal"
        ),
        diabetes_status = case_when(
            a1c_imp >= 6.5 ~ "yes",
            TRUE ~ "no"
        ),
        agecat = case_when(
            age >= 18 & age < 45 ~ "18-44",
            age >= 45 & age < 70 ~ "30-69",
            age >= 70 ~ "70+"
        ),
        # ESH/ISH hypertension, defined in 01_residual_calc.r
        clin_hyp = esh_clin_htn,
        amb_hyp = esh_amb_htn,
    ) |>
    select(
        sex,
        age,
        agecat,
        weight,
        on_med_htn,
        current_smoke,
        diabetes_status,
        sod_pot_imp,
        idaco_day_sbpbr,
        idaco_day_dia,
        idaco_night_sbpbr,
        idaco_night_dia,
        spot_bp_sys,
        spot_bp_dys,
        idaco_sbpbr_avg,
        idaco_dia_avg,
        clin_hyp,
        amb_hyp
    )

project_table_1 |>
    tbl_summary(
        #by = sex,
        missing = "ifany",
        statistic = list(
            all_continuous() ~ "{mean} ({sd})",
            age ~ "{median} ({p25}, {p75})",
            sod_pot_imp ~ "{median} ({p25}, {p75})"
        ),
        label = list(
            age = "Age",
            agecat = "Age Categories",
            weight = "Body Mass Index",
            on_med_htn = "On Hypertension Medicine",
            current_smoke = "Current Smoker",
            diabetes_status = "Diabetes status",
            sod_pot_imp = "Urine Na to K ratio",
            idaco_day_sbpbr = "Daytime Systolic",
            idaco_day_dia = "Daytime Diastolic",
            idaco_night_sbpbr = "Nighttime Systolic",
            idaco_night_dia = "Nighttime Diastolic",
            spot_bp_sys = "Clinical Systolic",
            spot_bp_dys = "Clinical Diastolic",
            idaco_sbpbr_avg = "24-h Systolic",
            idaco_dia_avg = "24-h Diastolic",
            clin_hyp = "Clinic",
            amb_hyp = "Ambulatory"
        )
    ) |>
    add_variable_group_header(
        header = "Risk Factors",
        variables = c(
            "weight",
            "on_med_htn",
            "current_smoke",
            "diabetes_status",
            "sod_pot_imp"
        )
    ) |>
    add_variable_group_header(
        header = "Blood Pressure",
        variables = c(
            "idaco_day_sbpbr",
            "idaco_night_sbpbr",
            "idaco_night_dia",
            "idaco_day_dia",
            "spot_bp_sys",
            "spot_bp_dys",
            "idaco_sbpbr_avg",
            "idaco_dia_avg"
        )
    ) |>
    add_variable_group_header(
        header = "Hypertension",
        variables = c("clin_hyp", "amb_hyp")
    ) |>
    as_gt() |>
    tab_header(
        title = md("**Characteristics of the participants**")
    ) |>
    gt::gtsave(filename = "Table_1.docx", path = "results/tables")


project_table_1 <- updated_combined_data |>
    mutate(
        vital_status = as.factor(vital_status),
        weight = case_when(
            bmi < 18.5 ~ "Underweight",
            bmi > 24.9 ~ "Overweight",
            TRUE ~ "Normal"
        ),
        diabetes_status = case_when(
            a1c_imp >= 6.5 ~ "yes",
            TRUE ~ "no"
        ),
        agecat = case_when(
            age < 45 ~ "<45",
            age >= 45 & age < 70 ~ "45-69",
            age >= 60 ~ "70+"
        ),
        # ESH/ISH hypertension, defined in 01_residual_calc.r
        clin_hyp = esh_clin_htn,
        amb_hyp = esh_amb_htn,
    ) |>
    select(
        vital_status,
        sex,
        age,
        agecat,
        weight,
        on_med_htn,
        current_smoke,
        diabetes_status,
        sod_pot_imp,
        idaco_day_sbpbr,
        idaco_day_dia,
        idaco_night_sbpbr,
        idaco_night_dia,
        spot_bp_sys,
        spot_bp_dys,
        idaco_sbpbr_avg,
        idaco_dia_avg,
        clin_hyp,
        amb_hyp
    )

project_table_1 |>
    tbl_summary(
        by = vital_status,
        missing = "ifany",
        statistic = list(
            all_continuous() ~ "{mean} ({sd})",
            age ~ "{median} ({p25}, {p75})",
            sod_pot_imp ~ "{median} ({p25}, {p75})"
        ),
        label = list(
            age = "Age",
            agecat = "Age Categories",
            weight = "Body Mass Index",
            on_med_htn = "On Hypertension Medicine",
            current_smoke = "Current Smoker",
            diabetes_status = "Diabetes status",
            sod_pot_imp = "Urine Na to K ratio",
            idaco_day_sbpbr = "Daytime Systolic",
            idaco_day_dia = "Daytime Diastolic",
            idaco_night_sbpbr = "Nighttime Systolic",
            idaco_night_dia = "Nighttime Diastolic",
            spot_bp_sys = "Clinical Systolic",
            spot_bp_dys = "Clinical Diastolic",
            idaco_sbpbr_avg = "24-h Systolic",
            idaco_dia_avg = "24-h Diastolic",
            clin_hyp = "Clinic",
            amb_hyp = "Ambulatory"
        )
    ) |>
    add_overall(col_label = "All Participants") |>
    add_variable_group_header(
        header = "Risk Factors",
        variables = c(
            "weight",
            "on_med_htn",
            "current_smoke",
            "diabetes_status",
            "sod_pot_imp"
        )
    ) |>
    add_variable_group_header(
        header = "Blood Pressure",
        variables = c(
            "idaco_day_sbpbr",
            "idaco_night_sbpbr",
            "idaco_night_dia",
            "idaco_day_dia",
            "spot_bp_sys",
            "spot_bp_dys",
            "idaco_sbpbr_avg",
            "idaco_dia_avg"
        )
    ) |>
    add_variable_group_header(
        header = "Hypertension",
        variables = c("clin_hyp", "amb_hyp")
    ) |>
    as_gt() |>
    tab_header(
        title = md("**Characteristics of the participants**")
    ) |>
    gt::gtsave(
        filename = "Table_1_vital_status_strat.docx",
        path = "results/tables"
    )


# Table 1 stratified by sex ------------------------------------------------
# Same variables as above (project_table_1), with sex as the columns and
# vital status shown as a row.
project_table_1 |>
    mutate(
        sex = factor(
            sex,
            levels = c("female", "male"),
            labels = c("Female", "Male")
        )
    ) |>
    tbl_summary(
        by = sex,
        missing = "ifany",
        statistic = list(
            all_continuous() ~ "{mean} ({sd})",
            age ~ "{median} ({p25}, {p75})",
            sod_pot_imp ~ "{median} ({p25}, {p75})"
        ),
        label = list(
            vital_status = "Vital status",
            age = "Age",
            agecat = "Age Categories",
            weight = "Body Mass Index",
            on_med_htn = "On Hypertension Medicine",
            current_smoke = "Current Smoker",
            diabetes_status = "Diabetes status",
            sod_pot_imp = "Urine Na to K ratio",
            idaco_day_sbpbr = "Daytime Systolic",
            idaco_day_dia = "Daytime Diastolic",
            idaco_night_sbpbr = "Nighttime Systolic",
            idaco_night_dia = "Nighttime Diastolic",
            spot_bp_sys = "Clinical Systolic",
            spot_bp_dys = "Clinical Diastolic",
            idaco_sbpbr_avg = "24-h Systolic",
            idaco_dia_avg = "24-h Diastolic",
            clin_hyp = "Clinic",
            amb_hyp = "Ambulatory"
        )
    ) |>
    add_overall(col_label = "All Participants") |>
    add_variable_group_header(
        header = "Risk Factors",
        variables = c(
            "weight",
            "on_med_htn",
            "current_smoke",
            "diabetes_status",
            "sod_pot_imp"
        )
    ) |>
    add_variable_group_header(
        header = "Blood Pressure",
        variables = c(
            "idaco_day_sbpbr",
            "idaco_night_sbpbr",
            "idaco_night_dia",
            "idaco_day_dia",
            "spot_bp_sys",
            "spot_bp_dys",
            "idaco_sbpbr_avg",
            "idaco_dia_avg"
        )
    ) |>
    add_variable_group_header(
        header = "Hypertension",
        variables = c("clin_hyp", "amb_hyp")
    ) |>
    as_gt() |>
    tab_header(
        title = md("**Characteristics of the participants by sex**")
    ) |>
    gt::gtsave(
        filename = "Table_1_sex_strat.docx",
        path = "results/tables"
    )


# Proportion hypertensive (ESH/ISH) with 95% CI ---------------------------
htn_paired <- updated_combined_data |>
    filter(!is.na(esh_clin_htn), !is.na(esh_amb_htn))

htn_props <- htn_paired |>
    select(Clinic = esh_clin_htn, Ambulatory = esh_amb_htn) |>
    tidyr::pivot_longer(
        everything(),
        names_to = "measurement",
        values_to = "htn"
    ) |>
    group_by(measurement) |>
    summarise(n_htn = sum(htn == "yes"), n = n(), .groups = "drop") |>
    mutate(as_tibble(Hmisc::binconf(n_htn, n, method = "wilson"))) |>
    mutate(
        result = sprintf(
            "%d/%d = %.1f%% (95%% CI %.1f-%.1f)",
            n_htn,
            n,
            PointEst * 100,
            Lower * 100,
            Upper * 100
        )
    )

cat("\nHypertension prevalence (ESH/ISH), Wilson 95% CI\n")
print(select(htn_props, measurement, result), n = Inf)

# Is the proportion the same for clinic vs ambulatory BP? -----------------
# Same participants measured twice -> paired data, so use McNemar's test
# (not prop.test / chi-square, and not "do the CIs overlap").
htn_xtab <- table(
    Clinic = htn_paired$esh_clin_htn,
    Ambulatory = htn_paired$esh_amb_htn
)
cat("\nClinic vs ambulatory hypertension (ESH/ISH)\n")
print(addmargins(htn_xtab))

# Paired difference in proportions (ambulatory - clinic), Wald 95% CI
b <- htn_xtab["no", "yes"] # ambulatory only (masked)
c <- htn_xtab["yes", "no"] # clinic only (white-coat)
n_pair <- sum(htn_xtab)
diff <- (b - c) / n_pair
se_diff <- sqrt((b + c) - (b - c)^2 / n_pair) / n_pair
cat(sprintf(
    "\nDifference (ambulatory - clinic): %.1f percentage points (95%% CI %.1f to %.1f)\n",
    diff * 100,
    (diff - 1.96 * se_diff) * 100,
    (diff + 1.96 * se_diff) * 100
))
print(mcnemar.test(htn_xtab))

# Helper: "k/n = p% (95% CI lo-hi)" with Wilson interval
fmt_prop <- function(k, n) {
    ci <- Hmisc::binconf(k, n, method = "wilson")
    sprintf(
        "%d/%d = %.1f%% (95%% CI %.1f-%.1f)",
        k,
        n,
        ci[, "PointEst"] * 100,
        ci[, "Lower"] * 100,
        ci[, "Upper"] * 100
    )
}

# Ambulatory hypertension by ABPM window (ESH/ISH) ------------------------
# "Meets criterion" = above threshold in that window, regardless of the others.
# "Only this window" = above threshold in that window and normal in the other two.
amb_windows <- updated_combined_data |>
    filter(!is.na(esh_amb_cat)) |>
    transmute(
        h24 = idaco_sbpbr_avg >= 130 | idaco_dia_avg >= 80,
        day = idaco_day_sbpbr >= 135 | idaco_day_dia >= 85,
        night = idaco_night_sbpbr >= 120 | idaco_night_dia >= 70,
        any = esh_amb_cat == "Hypertension"
    )

n_amb <- nrow(amb_windows)
amb_window_tab <- tibble(
    window = c(
        "24-h (>=130/80)",
        "Daytime (>=135/85)",
        "Night-time (>=120/70)",
        "Any window"
    ),
    meets_criterion = fmt_prop(
        with(amb_windows, c(sum(h24), sum(day), sum(night), sum(any))),
        n_amb
    ),
    only_this_window = c(
        with(amb_windows, fmt_prop(sum(h24 & !day & !night), n_amb)),
        with(amb_windows, fmt_prop(sum(day & !h24 & !night), n_amb)),
        with(amb_windows, fmt_prop(sum(night & !h24 & !day), n_amb)),
        NA_character_
    )
)

cat("\nAmbulatory hypertension by ABPM window (ESH/ISH), Wilson 95% CI\n")
print(amb_window_tab, n = Inf, width = Inf)

# White-coat and masked hypertension (ESH/ISH) ----------------------------
# Clinic HTN = >=140/90; ambulatory HTN = any ABPM window above threshold.
bp_phenotype_tab <- htn_paired |>
    mutate(
        phenotype = case_when(
            esh_clin_htn == "no" & esh_amb_htn == "no" ~
                "Sustained normotension",
            esh_clin_htn == "yes" & esh_amb_htn == "no" ~
                "White-coat hypertension",
            esh_clin_htn == "no" & esh_amb_htn == "yes" ~
                "Masked hypertension",
            esh_clin_htn == "yes" & esh_amb_htn == "yes" ~
                "Sustained hypertension"
        ),
        phenotype = factor(
            phenotype,
            levels = c(
                "Sustained normotension",
                "White-coat hypertension",
                "Masked hypertension",
                "Sustained hypertension"
            )
        )
    ) |>
    count(phenotype, .drop = FALSE) |>
    mutate(result = fmt_prop(n, sum(n)))

bp_phenotype_tab <- as_tibble(bp_phenotype_tab)

# 2x2 matrix: rows = clinic, columns = ambulatory
bp_phenotype_matrix <- tibble(
    Clinic = c("Normal (<140/90)", "Hypertensive (>=140/90)"),
    `Ambulatory normal` = bp_phenotype_tab$result[1:2],
    `Ambulatory hypertensive` = bp_phenotype_tab$result[3:4]
)

cat("\nClinic x ambulatory BP phenotypes (ESH/ISH), Wilson 95% CI\n")
print(bp_phenotype_matrix, width = Inf)
cat("\n")
print(select(bp_phenotype_tab, phenotype, result), n = Inf, width = Inf)
