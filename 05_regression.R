# =============================================================================
# 05_regression.R
# ASPIRElevel: Multivariable Regression (Xa Predictors), Figure S3 concept
# =============================================================================

source("01_data_preparation.R")

# =============================================================================
# Multivariable linear regression: Xa ~ predictors + backward elimination
# =============================================================================

regression_df = AINSPIRE_base %>%
  mutate(across(c("LAVol", "LAVI", "LVEF"), as.numeric))

# Full model with interaction (filter complete cases to avoid step() row count error)
model1_vars = c("Xa", "age", "sex", "CRCL", "wt", "APT", "Time_Intake_Blood", "Dose_category")
regression_df1 = regression_df %>% filter(complete.cases(select(., all_of(model1_vars))))

model_full = lm(
  Xa ~ age + sex + CRCL + wt + APT + Time_Intake_Blood +
    Dose_category + Time_Intake_Blood * Dose_category,
  data = regression_df1
)

# Backward elimination
model_reduced = step(model_full, direction = "backward")
cat("\n=== Backward-eliminated model ===\n")
print(summary(model_reduced))

# Save coefficients
coef_table = as.data.frame(summary(model_reduced)$coefficients)
coef_table$Variable = rownames(coef_table)
coef_table = coef_table %>% select(Variable, everything())
save_table(coef_table, "regression_xa_predictors.csv")


# =============================================================================
# Extended model with comorbidities
# =============================================================================

model2_vars = c("Xa", "age", "sex", "CRCL", "wt", "APT", "Time_Intake_Blood",
                 "Dose_category", "PHTNYN", "PDMYN", "PHFYN", "coronary",
                 "PLIVER", "MI", "PSTROKETIAYN", "PBLEEDING")
regression_df2 = regression_df %>% filter(complete.cases(select(., all_of(model2_vars))))

model_extended = lm(
  Xa ~ age + sex + CRCL + wt + APT + Time_Intake_Blood +
    Dose_category + PHTNYN + PDMYN + PHFYN + coronary +
    PLIVER + MI + PSTROKETIAYN + PBLEEDING,
  data = regression_df2
)
model_extended_reduced = step(model_extended, direction = "backward")
cat("\n=== Extended model (backward-eliminated) ===\n")
print(summary(model_extended_reduced))

coef_table_ext = as.data.frame(summary(model_extended_reduced)$coefficients)
coef_table_ext$Variable = rownames(coef_table_ext)
coef_table_ext = coef_table_ext %>% select(Variable, everything())
save_table(coef_table_ext, "regression_xa_extended.csv")


# =============================================================================
# Univariable screening: identify significant predictors (p < 0.05)
# =============================================================================

baseline_vars = AINSPIRE_base %>%
  select(
    age, sex, wt, BMI, CRCL, SBP, DBP, HR,
    CHA2DS2VASC, CHA2DS2VASC3, HASBLED, HASBLED3,
    PHTNYN, PDMYN, PSTROKETIAYN, PHFYN,
    coronary, hyperT, hypoT, PCKD, dialysis,
    PLIVER, PCOPD, PICD, PPM, MI, PMALIGNANCY,
    PBLEEDING, intracranial, APT,
    LAVI, LVEF, EE,
    WBC, Hb, Plt, PT, PTINR, aPTT,
    BUN, Cr, MDRD, EPI, AST, ALT, TB, potassium,
    Time_Intake_Blood, LAVol,
    Xa, Lag, ETP, Peak, TP, VI,
    Cardioversion, Ablation,
    Dose_category
  ) %>%
  mutate(across(c("age", wt:CHA2DS2VASC, HASBLED, LAVI:VI), as.numeric))

significant_vars = c()
for (var in setdiff(colnames(baseline_vars), c("Xa", "PSEYN", "Dose_category"))) {
  tryCatch({
    modeltmp = lm(reformulate(var, "Xa"), data = baseline_vars)
    pval = summary(modeltmp)$coefficients[2, "Pr(>|t|)"]
    if (!is.na(pval) && pval < 0.05) {
      significant_vars = c(significant_vars, var)
    }
  }, error = function(e) NULL)
}
cat("\nUnivariate significant predictors of Xa:\n")
print(significant_vars)

# =============================================================================
# TGA ~ Xa regression (each TGA parameter)
# =============================================================================

tga_vars = c("Lag", "ETP", "Peak", "TP", "VI")
tga_regression_results = list()

for (tga_var in tga_vars) {
  response = if (tga_var %in% c("Peak", "VI")) paste0("log(", tga_var, ")") else tga_var
  formula_str = paste0(response, " ~ Xa + age + sex + wt + CRCL + CHA2DS2VASC + HASBLED + APT + Time_Intake_Blood")
  tga_model_vars = c(tga_var, "Xa", "age", "sex", "wt", "CRCL", "CHA2DS2VASC", "HASBLED", "APT", "Time_Intake_Blood")
  regression_df_tga = regression_df %>% filter(complete.cases(select(., all_of(tga_model_vars))))
  model_tga = lm(as.formula(formula_str), data = regression_df_tga)
  tga_regression_results[[tga_var]] = summary(model_tga)
  cat("\n=== TGA regression:", tga_var, "===\n")
  cat("Xa coefficient:", coef(model_tga)["Xa"], "\n")
}

cat("\nRegression analyses complete.\n")
