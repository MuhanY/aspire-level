# =============================================================================
# 02_baseline_table.R
# ASPIRElevel: Table 1 (Baseline Characteristics) and Table S1 (with pairwise p)
# =============================================================================

source("01_data_preparation.R")

# =============================================================================
# Table 1: Baseline characteristics by dose group (3 groups)
# =============================================================================

baseline_df = AINSPIRE_base %>%
  select(
    age, sex, wt, BMI, CRCL, SBP, DBP, HR,
    CHA2DS2VASC, CHA2DS2VASC3, HASBLED, HASBLED3,
    PHTNYN, PDMYN, PSTROKETIAYN, PHFYN,
    coronary, hyperT, hypoT, PCKD, dialysis,
    PLIVER, PCOPD, PICD, PPM, MI, PMALIGNANCY,
    PBLEEDING, intracranial, APT,
    AFType, EHRA,
    LAVI, LVEF, EE,
    WBC, Hb, Plt, PT, PTINR, aPTT,
    BUN, Cr, MDRD, EPI, AST, ALT, TB, potassium,
    Time_Intake_Blood, LAVol,
    Xa, Lag, ETP, Peak, TP, VI,
    Cardioversion, Ablation,
    Dose_category
  ) %>%
  mutate(across(c("age", wt:CHA2DS2VASC, HASBLED, LAVI:VI), as.numeric))

# Table 1: Overall comparison across 3 groups
table1 = tbl_summary(
  data = baseline_df,
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  type = list(
    CHA2DS2VASC ~ "continuous",
    HASBLED ~ "continuous",
    CHA2DS2VASC3 ~ "dichotomous",
    HASBLED3 ~ "dichotomous"
  ),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

table1 %>% as_tibble() %>% as.data.frame() %>%
  save_table("table1_baseline.csv")


# =============================================================================
# Table S1: Same with pairwise post-hoc comparisons
# =============================================================================

# Fisher exact test for EHRA (sparse categories)
ehra_fisher_p = baseline_df %>%
  group_by(Dose_category) %>%
  select(EHRA) %>%
  table() %>%
  fisher.test(workspace = 2e7) %>%
  .$p.value

cat("EHRA Fisher exact p-value:", ehra_fisher_p, "\n")

# Pairwise: 5mg vs 2.5mg_on
pairwise_5_on = tbl_summary(
  data = baseline_df %>% filter(Dose_category %in% c("5mg", "2.5mg_on")),
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  type = list(
    CHA2DS2VASC ~ "continuous",
    HASBLED ~ "continuous",
    CHA2DS2VASC3 ~ "dichotomous",
    HASBLED3 ~ "dichotomous"
  ),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

pairwise_5_on %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS1_pairwise_5mg_vs_on.csv")

# Pairwise: 2.5mg_off vs 2.5mg_on
pairwise_off_on = tbl_summary(
  data = baseline_df %>% filter(Dose_category %in% c("2.5mg_off", "2.5mg_on")),
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  type = list(
    CHA2DS2VASC ~ "continuous",
    HASBLED ~ "continuous",
    CHA2DS2VASC3 ~ "dichotomous",
    HASBLED3 ~ "dichotomous"
  ),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

pairwise_off_on %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS1_pairwise_off_vs_on.csv")

# Pairwise: 5mg vs 2.5mg_off
pairwise_5_off = tbl_summary(
  data = baseline_df %>% filter(Dose_category %in% c("5mg", "2.5mg_off")),
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  type = list(
    CHA2DS2VASC ~ "continuous",
    HASBLED ~ "continuous",
    CHA2DS2VASC3 ~ "dichotomous",
    HASBLED3 ~ "dichotomous"
  ),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

pairwise_5_off %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS1_pairwise_5mg_vs_off.csv")

cat("Table 1 and Table S1 saved to output/\n")
