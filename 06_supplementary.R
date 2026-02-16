# =============================================================================
# 06_supplementary.R
# ASPIRElevel: Tables S2 (Bleeding), S3 (Criteria Strata), S4 (Marginality)
# =============================================================================

source("01_data_preparation.R")

# =============================================================================
# Table S2: Apixaban and TGA in patients with bleeding events (CRNMB)
# =============================================================================

bleeding_df = AINSPIRE_base %>%
  mutate(minor = case_when(
    Dose_category == "2.5mg_on" &
      !(is.na(minor_bleed_date_1) & is.na(minor_bleed_date_2) &
        is.na(minor_bleed_date_3) & is.na(minor_bleed_date_4)) ~ "1",
    Dose_category %in% c("2.5mg_off", "5mg") ~ `minior bleediing`,
    TRUE ~ "0"
  )) %>%
  filter(CRNMB == 1) %>%
  mutate(across(c(Xa, Lag:VI), as.numeric)) %>%
  select(Xa, Lag:VI, Dose_category)

tableS2 = tbl_summary(
  data = bleeding_df,
  by = Dose_category,
  missing = "no",
  type = list(everything() ~ "continuous"),
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
)

tableS2 %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS2_bleeding_xa_tga.csv")


# =============================================================================
# Table S3: Xa/TGA stratified by dose-reduction criteria group
# (age>=80, wt<=60, Cr>=1.5)
# =============================================================================

criteria_df = ASPIRE_total2 %>%
  filter(!is.na(criteriaGroup)) %>%
  select(age, sex, wt, CRCL, Time_Intake_Blood, Xa:VI, apixabanDose, criteriaGroup) %>%
  mutate_at(vars(age, wt, CRCL, Time_Intake_Blood, Xa:VI), as.numeric)

tableS3 = tbl_strata(
  data = criteria_df,
  strata = apixabanDose,
  .tbl_fun =
    ~ .x %>%
    tbl_summary(
      by = criteriaGroup,
      missing = "no",
      statistic = list(all_continuous() ~ "{mean} ({sd})"),
      digits = list(all_continuous() ~ c(1, 1))
    ) %>%
    add_p()
)

tableS3 %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS3_by_criteria.csv")


# =============================================================================
# Table S4: Xa/TGA by marginality (age 75-80, wt 60-65, Cr 1.2-1.5)
# =============================================================================

marginal_df = ASPIRE_total2 %>%
  mutate(
    age75to80 = (age >= 75) & (age < 80),
    wt60to65 = (wt > 60) & (wt <= 65),
    Cr1.2to1.5 = (Cr >= 1.2) & (Cr < 1.5)
  ) %>%
  mutate(marginal = ifelse(!(age75to80 | wt60to65 | Cr1.2to1.5), 0, 1))

tableS4 = tbl_summary(
  data = marginal_df %>%
    select(age, sex, wt, CRCL, Time_Intake_Blood, Xa:VI, apixabanDose, marginal) %>%
    mutate_at(vars(age, wt, CRCL, Time_Intake_Blood, Xa:VI), as.numeric),
  by = apixabanDose,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
)

tableS4 %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS4_by_marginality.csv")

# Marginality-stratified (5mg only)
marginal_5mg = marginal_df %>%
  filter(apixabanDose == "5mg") %>%
  select(age, sex, wt, CRCL, Time_Intake_Blood, Xa:VI, marginal) %>%
  mutate_at(vars(age, wt, CRCL, Time_Intake_Blood, Xa:VI), as.numeric)

tableS4_5mg = tbl_summary(
  data = marginal_5mg,
  by = marginal,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

tableS4_5mg %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS4_5mg_by_marginality.csv")

cat("Tables S2, S3, S4 saved to output/\n")
