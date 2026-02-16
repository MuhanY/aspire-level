# =============================================================================
# aspire_level_combined.R
# ASPIRElevel: Complete Analysis Pipeline (Single File)
#
# This file merges all 7 modular scripts into a single self-contained pipeline:
#   Section 0: Setup                    (from 00_setup.R)
#   Section 1: Data Preparation         (from 01_data_preparation.R)
#   Section 2: Baseline Tables          (from 02_baseline_table.R)
#   Section 3: Apixaban Concentration   (from 03_apixaban_concentration.R)
#   Section 4: TGA Analysis             (from 04_tga_analysis.R)
#   Section 5: Regression               (from 05_regression.R)
#   Section 6: Supplementary            (from 06_supplementary.R)
#
# Run from the aspire-level/ directory with data files one level up.
# =============================================================================


# #############################################################################
# SECTION 0: SETUP (00_setup.R)
# #############################################################################

library(readxl)
library(writexl)
library(tidyverse)
library(ggpubr)
library(car)
library(gtsummary)

DATA_DIR = ".."
OUTPUT_DIR = "output"
FIGURES_DIR = "figures"
dir.create(OUTPUT_DIR, showWarnings = FALSE)
dir.create(FIGURES_DIR, showWarnings = FALSE)

save_table = function(df, filename) {
  write.csv(df, file.path(OUTPUT_DIR, filename), row.names = FALSE)
}

save_figure = function(plot, filename, width = 17.46, height = 16.06) {
  ggsave(
    filename = filename,
    plot = plot,
    path = FIGURES_DIR,
    width = width, height = height, units = "cm",
    device = "tiff", dpi = 600, compression = "lzw"
  )
}


# #############################################################################
# SECTION 1: DATA PREPARATION (01_data_preparation.R)
# Outputs: AINSPIRE_base, ASPIRE_total2
# #############################################################################

# --- Korean column/sheet name definitions ---
# Source data files use Korean column headers. All Korean strings are defined
# here; code below references only these constants.

# Sheet names
SHEET_ASPIRE_BL   = "\uc791\uc5c5\ubcf8(n=2000)"       # ASPIRE baseline worksheet
SHEET_MAPPING     = "\uba85\ub2e8"                       # Patient ID mapping
SHEET_INSPIRE_LVL = "Inspire level \uba85\ub2e8"         # INSPIRE LEVEL lab results

# Shared column name (both ASPIRE_raw and INSPIRE_raw)
COL_SUBJECT_ID    = "\uc5f0\uad6c\ub300\uc0c1\uc790ID"  # Subject ID
COL_BIRTHDATE     = "\uc0dd\ub144\uc6d4\uc77c"          # Date of birth
COL_SEX           = "\uc131\ubcc4"                       # Sex
COL_AGE           = "\ub098\uc774"                       # Age

# INSPIRE_level columns
COL_INTAKE_TIME   = "\uc800\ub141\ubcf5\uc6a9\uc2dc\uac04"  # Evening intake time
COL_DRAW_TIME     = "\ucc44\ud608\uc608\uc815\uc2dc\uac04"  # Scheduled blood draw time

# INSPIRE_raw date columns
COL_I_START       = "\uc77c\uc815\uc2dc\uc791\uc77c"         # Schedule start date
COL_I_VISIT_3M    = "\uc2e4\uc81c\ubc29\ubb38\uc77c__7"     # 3-month visit
COL_I_VISIT_6M    = "\uc2e4\uc81c\ubc29\ubb38\uc77c__8"     # 6-month visit
COL_I_VISIT_9M    = "\uc2e4\uc81c\ubc29\ubb38\uc77c__9"     # 9-month visit
COL_I_VISIT_12M   = "\uc2e4\uc81c\ubc29\ubb38\uc77c__10"    # 12-month visit
COL_I_VISIT_END   = "\uc2e4\uc81c\ubc29\ubb38\uc77c__13"    # End visit

# ASPIRE_raw OAC/dosing columns (within "OAC ND":"ongoing__6" range)
COL_A_DOSE_1      = "1\ud68c \ud22c\uc5ec\ub7c9__1"     # Single dose amount (entry 1)
COL_A_DOSE_6      = "1\ud68c \ud22c\uc5ec\ub7c9__6"     # Single dose amount (entry 6)
COL_A_DOSE_7      = "1\ud68c \ud22c\uc5ec\ub7c9__7"     # Single dose amount (entry 7, current)
COL_A_START_1     = "\ud22c\uc5ec\uc2dc\uc791\uc77c__1"  # Dosing start date (entry 1)
COL_A_START_5     = "\ud22c\uc5ec\uc2dc\uc791\uc77c__5"  # Dosing start date (entry 5)
COL_A_START_6     = "\ud22c\uc5ec\uc2dc\uc791\uc77c__6"  # Dosing start date (entry 6)
COL_A_END_1       = "\ud22c\uc5ec\uc885\ub8cc\uc77c__1"  # Dosing end date (entry 1)
COL_A_END_5       = "\ud22c\uc5ec\uc885\ub8cc\uc77c__5"  # Dosing end date (entry 5)


# --- Load raw data ---

ASPIRE_raw = read_excel(file.path(DATA_DIR, "ASPIRE.xlsx"),
                        sheet = "Sheet0", col_names = TRUE, na = "NA")

ASPIRE2_raw = read_excel(file.path(DATA_DIR, "ASPIRE_base.xlsx"),
                         sheet = SHEET_ASPIRE_BL, col_names = TRUE, na = "NA")

mapping2 = read_excel(file.path(DATA_DIR, "mapping2.xlsx"),
                      sheet = SHEET_MAPPING, col_names = TRUE, na = "NA")

mapping = mapping2 %>%
  select(`ASPIRE No`, `LEVEL No.`) %>%
  setNames(c("ID_A", "ID")) %>%
  mutate(ID = substring(ID, first = 5))

INSPIRE_raw = read_excel(file.path(DATA_DIR, "INSPIRE.xlsx"),
                         sheet = "DATA", col_names = TRUE, na = "NA")

INSPIRE_level = read_excel(file.path(DATA_DIR, "INSPIRE_LEVEL.xlsx"),
                           sheet = SHEET_INSPIRE_LVL, col_names = TRUE, na = "NA")

# --- Process INSPIRE ---

INSPIRE_level_slct = INSPIRE_level %>%
  select(
    ID_I = "INSPIRE No",
    Lag = "Lagtime(min)", ETP, Peak = "Peak_(nM)",
    TP = "ttPeak(min)", VI = "Velindex(nM/min)",
    Xa = "Apixaban(ng/mL)",
    Time_Intake_last = !!sym(COL_INTAKE_TIME),
    Time_Blood_Xa = !!sym(COL_DRAW_TIME)
  ) %>%
  mutate(
    Time_Blood_TGA = Time_Blood_Xa,
    Time_Intake_Blood = Time_Blood_Xa - Time_Intake_last
  )

INSPIRE_slct = INSPIRE_raw %>%
  mutate(Cardioversion = FALSE, Ablation = FALSE) %>%
  select(
    ID_I = !!sym(COL_SUBJECT_ID), birthdate = !!sym(COL_BIRTHDATE),
    sex = !!sym(COL_SEX), age = !!sym(COL_AGE),
    ht = "Height FU", wt = "Weight FU", BMI = "BMI FU",
    SBP = "SBP", DBP = "DBP", HR = "Heart Rate",
    CHA2DS2VASC = "CHA2DS2 VASc score", HASBLED = "HAS-BLED score",
    "AFType" = 79, "AFTypeNP" = 80,
    "EHRA" = "EHRA symptom score", "EHRAD" = 82,
    Cardioversion, Ablation,
    PHTNYN = "Hypertension__2", PDMYN = "Diabetes",
    PSTROKETIAYN = "Stroke/TIA", PSEYN = 105, PHFYN = 107,
    PHD = 109, PHDDT = 111, PTHYROID = 113, THYTOIDDT = 115,
    PCKD = 116, CKDDT = 118, PLIVER = 119, PCOPD = 121,
    PICD = 123, PPM = 125, PMDT = 127, PPVD = 128, PVDDT = 130,
    PMALIGNANCY = 131, PONCD = 134, PBLEEDING = 137, PBLEEDINGSITE = 139,
    PT = "PT__1", "PT Unit__1", PTINR = "PT INR__1", aPTT = "aPPT__1",
    Date_Chemistry = "Chemistry date",
    WBC = "WBC__1", Hb = "Hb__1", Plt = "Platelet__1",
    BUN = "BUN", Cr = "Cr", CRCL = "Creatinine clearance",
    MDRD = "eGFR(MDRD)", EPI = "eGFR(CKD-EPI)",
    AST = "AST(GOT)", ALT = "ALT(GPT)", TB = "Total Bilirubin",
    potassium = "potassium",
    LAVol = 195, LAVI = 197, LVEF = 199, EE = 201,
    APT = "Class APT ND__2",
    major_bleed_date_1 = `Major bleeding date__1`,
    major_bleed_date_2 = `Major bleeding date__2`,
    major_bleed_date_3 = `Major bleeding date__3`,
    major_bleed_date_4 = `Major bleeding date__4`,
    stroke_date_1 = `Stroke date__1`,
    stroke_date_2 = `Stroke date__2`,
    stroke_date_3 = `Stroke date__3`,
    stroke_date_4 = `Stroke date__4`,
    minor_bleed_date_1 = `Minor bleeding date__1`,
    minor_bleed_date_2 = `Minor bleeding date__2`,
    minor_bleed_date_3 = `Minor bleeding date__3`,
    minor_bleed_date_4 = `Minor bleeding date__4`,
    crnmb_date_1 = `Clinically relevant Non-major bleeding event date__1`,
    crnmb_date_2 = `Clinically relevant Non-major bleeding event date__2`,
    crnmb_date_3 = `Clinically relevant Non-major bleeding event date__3`,
    crnmb_date_4 = `Clinically relevant Non-major bleeding event date__4`,
    startdate = !!sym(COL_I_START),
    "3mdate" = !!sym(COL_I_VISIT_3M), "6mdate" = !!sym(COL_I_VISIT_6M),
    "9mdate" = !!sym(COL_I_VISIT_9M), "12mdate" = !!sym(COL_I_VISIT_12M),
    enddate = !!sym(COL_I_VISIT_END)
  )

INSPIRE_base = left_join(INSPIRE_slct, INSPIRE_level_slct, by = "ID_I") %>%
  mutate_at(vars(age:BMI, Xa, Lag:VI, PT:aPTT, BUN:potassium,
                 CHA2DS2VASC:AFType, PHTNYN:PHD, PTHYROID, PCKD,
                 PLIVER, PCOPD:PPM, PPVD, PMALIGNANCY, PONCD, PBLEEDING), as.numeric) %>%
  mutate_at(vars(c(Time_Intake_last, Time_Blood_Xa, Time_Blood_TGA)), as.POSIXct) %>%
  mutate(Date_Chemistry = as.Date(Date_Chemistry)) %>%
  mutate(birthdate = as.Date(birthdate)) %>%
  mutate(apixabanDose = "2.5mg") %>%
  mutate(Reduced = 0) %>%
  mutate(Dose_category = "2.5mg_on") %>%
  mutate(AFType = case_when(
    AFType == 1 ~ "Paroxysmal",
    AFType == 2 & AFTypeNP == 1 ~ "Persistent",
    AFType == 2 & AFTypeNP == 2 ~ "Long-standing persistent",
    AFType == 2 & AFTypeNP == 3 ~ "Permanent",
    AFType == 3 ~ "Not determined",
    TRUE ~ NA_character_
  )) %>%
  mutate(EHRA = case_when(
    EHRAD == 1 ~ "I",
    EHRAD == 2 ~ "IIa",
    EHRAD == 3 ~ "IIb",
    EHRAD == 4 ~ "III",
    EHRAD == 5 ~ "IV",
    EHRAD == 9 ~ "unknown",
    TRUE ~ NA_character_
  )) %>%
  mutate(sex = ifelse(sex == "2", "Male", "Female")) %>%
  mutate(APT = ifelse(APT == 1, "Yes", "No")) %>%
  mutate(
    CHA2DS2VASC3 = ifelse(CHA2DS2VASC >= 3, 1, 0),
    HASBLED3 = ifelse(HASBLED >= 3, 1, 0)
  ) %>%
  mutate(enddate = case_when(
    !is.na(enddate) ~ enddate,
    is.na(enddate) & !is.na(`12mdate`) ~ `12mdate`,
    is.na(enddate) & is.na(`12mdate`) & !is.na(`6mdate`) ~ `6mdate`,
    is.na(enddate) & is.na(`12mdate`) & is.na(`6mdate`) & !is.na(`3mdate`) ~ `3mdate`,
    is.na(enddate) & is.na(`12mdate`) & is.na(`6mdate`) & is.na(`3mdate`) ~ startdate,
    TRUE ~ NA_character_
  )) %>%
  mutate(duration = difftime(as.Date(enddate), as.Date(startdate), units = "days")) %>%
  filter(Time_Intake_Blood <= 16) %>%
  filter(!(ID_I %in% c(
    "I02-096", "I02-129", "I02-130", "I02-084", "I02-098", "I02-136",
    "I02-139", "I02-085", "I02-141", "I02-120", "I02-018", "I02-092",
    "I02-064", "I02-059", "I02-153", "I02-067", "I02-158", "I02-030",
    "I02-160"
  )))

# --- Process ASPIRE ---

ASPIRE_slct = ASPIRE_raw %>%
  select(
    ID = !!sym(COL_SUBJECT_ID), birthdate = !!sym(COL_BIRTHDATE),
    sex = !!sym(COL_SEX), age = !!sym(COL_AGE),
    ht = "Height", wt = "Weight", "BMI",
    Time_Intake_last = "Date and time of the last intake of Apixban",
    Time_Blood_Xa = "Date and time of the blood sample__1",
    Xa = "Anti-factor Xa activity",
    Lag = "Lag-time", ETP = "Endogeneous thrombin potential (ETP)",
    Peak = "Thrombin-peak", TP = "time-to-Peak thrombin",
    VI = "Velocity index",
    Time_Blood_TGA = "Date and time of the blood sample__2",
    "PT", "PT Unit", PTINR = "PT INR", aPTT = "aPPT",
    Date_Chemistry = "Chemistry date",
    "BUN", "Cr", CRCL = "Creatinine clearance",
    MDRD = "eGFR(MDRD)", EPI = "eGFR(CKD-EPI)",
    AST = "AST(GOT)", ALT = "ALT(GPT)",
    TB = "Total Bilirubin", "potassium",
    "OAC ND":"ongoing__6",
    APT = "APT YN"
  ) %>%
  rename(
    dose_amount_1 = !!sym(COL_A_DOSE_1),
    dose_amount_6 = !!sym(COL_A_DOSE_6),
    dose_amount_7 = !!sym(COL_A_DOSE_7),
    dose_start_1  = !!sym(COL_A_START_1),
    dose_start_5  = !!sym(COL_A_START_5),
    dose_start_6  = !!sym(COL_A_START_6),
    dose_end_1    = !!sym(COL_A_END_1),
    dose_end_5    = !!sym(COL_A_END_5)
  ) %>%
  mutate(ID = substring(ID, first = 5)) %>%
  mutate_at(vars(age:BMI, Xa, Lag:VI, PT, PTINR:aPTT, BUN:potassium), as.numeric) %>%
  mutate_at(vars(c(Time_Intake_last, Time_Blood_Xa, Time_Blood_TGA)), as.POSIXct) %>%
  mutate(Date_Chemistry = as.Date(Date_Chemistry)) %>%
  mutate(birthdate = as.Date(birthdate)) %>%
  mutate(Dose = dose_amount_7) %>%
  mutate(Reduced = ifelse(dose_amount_7 == "2.5mg", 1, 0))

ASPIRE2_slct = ASPIRE2_raw %>%
  mutate(
    Cardioversion = if_all(starts_with("CARDIOVERSION__"), is.na),
    Ablation = if_all(starts_with("AFABLATION__"), is.na)
  ) %>%
  select(
    "ID_A" = 4, "initial" = 5, "sex_pre" = 8, "birthdate_pre" = 9, "age_pre" = 10,
    "apixabanGroup" = 11, "apixabanGroup3" = 12, "criteriaGroup" = 13,
    "age80" = 14, "age75to80" = 15, "age65to75" = 17, "ageUnder65" = 18,
    "wt60" = 19, "wt60to65" = 20, "wtUnder50" = 21, "wt50to60" = 22, "wtOver60" = 23,
    "Cr1.5" = 24, "Cr1.2to1.5" = 25,
    "visitDate_A" = 29,
    "ht_pre" = 44, "wt_pre" = 46, "BMI_pre" = 48, 51, 53, 55,
    "CHA2DS2VASC" = 60, "CHA2DS2VASC3" = 59, "HASBLED" = 69, "HASBLED3" = 70,
    "AFType" = 86, "AFTypeNP" = 90, "EHRA" = 96,
    Cardioversion, Ablation,
    140:196,
    "WBC" = 204, "Hb" = 206, "Plt" = 209,
    "LAVol" = 251, "LAVI" = 253, "LVEF" = 255, "EE" = 257,
    752, 753:754, 756:766,
    "MAJOROUTCOMEND__1":"MIDT__1", "MAJOROUTCOMEND__2":"MIDT__2",
    "MAJOROUTCOMEND__3":"MIDT__3", "MAJOROUTCOMEND__4":"MIDT__4",
    1132:1185,
    startdate = "VISITDT__1",
    "3mdate" = "VISITDT__7", "6mdate" = "VISITDT__8",
    "9mdate" = "VISITDT__9", "12mdate" = "VISITDT__10",
    enddate = "Last FU"
  ) %>%
  mutate(HASBLED = as.numeric(HASBLED)) %>%
  mutate(enddate = as.character(enddate), startdate = as.character(startdate))

ASPIRE_slct = left_join(ASPIRE_slct, mapping, by = "ID")
ASPIRE_base = left_join(ASPIRE_slct, ASPIRE2_slct, by = "ID_A")

# --- Dose logic ---

ASPIRE_total = ASPIRE_base %>%
  mutate(
    apixabanStopDateFirst = as.Date(dose_end_1),
    apixabanStartDateLast = as.Date(dose_start_6),
    otherStopDate = as.Date(dose_end_5)
  ) %>%
  mutate(pre_dose = ifelse(
    abs(apixabanStopDateFirst - apixabanStartDateLast) < 14,
    dose_amount_1, dose_amount_6
  )) %>%
  mutate(apixabanDose = dose_amount_7) %>%
  mutate(pre_dose = paste0(pre_dose, "mg")) %>%
  mutate(diff = (pre_dose == dose_amount_7)) %>%
  mutate(changefilter =
    (is.na(ongoing__1) & is.na(ongoing__2) & is.na(ongoing__3) &
     is.na(ongoing__4) & is.na(ongoing__5)) &
    (abs(apixabanStopDateFirst - apixabanStartDateLast) < 14 |
     abs(otherStopDate - apixabanStartDateLast) < 14) &
    (abs(apixabanStopDateFirst - apixabanStartDateLast) < 14)
  ) %>%
  mutate(doseChange = changefilter & !diff) %>%
  mutate(apixabanStartDate = case_when(
    changefilter & diff ~ as.Date(ifelse(
      abs(apixabanStopDateFirst - apixabanStartDateLast) < 14,
      dose_start_1, dose_start_5
    )),
    TRUE ~ apixabanStartDateLast
  )) %>%
  mutate(eliquisStartDate = apixabanStartDateLast) %>%
  mutate(doseChange = ifelse(
    (eliquisStartDate == apixabanStartDate) & is.na(doseChange), FALSE, doseChange
  )) %>%
  mutate(dosechangeType = case_when(
    doseChange & (apixabanDose == "5mg") ~ "inc",
    doseChange & (apixabanDose == "2.5mg") ~ "dec",
    TRUE ~ NA_character_
  )) %>%
  mutate(packChange = changefilter & diff) %>%
  mutate(enddate = case_when(
    !is.na(enddate) ~ enddate,
    is.na(enddate) & !is.na(`12mdate`) ~ `12mdate`,
    is.na(enddate) & is.na(`12mdate`) & !is.na(`6mdate`) ~ `6mdate`,
    is.na(enddate) & is.na(`12mdate`) & is.na(`6mdate`) & !is.na(`3mdate`) ~ `3mdate`,
    is.na(enddate) & is.na(`12mdate`) & is.na(`6mdate`) & is.na(`3mdate`) ~ startdate,
    TRUE ~ NA_character_
  )) %>%
  mutate(duration = difftime(as.Date(enddate), as.Date(startdate), units = "days"))

# --- ASPIRE_total2 with initial criteria ---

ASPIRE_total2 = ASPIRE_total %>%
  mutate(diff = as.Date(Time_Blood_Xa) - apixabanStartDate) %>%
  mutate(Time_Intake_Blood = Time_Blood_Xa - Time_Intake_last) %>%
  filter(diff >= 3, Time_Intake_Blood <= 16) %>%
  mutate(Dose_category = case_when(
    apixabanDose == "2.5mg" ~ "2.5mg_off",
    apixabanDose == "5mg" ~ "5mg"
  )) %>%
  mutate(AFType = case_when(
    AFType == 1 ~ "Paroxysmal",
    AFType == 2 ~ AFTypeNP,
    AFType == 9 ~ "Not determined",
    TRUE ~ NA_character_
  )) %>%
  mutate(smoker = ifelse(PSMOKING == "Non-smoker", 0, 1)) %>%
  mutate(drinker = case_when(
    PDRINK == 1 ~ 1,
    PDRINK == "Unknown" ~ NA_integer_,
    TRUE ~ 0
  ))

# --- Combine ---

AINSPIRE_base = bind_rows(ASPIRE_total2, INSPIRE_base) %>%
  filter(!is.na(Dose_category)) %>%
  filter(!is.na(Xa)) %>%
  filter(Xa != 0)

ASPIRE_total2 = ASPIRE_total2 %>%
  filter(!is.na(Dose_category), !(Dose_category == "2.5mg_on")) %>%
  filter(!is.na(Xa)) %>%
  filter(Xa != 0)

# --- Derive comorbidities ---

AINSPIRE_base = AINSPIRE_base %>%
  mutate(coronary = case_when(
    PHD == 1 & (PHDDT == "1" | PHDDT == "coronary artery disease") ~ 1,
    TRUE ~ 0
  )) %>%
  mutate(hyperT = case_when(
    PTHYROID == 1 & (THYTOIDDT == "1" | THYTOIDDT == "hyperthyroidism") ~ 1,
    TRUE ~ 0
  )) %>%
  mutate(hypoT = case_when(
    PTHYROID == 1 & (THYTOIDDT == "2" | THYTOIDDT == "hypothyroidism") ~ 1,
    TRUE ~ 0
  )) %>%
  mutate(dialysis = case_when(
    PCKD == 1 & (CKDDT %in% c("2", "3") | CKDDT == "on chronic dialysis") ~ 1,
    TRUE ~ 0
  )) %>%
  mutate(MI = case_when(
    PPVD == 1 & (PVDDT == "1" | PVDDT == "Prior MI") ~ 1,
    TRUE ~ 0
  )) %>%
  mutate(intracranial = case_when(
    PBLEEDING == 1 & (PBLEEDINGSITE == "1" | PBLEEDINGSITE == "Intracranial") ~ 1,
    TRUE ~ 0
  )) %>%
  mutate(across(c("LAVol", "LAVI", "LVEF"), as.numeric))

cat("Data preparation complete.\n")
cat("  AINSPIRE_base:", nrow(AINSPIRE_base), "rows\n")
cat("  ASPIRE_total2:", nrow(ASPIRE_total2), "rows\n")


# #############################################################################
# SECTION 2: BASELINE TABLES (02_baseline_table.R)
# Table 1, Table S1
# #############################################################################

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

# Pairwise comparisons for Table S1
for (pair in list(
  list(name = "5mg_vs_on", groups = c("5mg", "2.5mg_on")),
  list(name = "off_vs_on", groups = c("2.5mg_off", "2.5mg_on")),
  list(name = "5mg_vs_off", groups = c("5mg", "2.5mg_off"))
)) {
  tbl = tbl_summary(
    data = baseline_df %>% filter(Dose_category %in% pair$groups),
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
  tbl %>% as_tibble() %>% as.data.frame() %>%
    save_table(paste0("tableS1_pairwise_", pair$name, ".csv"))
}

cat("Table 1 and Table S1 saved.\n")


# #############################################################################
# SECTION 3: APIXABAN CONCENTRATION (03_apixaban_concentration.R)
# Table 2, Figure 2, Figure 3, Figure S1
# #############################################################################

conc_df = AINSPIRE_base %>%
  mutate(
    crcl_group = case_when(
      Dose_category == "5mg" & CRCL >= 60 ~ "5mg, CRCL>=60",
      Dose_category == "5mg" & CRCL < 60  ~ "5mg, CRCL<60",
      Dose_category == "2.5mg_off" & CRCL >= 60 ~ "2.5mg(off-label), CRCL>=60",
      Dose_category == "2.5mg_off" & CRCL < 60  ~ "2.5mg(off-label), CRCL<60",
      Dose_category == "2.5mg_on" & CRCL >= 30  ~ "2.5mg(on-label), CRCL>=30",
      Dose_category == "2.5mg_on" & CRCL < 30   ~ "2.5mg(on-label), CRCL<30",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(Dose = case_when(
    Dose_category == "5mg" ~ "5mg",
    Dose_category == "2.5mg_off" ~ "2.5mg(off-label)",
    Dose_category == "2.5mg_on" ~ "2.5mg(on-label)"
  )) %>%
  mutate(across(c(Xa:VI), as.numeric))

# Table 2
table2_fn = function(df, dose_label, crcl_cut) {
  above = df %>% filter(Dose_category == dose_label, CRCL >= crcl_cut)
  below = df %>% filter(Dose_category == dose_label, CRCL < crcl_cut)
  above_stats = sprintf("%.1f [%.1f-%.1f]",
    median(above$Xa, na.rm = TRUE),
    quantile(above$Xa, 0.25, na.rm = TRUE),
    quantile(above$Xa, 0.75, na.rm = TRUE))
  below_stats = sprintf("%.1f [%.1f-%.1f]",
    median(below$Xa, na.rm = TRUE),
    quantile(below$Xa, 0.25, na.rm = TRUE),
    quantile(below$Xa, 0.75, na.rm = TRUE))
  wilcox_p = wilcox.test(above$Xa, below$Xa)$p.value
  ratio = median(below$Xa, na.rm = TRUE) / median(above$Xa, na.rm = TRUE)
  data.frame(Dose = dose_label, CrCl_cutoff = crcl_cut,
    n_above = nrow(above), above_median_iqr = above_stats,
    n_below = nrow(below), below_median_iqr = below_stats,
    wilcox_p = round(wilcox_p, 3), ratio = round(ratio, 2))
}

table2 = bind_rows(
  table2_fn(AINSPIRE_base, "5mg", 60),
  table2_fn(AINSPIRE_base, "2.5mg_off", 60),
  table2_fn(AINSPIRE_base, "2.5mg_on", 30)
)
save_table(table2, "table2_xa_by_crcl.csv")

# Figure 2
my_comparisons = list(
  c("2.5mg(off-label)", "2.5mg(on-label)"),
  c("2.5mg(on-label)", "5mg"),
  c("5mg", "2.5mg(off-label)")
)

fig2 = ggplot(conc_df, aes(x = factor(Dose), y = Xa, fill = factor(Dose))) +
  geom_violin(position = "dodge", color = "black", alpha = 0.7,
              draw_quantiles = c(0.25, 0.5, 0.75)) +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 12), axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 13), legend.position = "none") +
  labs(title = "Apixaban concentrations compared by apixaban dose",
       x = "", y = "Plasma Apixaban Concentration (ng/mL)", fill = "Apixaban Dose") +
  scale_x_discrete(labels = c("Off-label underdose", "On-label reduced dose", "On-label standard dose")) +
  geom_hline(yintercept = 34, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 230, linetype = "twodash", color = "red") +
  scale_fill_brewer(palette = "Set1") +
  guides(fill = "none") +
  stat_compare_means(comparisons = my_comparisons, label = "p.format")

save_figure(fig2, "figure2_xa_violin.tiff", width = 17.46, height = 16.06)

# Figure 3
prop_df = conc_df %>%
  mutate(Xa_category = cut(Xa, breaks = c(-Inf, 34, 230, Inf), labels = c("<34", "34-230", ">230"))) %>%
  mutate(Xa_category = factor(Xa_category, levels = c(">230", "34-230", "<34"))) %>%
  filter(!is.na(Xa))

fig3 = ggplot(prop_df, aes(x = factor(Dose), fill = Xa_category)) +
  geom_bar(position = "fill", width = 0.7, alpha = 0.7) +
  labs(title = "Out-of-range proportions by apixaban dose group",
       x = "", y = "Proportions", fill = "Apixaban\nconcentration\n(ng/mL)") +
  scale_x_discrete(labels = c("Off-label underdose", "On-label reduced dose", "On-label standard dose")) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

save_figure(fig3, "figure3_outofrange_bar.tiff", width = 17.47, height = 19.64)

# Figure S1
prop_sep_df = conc_df %>%
  mutate(
    Xa_category_2.5 = cut(Xa, breaks = c(-Inf, 34, 162, Inf),
      labels = c("Below the lower range", "Within the range", "Above the upper range")),
    Xa_category_5 = cut(Xa, breaks = c(-Inf, 41, 230, Inf),
      labels = c("Below the lower range", "Within the range", "Above the upper range"))
  ) %>%
  mutate(Xa_category = case_when(Dose == "5mg" ~ Xa_category_5, TRUE ~ Xa_category_2.5)) %>%
  mutate(Xa_category = factor(Xa_category,
    levels = c("Above the upper range", "Within the range", "Below the lower range"))) %>%
  filter(!is.na(Xa))

figS1 = ggplot(prop_sep_df, aes(x = factor(Dose), fill = Xa_category)) +
  geom_bar(position = "fill", width = 0.7, alpha = 0.7) +
  labs(title = "Out-of-range proportions by apixaban dose group (separate reference ranges)",
       x = "", y = "Proportions", fill = "Apixaban concentration") +
  scale_x_discrete(labels = c("Off-label underdose", "On-label reduced dose", "On-label standard dose")) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

save_figure(figS1, "figureS1_outofrange_separate.tiff", width = 17.47, height = 19.64)

cat("Table 2 and Figures 2, 3, S1 saved.\n")


# #############################################################################
# SECTION 4: TGA ANALYSIS (04_tga_analysis.R)
# Table 3, Figure S2
# #############################################################################

tga_df = AINSPIRE_base %>%
  select(Xa, Lag, ETP, Peak, TP, VI, Dose_category) %>%
  mutate(across(c(Xa:VI), as.numeric))

table3_overall = tbl_summary(
  data = tga_df, by = Dose_category, missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>% add_p()

table3_overall %>% as_tibble() %>% as.data.frame() %>%
  save_table("table3_tga_overall.csv")

# Pairwise TGA comparisons
for (pair in list(
  list(name = "5mg_vs_on", groups = c("2.5mg_on", "5mg")),
  list(name = "5mg_vs_off", groups = c("2.5mg_off", "5mg")),
  list(name = "off_vs_on", groups = c("2.5mg_off", "2.5mg_on"))
)) {
  tbl = tbl_summary(
    data = tga_df %>% filter(Dose_category %in% pair$groups),
    by = Dose_category, missing = "no",
    statistic = list(all_continuous() ~ "{mean} ({sd})"),
    digits = list(all_continuous() ~ c(1, 1))
  ) %>% add_p()
  tbl %>% as_tibble() %>% as.data.frame() %>%
    save_table(paste0("table3_pairwise_", pair$name, ".csv"))
}

# Spearman correlations
cor_vars = c("Lag", "ETP", "Peak", "TP", "VI")
cor_results = data.frame(Variable = character(), rho = numeric(), p = numeric())
for (v in cor_vars) {
  valid = AINSPIRE_base %>% filter(!is.na(Xa), !is.na(!!sym(v)))
  y_val = if (v %in% c("Peak", "VI")) log(valid[[v]]) else valid[[v]]
  ct = cor.test(valid$Xa, y_val, method = "spearman")
  cor_results = rbind(cor_results, data.frame(
    Variable = v, rho = round(ct$estimate, 3), p = round(ct$p.value, 4)))
}
save_table(cor_results, "spearman_xa_tga.csv")

# Figure S2
scatter_df = AINSPIRE_base %>%
  mutate(
    "Lag time (min)" = Lag, "ETP (nM*min)" = ETP,
    "Peak thrombin (log) (nM)" = log(Peak),
    "Time to peak (min)" = TP, "Velocity index (log) (nM/min)" = log(VI)
  ) %>%
  mutate(Dose = case_when(
    Dose_category == "2.5mg_off" ~ "Off-label\nunderdose",
    Dose_category == "2.5mg_on" ~ "On-label\nreduced dose",
    Dose_category == "5mg" ~ "On-label\nstandard dose",
    TRUE ~ NA_character_
  )) %>%
  rename("Apixaban level" = Xa) %>%
  filter(Lag != 0) %>%
  select("Apixaban level", "Lag time (min)", "Peak thrombin (log) (nM)",
         "ETP (nM*min)", "Time to peak (min)", "Velocity index (log) (nM/min)", Dose) %>%
  gather(key = "Variable", value = "Value", -c("Dose", "Apixaban level"))

figS2 = ggplot(scatter_df, aes(x = `Apixaban level`, y = Value, color = Dose)) +
  geom_point(size = 0.9) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE, linewidth = 0.7,
              linetype = "dashed", color = "grey") +
  facet_wrap(~ factor(Variable, levels = c(
    "Lag time (min)", "ETP (nM*min)", "Peak thrombin (log) (nM)",
    "Time to peak (min)", "Velocity index (log) (nM/min)"
  )), scales = "free") +
  labs(title = "Correlation between apixaban concentration and TGA parameters",
       x = "Apixaban concentration (ng/mL)", y = "", color = "Apixaban Dose") +
  theme_light() +
  scale_fill_brewer(palette = "Set1")

save_figure(figS2, "figureS2_xa_tga_scatter.tiff", width = 19.4, height = 17.32)

cat("Table 3 and Figure S2 saved.\n")


# #############################################################################
# SECTION 5: REGRESSION (05_regression.R)
# #############################################################################

regression_df = AINSPIRE_base %>%
  mutate(across(c("LAVol", "LAVI", "LVEF"), as.numeric))

# Filter complete cases to avoid step() row count error
model1_vars = c("Xa", "age", "sex", "CRCL", "wt", "APT", "Time_Intake_Blood", "Dose_category")
regression_df1 = regression_df %>% filter(complete.cases(select(., all_of(model1_vars))))

model_full = lm(
  Xa ~ age + sex + CRCL + wt + APT + Time_Intake_Blood +
    Dose_category + Time_Intake_Blood * Dose_category,
  data = regression_df1
)
model_reduced = step(model_full, direction = "backward")
cat("\n=== Backward-eliminated model ===\n")
print(summary(model_reduced))

coef_table = as.data.frame(summary(model_reduced)$coefficients)
coef_table$Variable = rownames(coef_table)
coef_table = coef_table %>% select(Variable, everything())
save_table(coef_table, "regression_xa_predictors.csv")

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

# TGA ~ Xa regressions
tga_vars = c("Lag", "ETP", "Peak", "TP", "VI")
for (tga_var in tga_vars) {
  response = if (tga_var %in% c("Peak", "VI")) paste0("log(", tga_var, ")") else tga_var
  formula_str = paste0(response, " ~ Xa + age + sex + wt + CRCL + CHA2DS2VASC + HASBLED + APT + Time_Intake_Blood")
  tga_model_vars = c(tga_var, "Xa", "age", "sex", "wt", "CRCL", "CHA2DS2VASC", "HASBLED", "APT", "Time_Intake_Blood")
  regression_df_tga = regression_df %>% filter(complete.cases(select(., all_of(tga_model_vars))))
  model_tga = lm(as.formula(formula_str), data = regression_df_tga)
  cat("\n=== TGA regression:", tga_var, "===\n")
  cat("Xa coefficient:", coef(model_tga)["Xa"], "\n")
}

cat("\nRegression analyses complete.\n")


# #############################################################################
# SECTION 6: SUPPLEMENTARY (06_supplementary.R)
# Tables S2, S3, S4
# #############################################################################

# Table S2: Bleeding events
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
  data = bleeding_df, by = Dose_category, missing = "no",
  type = list(everything() ~ "continuous"),
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
)
tableS2 %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS2_bleeding_xa_tga.csv")

# Table S3: By dose-reduction criteria
criteria_df = ASPIRE_total2 %>%
  filter(!is.na(criteriaGroup)) %>%
  select(age, sex, wt, CRCL, Time_Intake_Blood, Xa:VI, apixabanDose, criteriaGroup) %>%
  mutate_at(vars(age, wt, CRCL, Time_Intake_Blood, Xa:VI), as.numeric)

tableS3 = tbl_strata(
  data = criteria_df,
  strata = apixabanDose,
  .tbl_fun =
    ~ .x %>%
    tbl_summary(by = criteriaGroup, missing = "no",
                statistic = list(all_continuous() ~ "{mean} ({sd})"),
                digits = list(all_continuous() ~ c(1, 1))) %>%
    add_p()
)
tableS3 %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS3_by_criteria.csv")

# Table S4: By marginality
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
  by = apixabanDose, missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
)
tableS4 %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS4_by_marginality.csv")

marginal_5mg = marginal_df %>%
  filter(apixabanDose == "5mg") %>%
  select(age, sex, wt, CRCL, Time_Intake_Blood, Xa:VI, marginal) %>%
  mutate_at(vars(age, wt, CRCL, Time_Intake_Blood, Xa:VI), as.numeric)

tableS4_5mg = tbl_summary(
  data = marginal_5mg, by = marginal, missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>% add_p()
tableS4_5mg %>% as_tibble() %>% as.data.frame() %>%
  save_table("tableS4_5mg_by_marginality.csv")

cat("Tables S2, S3, S4 saved.\n")
cat("\n=== All analyses complete. ===\n")
