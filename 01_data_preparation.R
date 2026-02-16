# =============================================================================
# 01_data_preparation.R
# ASPIRElevel: Data Loading, Cleaning, Merging
# Outputs: AINSPIRE_base, ASPIRE_total2
# =============================================================================

source("00_setup.R")

# =============================================================================
# Korean column/sheet name definitions
# Source data files use Korean column headers. All Korean strings are defined
# here; code below references only these constants.
# =============================================================================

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


# =============================================================================
# Load raw data
# =============================================================================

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


# =============================================================================
# Process INSPIRE
# =============================================================================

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


# =============================================================================
# Process ASPIRE
# =============================================================================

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
  # Rename Korean OAC columns to English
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

# Merge ASPIRE visit data with mapping and baseline
ASPIRE_slct = left_join(ASPIRE_slct, mapping, by = "ID")
ASPIRE_base = left_join(ASPIRE_slct, ASPIRE2_slct, by = "ID_A")


# =============================================================================
# Dose logic and filtering for ASPIRE
# =============================================================================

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


# =============================================================================
# Apply initial dose reduction criteria and create ASPIRE_total2
# =============================================================================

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


# =============================================================================
# Combine ASPIRE + INSPIRE -> AINSPIRE_base
# =============================================================================

AINSPIRE_base = bind_rows(ASPIRE_total2, INSPIRE_base) %>%
  filter(!is.na(Dose_category)) %>%
  filter(!is.na(Xa)) %>%
  filter(Xa != 0)

# Filter ASPIRE_total2 to ASPIRE-only (exclude on-label 2.5mg)
ASPIRE_total2 = ASPIRE_total2 %>%
  filter(!is.na(Dose_category), !(Dose_category == "2.5mg_on")) %>%
  filter(!is.na(Xa)) %>%
  filter(Xa != 0)


# =============================================================================
# Derive comorbidity variables for AINSPIRE_base
# =============================================================================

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
cat("  AINSPIRE_base:", nrow(AINSPIRE_base), "rows (ASPIRE + INSPIRE combined)\n")
cat("  ASPIRE_total2:", nrow(ASPIRE_total2), "rows (ASPIRE only, 5mg + 2.5mg_off)\n")
