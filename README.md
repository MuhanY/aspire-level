# ASPIRElevel

Analysis code for:

> **Plasma Apixaban Concentrations and Thrombin Generation Assay Parameters in Response to Dose Reduction for Atrial Fibrillation**
>
> Muhan Yeo\*, So-Ryung Lee\*, Eue-Keun Choi, JungMin Choi, Kyung-Yeon Lee, Hyo-Jeong Ahn, Soonil Kwon, Hyoung-Seob Park, Hyun Kyung Kim, Seil Oh, Gregory Y. H. Lip
>
> *British Journal of Clinical Pharmacology* (2024).

## Study Overview

This observational study investigated plasma apixaban concentrations (anti-factor Xa activity) and thrombin generation assay (TGA) parameters across three apixaban dose groups in 374 patients with atrial fibrillation who had dose reduction criteria. Patients were enrolled from two Korean multicentre registries: ASPIRE (standard dose and off-label underdose) and INSPIRE (on-label reduced dose) at Seoul National University Hospital.

### Key Findings

- **Off-label underdose** (2.5 mg, 1 criterion) resulted in significantly lower trough concentrations than on-label reduced dose (2.5 mg, &ge;2 criteria) and standard dose (5 mg): 56.7&plusmn;42.9 vs. 83.7&plusmn;70.4 vs. 129.9&plusmn;101.8 ng/mL (all p<0.001)
- **Out-of-range proportions**: Less than 70% of patients in any group fell within the expected trough range (34&ndash;230 ng/mL); the off-label underdose group had the lowest proportion exceeding the upper limit (1.3% vs. 9.1% vs. 12.7%)
- **Lower creatinine clearance** was the most significant predictor of higher apixaban concentrations across all dose groups
- **TGA parameters** correlated with apixaban concentrations (Spearman rho: 0.73 for lag time, &minus;0.65 for log peak thrombin, 0.78 for time to peak, &minus;0.77 for log velocity index)

## Reproducing the Analysis

### Prerequisites

**R (&ge; 4.2)** with the following packages:

```r
install.packages(c("readxl", "writexl", "tidyverse", "ggpubr", "car", "gtsummary"))
```

### Data

Data files are not included in this repository and are available from the corresponding author upon reasonable request. Place the following in the parent directory (`../`):

| File | Description |
|------|-------------|
| `ASPIRE.xlsx` | ASPIRE visit-level data (apixaban concentrations, TGA, labs, dosing) |
| `ASPIRE_base.xlsx` | ASPIRE baseline characteristics and comorbidities |
| `mapping2.xlsx` | Patient ID mapping between ASPIRE and LEVEL datasets |
| `INSPIRE.xlsx` | INSPIRE visit-level data |
| `INSPIRE_LEVEL.xlsx` | INSPIRE LEVEL lab results (apixaban concentrations, TGA) |

### Usage

**Option A** &mdash; Run modular scripts in order:

```r
setwd("aspire-level/")
source("01_data_preparation.R")       # Loads and merges data (sources 00_setup.R)
source("02_baseline_table.R")         # Table 1, Table S1
source("03_apixaban_concentration.R") # Table 2, Figures 2, 3, S1
source("04_tga_analysis.R")           # Table 3, Figure S2
source("05_regression.R")             # Multivariable regression
source("06_supplementary.R")          # Tables S2, S3, S4
```

**Option B** &mdash; Run the combined single-file version:

```r
setwd("aspire-level/")
source("aspire_level_combined.R")
```

Outputs are saved to `output/` (CSV) and `figures/` (TIFF, 600 DPI).

## Repository Structure

```
aspire-level/
  00_setup.R                    Libraries, paths, helper functions
  01_data_preparation.R         Load 5 Excel files, clean, merge (n=374)
  02_baseline_table.R           Table 1: baseline characteristics by dose group
  03_apixaban_concentration.R   Table 2: Xa by CrCl; Figures 2, 3, S1
  04_tga_analysis.R             Table 3: TGA parameters; Figure S2
  05_regression.R               Multivariable regression, univariable screening
  06_supplementary.R            Tables S2 (bleeding), S3 (criteria), S4 (marginality)
  aspire_level_combined.R       Combined single-file version of all scripts
```

### Script Dependencies

```
00_setup.R ──> 01_data_preparation.R ──> 02_baseline_table.R
                                     ──> 03_apixaban_concentration.R
                                     ──> 04_tga_analysis.R
                                     ──> 05_regression.R
                                     ──> 06_supplementary.R
```

## Outputs

### Tables (CSV, in `output/`)

| File | Description |
|------|-------------|
| `table1_baseline.csv` | Table 1: Baseline characteristics by dose group |
| `tableS1_pairwise_*.csv` (3 files) | Table S1: Pairwise comparisons (5mg vs on, off vs on, 5mg vs off) |
| `table2_xa_by_crcl.csv` | Table 2: Apixaban concentration by CrCl cutoff |
| `table3_tga_overall.csv` | Table 3: TGA parameters by dose group |
| `table3_pairwise_*.csv` (3 files) | Table 3: Pairwise TGA comparisons |
| `spearman_xa_tga.csv` | Spearman correlations: Xa vs TGA parameters |
| `regression_xa_predictors.csv` | Regression coefficients (basic model) |
| `regression_xa_extended.csv` | Regression coefficients (extended model with comorbidities) |
| `tableS2_bleeding_xa_tga.csv` | Table S2: Xa/TGA in patients with CRNMB |
| `tableS3_by_criteria.csv` | Table S3: Xa/TGA by dose-reduction criteria |
| `tableS4_by_marginality.csv` | Table S4: Xa/TGA by marginality |
| `tableS4_5mg_by_marginality.csv` | Table S4: Marginality analysis (5mg subgroup) |

### Figures (TIFF, in `figures/`)

| File | Description |
|------|-------------|
| `figure2_xa_violin.tiff` | Figure 2: Apixaban concentration violin plot by dose group |
| `figure3_outofrange_bar.tiff` | Figure 3: Out-of-range proportions (combined range 34&ndash;230 ng/mL) |
| `figureS1_outofrange_separate.tiff` | Figure S1: Out-of-range proportions (separate ranges) |
| `figureS2_xa_tga_scatter.tiff` | Figure S2: Xa vs TGA parameter scatter plots |

## Funding

This research was supported by:
- Patient-Centered Clinical Research Coordinating Center (PACEN), Ministry of Health & Welfare, Republic of Korea (HC21C0028)
- Korea Medical Device Development Fund (HI20C1662, 1711138358, KMDF_PR_20200901_0173)
- Chong Kun Dang
