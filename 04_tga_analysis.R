# =============================================================================
# 04_tga_analysis.R
# ASPIRElevel: Table 3 (TGA Parameters by Dose) and Figure S2 (Scatter Plots)
# =============================================================================

source("01_data_preparation.R")

# =============================================================================
# Table 3: TGA parameters (mean +/- SD) by dose group with pairwise p-values
# =============================================================================

# Overall summary
tga_df = AINSPIRE_base %>%
  select(Xa, Lag, ETP, Peak, TP, VI, Dose_category) %>%
  mutate(across(c(Xa:VI), as.numeric))

table3_overall = tbl_summary(
  data = tga_df,
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

table3_overall %>% as_tibble() %>% as.data.frame() %>%
  save_table("table3_tga_overall.csv")

# Pairwise: 5mg vs 2.5mg_on
tga_5_on = tbl_summary(
  data = tga_df %>% filter(Dose_category %in% c("2.5mg_on", "5mg")),
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

tga_5_on %>% as_tibble() %>% as.data.frame() %>%
  save_table("table3_pairwise_5mg_vs_on.csv")

# Pairwise: 5mg vs 2.5mg_off
tga_5_off = tbl_summary(
  data = tga_df %>% filter(Dose_category %in% c("2.5mg_off", "5mg")),
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

tga_5_off %>% as_tibble() %>% as.data.frame() %>%
  save_table("table3_pairwise_5mg_vs_off.csv")

# Pairwise: 2.5mg_off vs 2.5mg_on
tga_off_on = tbl_summary(
  data = tga_df %>% filter(Dose_category %in% c("2.5mg_off", "2.5mg_on")),
  by = Dose_category,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p()

tga_off_on %>% as_tibble() %>% as.data.frame() %>%
  save_table("table3_pairwise_off_vs_on.csv")


# =============================================================================
# Spearman correlations: Xa vs each TGA parameter
# =============================================================================

cor_vars = c("Lag", "ETP", "Peak", "TP", "VI")
cor_results = data.frame(Variable = character(), rho = numeric(), p = numeric())

for (v in cor_vars) {
  valid = AINSPIRE_base %>% filter(!is.na(Xa), !is.na(!!sym(v)))
  y_val = if (v %in% c("Peak", "VI")) log(valid[[v]]) else valid[[v]]
  ct = cor.test(valid$Xa, y_val, method = "spearman")
  cor_results = rbind(cor_results, data.frame(
    Variable = v,
    rho = round(ct$estimate, 3),
    p = round(ct$p.value, 4)
  ))
}
save_table(cor_results, "spearman_xa_tga.csv")


# =============================================================================
# Figure S2: 5-panel scatter plot of Xa vs each TGA parameter
# =============================================================================

scatter_df = AINSPIRE_base %>%
  mutate(
    "Lag time (min)" = Lag,
    "ETP (nM*min)" = ETP,
    "Peak thrombin (log) (nM)" = log(Peak),
    "Time to peak (min)" = TP,
    "Velocity index (log) (nM/min)" = log(VI)
  ) %>%
  mutate(Dose = case_when(
    Dose_category == "2.5mg_off" ~ "Off-label\nunderdose",
    Dose_category == "2.5mg_on" ~ "On-label\nreduced dose",
    Dose_category == "5mg" ~ "On-label\nstandard dose",
    TRUE ~ NA_character_
  )) %>%
  rename("Apixaban level" = Xa) %>%
  filter(Lag != 0) %>%
  select(
    "Apixaban level",
    "Lag time (min)", "Peak thrombin (log) (nM)",
    "ETP (nM*min)", "Time to peak (min)",
    "Velocity index (log) (nM/min)", Dose
  ) %>%
  gather(key = "Variable", value = "Value", -c("Dose", "Apixaban level"))

figS2 = ggplot(scatter_df, aes(x = `Apixaban level`, y = Value, color = Dose)) +
  geom_point(size = 0.9) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE, linewidth = 0.7,
              linetype = "dashed", color = "grey") +
  facet_wrap(~ factor(Variable, levels = c(
    "Lag time (min)", "ETP (nM*min)",
    "Peak thrombin (log) (nM)", "Time to peak (min)",
    "Velocity index (log) (nM/min)"
  )), scales = "free") +
  labs(
    title = "Correlation between apixaban concentration and TGA parameters",
    x = "Apixaban concentration (ng/mL)",
    y = "",
    color = "Apixaban Dose"
  ) +
  theme_light() +
  scale_fill_brewer(palette = "Set1")

save_figure(figS2, "figureS2_xa_tga_scatter.tiff", width = 19.4, height = 17.32)

cat("Table 3 and Figure S2 saved.\n")
