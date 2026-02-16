# =============================================================================
# 03_apixaban_concentration.R
# ASPIRElevel: Table 2, Figure 2, Figure 3, Figure S1
# =============================================================================

source("01_data_preparation.R")

# =============================================================================
# Prepare analysis dataframe with CrCl subgroups and dose labels
# =============================================================================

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


# =============================================================================
# Table 2: Apixaban concentration by CrCl cutoff per dose group
# Median [IQR] + Wilcoxon p-value + ratio
# =============================================================================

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

  data.frame(
    Dose = dose_label,
    CrCl_cutoff = crcl_cut,
    n_above = nrow(above),
    above_median_iqr = above_stats,
    n_below = nrow(below),
    below_median_iqr = below_stats,
    wilcox_p = round(wilcox_p, 3),
    ratio = round(ratio, 2)
  )
}

table2 = bind_rows(
  table2_fn(AINSPIRE_base, "5mg", 60),
  table2_fn(AINSPIRE_base, "2.5mg_off", 60),
  table2_fn(AINSPIRE_base, "2.5mg_on", 30)
)
save_table(table2, "table2_xa_by_crcl.csv")


# =============================================================================
# Figure 2: Violin plot of Xa by dose group with reference lines
# =============================================================================

my_comparisons = list(
  c("2.5mg(off-label)", "2.5mg(on-label)"),
  c("2.5mg(on-label)", "5mg"),
  c("5mg", "2.5mg(off-label)")
)

fig2 = ggplot(conc_df, aes(x = factor(Dose), y = Xa, fill = factor(Dose))) +
  geom_violin(position = "dodge", color = "black", alpha = 0.7,
              draw_quantiles = c(0.25, 0.5, 0.75)) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 13),
    legend.position = "none"
  ) +
  labs(
    title = "Apixaban concentrations compared by apixaban dose",
    x = "",
    y = "Plasma Apixaban Concentration (ng/mL)",
    fill = "Apixaban Dose"
  ) +
  scale_x_discrete(labels = c("Off-label underdose", "On-label reduced dose", "On-label standard dose")) +
  geom_hline(yintercept = 34, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 230, linetype = "twodash", color = "red") +
  scale_fill_brewer(palette = "Set1") +
  guides(fill = "none") +
  stat_compare_means(comparisons = my_comparisons, label = "p.format")

save_figure(fig2, "figure2_xa_violin.tiff", width = 17.46, height = 16.06)


# =============================================================================
# Figure 3: Out-of-range proportions (combined reference range: 34-230 ng/mL)
# =============================================================================

prop_df = conc_df %>%
  mutate(Xa_category = cut(Xa,
    breaks = c(-Inf, 34, 230, Inf),
    labels = c("<34", "34-230", ">230")
  )) %>%
  mutate(Xa_category = factor(Xa_category, levels = c(">230", "34-230", "<34"))) %>%
  filter(!is.na(Xa))

fig3 = ggplot(prop_df, aes(x = factor(Dose), fill = Xa_category)) +
  geom_bar(position = "fill", width = 0.7, alpha = 0.7) +
  labs(
    title = "Out-of-range proportions by apixaban dose group",
    x = "",
    y = "Proportions",
    fill = "Apixaban\nconcentration\n(ng/mL)"
  ) +
  scale_x_discrete(labels = c("Off-label underdose", "On-label reduced dose", "On-label standard dose")) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

save_figure(fig3, "figure3_outofrange_bar.tiff", width = 17.47, height = 19.64)


# =============================================================================
# Figure S1: Out-of-range proportions with separate reference ranges
# 2.5mg: 34-162 ng/mL, 5mg: 41-230 ng/mL
# =============================================================================

prop_sep_df = conc_df %>%
  mutate(
    Xa_category_2.5 = cut(Xa,
      breaks = c(-Inf, 34, 162, Inf),
      labels = c("Below the lower range", "Within the range", "Above the upper range")),
    Xa_category_5 = cut(Xa,
      breaks = c(-Inf, 41, 230, Inf),
      labels = c("Below the lower range", "Within the range", "Above the upper range"))
  ) %>%
  mutate(Xa_category = case_when(
    Dose == "5mg" ~ Xa_category_5,
    TRUE ~ Xa_category_2.5
  )) %>%
  mutate(Xa_category = factor(Xa_category,
    levels = c("Above the upper range", "Within the range", "Below the lower range"))) %>%
  filter(!is.na(Xa))

figS1 = ggplot(prop_sep_df, aes(x = factor(Dose), fill = Xa_category)) +
  geom_bar(position = "fill", width = 0.7, alpha = 0.7) +
  labs(
    title = "Out-of-range proportions by apixaban dose group (separate reference ranges)",
    x = "",
    y = "Proportions",
    fill = "Apixaban concentration"
  ) +
  scale_x_discrete(labels = c("Off-label underdose", "On-label reduced dose", "On-label standard dose")) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

save_figure(figS1, "figureS1_outofrange_separate.tiff", width = 17.47, height = 19.64)

cat("Table 2 and Figures 2, 3, S1 saved.\n")
