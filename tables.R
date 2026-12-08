### Table 1. Summary stats
head(df_non_marambaia)
df_nm_summary <- df_non_marambaia %>%
  summarise(litterCN_mean = mean(litterCN, na.rm = T),
            litterCN_median = median(litterCN, na.rm = T),
            litterCN_max = max(litterCN, na.rm = T),
            litterCN_min = min(litterCN, na.rm =T),
            soilCN_mean = mean(soilCN, na.rm = T),
            soilCN_median = median(soilCN, na.rm = T),
            soilCN_max = max(soilCN, na.rm = T),
            soilCN_min = min(soilCN, na.rm = T),
            MAT_mean = mean(MAT, na.rm = T),
            MAT_median = median(MAT, na.rm = T),
            MAT_max = max(MAT, na.rm = T),
            MAT_min = min(MAT, na.rm = T),
            MAP_mean = mean(MAP, na.rm = T),
            MAP_median = median(MAP, na.rm = T),
            MAP_max = max(MAP, na.rm = T),
            MAP_min = min(MAP, na.rm = T),
            NDEP_mean = mean(NDEP, na.rm = T),
            NDEP_median = median(NDEP, na.rm = T),
            NDEP_max = max(NDEP, na.rm = T),
            NDEP_min = min(NDEP, na.rm = T),
            MAOM_TOT_mean = mean(MAOM_TOT, na.rm = T),
            MAOM_TOT_median = median(MAOM_TOT, na.rm = T),
            MAOM_TOT_max = max(MAOM_TOT, na.rm = T),
            MAOM_TOT_min = min(MAOM_TOT, na.rm = T),
            CLAY_mean = mean(CLAY, na.rm = T),
            CLAY_median = median(CLAY, na.rm = T),
            CLAY_max = max(CLAY, na.rm = T),
            CLAY_min = min(CLAY, na.rm = T),
            pH_mean = mean(pH, na.rm = T),
            pH_median = median(pH, na.rm = T),
            pH_max = max(pH, na.rm = T),
            pH_min = min(pH, na.rm = T),
            sampling_depth_mean = mean(sample_depth_cm, na.rm = T),
            sampling_depth_median = median(sample_depth_cm, na.rm = T),
            sampling_depth_max = max(sample_depth_cm, na.rm = T),
            sampling_depth_min = min(sample_depth_cm, na.rm = T))

print(df_nm_summary)

df_nm_summary_table <- df_nm_summary %>%
  pivot_longer(
    cols = everything(),
    names_to = c("Covariate", "Statistic"),
    names_pattern = "(.+)_(mean|median|max|min)",
    values_to = "Value"
  ) %>%
  pivot_wider(
    names_from = Statistic,
    values_from = Value
  ) %>%
  select(Covariate, mean, median, max, min)

print(df_nm_summary_table)

library(flextable)
library(officer)

# Create publication-ready table
library(dplyr)
library(flextable)
library(officer)

# Format all numerical values to exactly 2 decimal places
df_nm_summary_table_formatted <- df_nm_summary_table %>%
  mutate(across(
    c(mean, median, max, min),
    ~ sprintf("%.2f", .x)
  ))

# Create publication-ready table
ft <- flextable(df_nm_summary_table_formatted) %>%
  set_header_labels(
    Covariate = "Covariate",
    mean = "Mean",
    median = "Median",
    max = "Maximum",
    min = "Minimum"
  ) %>%
  theme_booktabs() %>%
  autofit() %>%
  align(align = "center", part = "all") %>%
  align(j = "Covariate", align = "left", part = "all") %>%
  bold(part = "header")

# Export to Word
save_as_docx(
  "Table 1. Descriptive statistics" = ft,
  path = "df_nm_summary_table.docx"
)

### Print out LMM tables (using df that excludes marambaia sites)

## MAT model
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.MAT_nonmarambaia)$tTable)
fixed_df <- data.frame(
  Term = rownames(t_tab),
  Estimate = t_tab$Value,
  SE = t_tab$Std.Error,
  Spacer = "",
  df = t_tab$DF,
  t_val = t_tab$`t-value`,
  P = t_tab$`p-value`
)

# 2. Calculate Marginal and Conditional R2
r2_vals <- r2_nakagawa(mod.lme.final.MAT_nonmarambaia)
r2_footer <- sprintf(
  "<p><strong>Model Fit:</strong> Marginal R<sup>2</sup> = %.3f | Conditional R<sup>2</sup> = %.3f</p>",
  r2_vals$R2_marginal,
  r2_vals$R2_conditional
)

# 3. Generate HTML table, append R2 below it, and save to file
tbl_html <- kable(
  fixed_df,
  format = "html",
  row.names = FALSE,
  digits = c(0, 3, 3, 0, 1, 2, 3),
  align = rep("l", 7),
  col.names = c("Term", "Estimate", "SE", "   ", "df", "t-value", "P"),
  caption = "Linear Mixed Model Results for MAT model, non-marambaia"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_MAT_nonmarambaia.html")

# MAT non-marambaia data
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.MAT_nonmarambaia)$tTable)
fixed_df <- data.frame(
  Term = rownames(t_tab),
  Estimate = t_tab$Value,
  SE = t_tab$Std.Error,
  Spacer = "",
  df = t_tab$DF,
  t_val = t_tab$`t-value`,
  P = t_tab$`p-value`
)

# 2. Calculate Marginal and Conditional R2
r2_vals <- r2_nakagawa(mod.lme.final.MAT)
r2_footer <- sprintf(
  "<p><strong>Model Fit:</strong> Marginal R<sup>2</sup> = %.3f | Conditional R<sup>2</sup> = %.3f</p>",
  r2_vals$R2_marginal,
  r2_vals$R2_conditional
)

# 3. Generate HTML table, append R2 below it, and save to file
tbl_html <- kable(
  fixed_df,
  format = "html",
  row.names = FALSE,
  digits = c(0, 3, 3, 0, 1, 2, 3),
  align = rep("l", 7),
  col.names = c("Term", "Estimate", "SE", "   ", "df", "t-value", "P"),
  caption = "Linear Mixed Model Results for MAT model, non-marambaia"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_MAT_nonmarambaia.html")

## MAP non-marambaia data
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.MAPnonmarambaia)$tTable)
fixed_df <- data.frame(
  Term = rownames(t_tab),
  Estimate = t_tab$Value,
  SE = t_tab$Std.Error,
  Spacer = "",
  df = t_tab$DF,
  t_val = t_tab$`t-value`,
  P = t_tab$`p-value`
)

# 2. Calculate Marginal and Conditional R2
r2_vals <- r2_nakagawa(mod.lme.final.MAPnonmarambaia)
r2_footer <- sprintf(
  "<p><strong>Model Fit:</strong> Marginal R<sup>2</sup> = %.3f | Conditional R<sup>2</sup> = %.3f</p>",
  r2_vals$R2_marginal,
  r2_vals$R2_conditional
)

# 3. Generate HTML table, append R2 below it, and save to file
tbl_html <- kable(
  fixed_df,
  format = "html",
  row.names = FALSE,
  digits = c(0, 3, 3, 0, 1, 2, 3),
  align = rep("l", 7),
  col.names = c("Term", "Estimate", "SE", "   ", "df", "t-value", "P"),
  caption = "Linear Mixed Model Results for MAP model, non-marambaia "
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_MAP_nonmarambaia.html")

# LAT non-marambaia data
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.LATnonmarambaia)$tTable)
fixed_df <- data.frame(
  Term = rownames(t_tab),
  Estimate = t_tab$Value,
  SE = t_tab$Std.Error,
  Spacer = "",
  df = t_tab$DF,
  t_val = t_tab$`t-value`,
  P = t_tab$`p-value`
)

# 2. Calculate Marginal and Conditional R2
r2_vals <- r2_nakagawa(mod.lme.final.LATnonmarambaia)
r2_footer <- sprintf(
  "<p><strong>Model Fit:</strong> Marginal R<sup>2</sup> = %.3f | Conditional R<sup>2</sup> = %.3f</p>",
  r2_vals$R2_marginal,
  r2_vals$R2_conditional
)

# 3. Generate HTML table, append R2 below it, and save to file
tbl_html <- kable(
  fixed_df,
  format = "html",
  row.names = FALSE,
  digits = c(0, 3, 3, 0, 1, 2, 3),
  align = rep("l", 7),
  col.names = c("Term", "Estimate", "SE", "   ", "df", "t-value", "P"),
  caption = "Linear Mixed Model Results for LAT model, non-marambaia"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_LAT_nonmarambaia.html")
