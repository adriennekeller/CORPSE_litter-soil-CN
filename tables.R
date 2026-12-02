### Print out LMM tables

## MAT model
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.MAT)$tTable)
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
  caption = "Linear Mixed Model Results for MAT model, all data"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_MAT_alldata.html")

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

## MAP
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.MAP)$tTable)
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
  caption = "Linear Mixed Model Results for MAP model, all data"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_MAP_alldata.html")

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
  caption = "Linear Mixed Model Results for MAP model, non-marambaia "
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_MAP_nonmarambaia.html")

## LAT
# 1. Extract fixed effects
t_tab <- as.data.frame(summary(mod.lme.final.LAT)$tTable)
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
  caption = "Linear Mixed Model Results for LAT model, all data"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_LAT_alldata.html")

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
  caption = "Linear Mixed Model Results for LAT model, non-marambaia"
)

writeLines(c(as.character(tbl_html), r2_footer), "lme_results_LAT_nonmarambaia.html")
