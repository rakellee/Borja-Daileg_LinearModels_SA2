# ------------------------------------------------------------------------------
# APM1205 - Linear Models: Summative Assessment 2 (SA2)
# Script: Borja-Daileg_LinearModels_SA2.R
# Authors: Rachelle Erika D. Borja & Kristine Arllaine S. Daileg
# Dataset: UCI Concrete Compressive Strength Dataset
#          (data/Concrete_Compressive_Strength_Dataset.xlsx)
# Output: Formatted PNG & CSV Tables (Tables 1 to 26), Figures 1 to 12
# ------------------------------------------------------------------------------

# Cross-Platform Project Root Resolution
resolve_project_root <- function() {
  if (file.exists(file.path("data", "Concrete_Compressive_Strength_Dataset.xlsx"))) {
    return(invisible(getwd()))
  }
  
  if (.Platform$OS.type == "windows") {
    user_home <- Sys.getenv("USERPROFILE")
    if (!nzchar(user_home)) user_home <- normalizePath("~", winslash = "/", mustWork = FALSE)
  } else {
    user_home <- Sys.getenv("HOME")
    if (!nzchar(user_home)) user_home <- path.expand("~")
  }
  
  sa2_dir <- file.path(user_home, "Downloads", "SA2")
  dir.create(sa2_dir, recursive = TRUE, showWarnings = FALSE)
  setwd(sa2_dir)
  return(invisible(getwd()))
}

resolve_project_root()
cat("Active Project Root Directory:", normalizePath(getwd(), winslash = "/"), "\n")

# Dependencies & Directory Setup
required_pkgs <- c(
  "tidyverse", "readxl", "writexl", "car",
  "lmtest", "sandwich", "gridExtra", "grid"
)
for (p in required_pkgs) {
  if (!suppressWarnings(require(p, character.only = TRUE, quietly = TRUE))) {
    install.packages(p, repos = "https://cloud.r-project.org", quiet = TRUE)
    suppressWarnings(library(p, character.only = TRUE))
  }
}

dir.create(file.path("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("output", "tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create("data",                         recursive = TRUE, showWarnings = FALSE)

# Helper Function: Format p-values cleanly
fmt_p <- function(p) {
  ifelse(p < 0.0001, "< 0.0001", sprintf("%.4f", p))
}

# Helper Function: Export Tables as High-Resolution PNG Images
save_table_png <- function(df, filename, title = "") {
  df_clean <- df
  if (is.matrix(df_clean)) df_clean <- as.data.frame(df_clean)
  
  num_cols <- sapply(df_clean, is.numeric)
  df_clean[num_cols] <- lapply(df_clean[num_cols], function(x) {
    ifelse(is.na(x), "",
           ifelse(abs(x) < 0.0001 & x != 0, formatC(x, format = "e", digits = 2), round(x, 4)))
  })
  
  theme <- gridExtra::ttheme_default(
    core = list(
      fg_params = list(fontsize = 9.5, hjust = 0.5, x = 0.5),
      bg_params = list(fill = c("#f8f9fa", "#ffffff"))
    ),
    colhead = list(
      fg_params = list(fontsize = 10.5, fontface = "bold", col = "white"),
      bg_params = list(fill = "#2c3e50")
    )
  )
  
  table_grob <- gridExtra::tableGrob(df_clean, rows = NULL, theme = theme)
  
  if (nzchar(title)) {
    title_grob <- grid::textGrob(title, gp = grid::gpar(fontsize = 11.5, fontface = "bold"))
    table_grob <- gridExtra::arrangeGrob(table_grob, top = title_grob, padding = grid::unit(1.2, "line"))
  }
  
  col_widths <- vapply(seq_along(df_clean), function(j) {
    max(nchar(names(df_clean)[j]), max(nchar(as.character(df_clean[[j]])), na.rm = TRUE))
  }, numeric(1))
  img_width  <- max(7.5, ncol(df_clean) * 1.45, sum(pmax(9, col_widths)) * 0.11)
  img_height <- max(2.4, (nrow(df_clean) + 2) * 0.44)
  
  png(filename, width = img_width, height = img_height, units = "in", res = 300)
  grid::grid.draw(table_grob)
  dev.off()
}

# ==============================================================================
# PART I: Research Problem, Dataset Exploration, and Preparation (Tables 1-3, Figs 1-2)
# ==============================================================================
dataset_candidates <- c(
  file.path("data", "Concrete_Compressive_Strength_Dataset.xlsx"),
  file.path(path.expand("~"), "Downloads", "FA7", "data", "Concrete_Compressive_Strength_Dataset.xlsx")
)
existing_xlsx <- dataset_candidates[file.exists(dataset_candidates)][1]
xlsx_dataset_path <- file.path("data", "Concrete_Compressive_Strength_Dataset.xlsx")

if (!is.na(existing_xlsx)) {
  sheets <- excel_sheets(existing_xlsx)
  target_sheet <- if ("Full_Dataset" %in% sheets) "Full_Dataset" else 1
  concrete <- as.data.frame(read_excel(existing_xlsx, sheet = target_sheet))[, 1:9]
  cat("Loaded local dataset from:", normalizePath(existing_xlsx, winslash = "/"), "\n")
} else {
  uci_zip_url <- paste0(
    "https://", "archive.ics.uci.edu",
    "/static/public/165/concrete+compressive+strength.zip"
  )
  zip_temp <- tempfile(fileext = ".zip")
  tmp_dir  <- tempdir()
  download.file(uci_zip_url, destfile = zip_temp, mode = "wb", quiet = TRUE)
  unzip(zip_temp, files = "Concrete_Data.xls", exdir = tmp_dir)
  raw_df <- read_excel(file.path(tmp_dir, "Concrete_Data.xls"))
  unlink(c(zip_temp, file.path(tmp_dir, "Concrete_Data.xls")))
  concrete <- as.data.frame(raw_df)[, 1:9]
  cat("Downloaded Concrete_Data.xls from UCI repository.\n")
}

colnames(concrete) <- c(
  "Cement", "Slag", "FlyAsh", "Water",
  "Superplasticizer", "CoarseAgg", "FineAgg", "Age", "Strength"
)

predictors <- c(
  "Cement", "Slag", "FlyAsh", "Water",
  "Superplasticizer", "CoarseAgg", "FineAgg", "Age"
)
pred_abbr <- c(
  Cement = "Cem", Slag = "Slag", FlyAsh = "FA", Water = "Wat",
  Superplasticizer = "SP", CoarseAgg = "CA", FineAgg = "FAg", Age = "Age"
)

# Pre-selection 50/50 random split (seed = 1205) BEFORE any exploration or modeling
set.seed(1205)
n_total   <- nrow(concrete)
train_idx <- sample(seq_len(n_total), size = floor(0.5 * n_total), replace = FALSE)

# Save compiled Excel dataset into SA2/data/ if not already there
if (!file.exists(xlsx_dataset_path)) {
  concrete_full_tagged <- concrete %>%
    mutate(Split = ifelse(row_number() %in% train_idx, "Training", "Validation"))
  
  var_dict <- data.frame(
    Variable_Code = c(
      "Strength", "Cement", "Slag", "FlyAsh",
      "Water", "Superplasticizer", "CoarseAgg", "FineAgg", "Age"
    ),
    Original_UCI_Name = c(
      "Concrete compressive strength", "Cement (component 1)",
      "Blast Furnace Slag (component 2)", "Fly Ash (component 3)",
      "Water (component 4)", "Superplasticizer (component 5)",
      "Coarse Aggregate (component 6)", "Fine Aggregate (component 7)", "Age"
    ),
    Role   = c("Response (Y)", rep("Explanatory (X)", 8)),
    Units  = c("MPa", rep("kg/m^3", 7), "Days (1-365)"),
    Source = rep("UCI Machine Learning Repository (Yeh, 1998; DOI: 10.24432/C5PK67)", 9)
  )
  
  write_xlsx(
    list(
      Full_Dataset        = concrete_full_tagged,
      Training_515        = concrete[train_idx, ],
      Validation_515      = concrete[-train_idx, ],
      Variable_Dictionary = var_dict
    ),
    path = xlsx_dataset_path
  )
}

# Add log(Age) and centered predictors strictly using training sample means (no data leakage)
train_data <- concrete[train_idx, ]
val_data   <- concrete[-train_idx, ]
n_train    <- nrow(train_data)
n_val      <- nrow(val_data)

mean_cement_tr <- mean(train_data$Cement)
mean_age_tr    <- mean(train_data$Age)

train_data <- train_data %>%
  mutate(
    logAge   = log(Age),
    Cement_c = Cement - mean_cement_tr,
    Age_c    = Age - mean_age_tr
  )

val_data <- val_data %>%
  mutate(
    logAge   = log(Age),
    Cement_c = Cement - mean_cement_tr,
    Age_c    = Age - mean_age_tr
  )

cat(sprintf("Pre-selection split completed: N = %d (Training = %d, Validation = %d)\n",
            n_total, n_train, n_val))

# Table 1: Variable Dictionary & Roles
table1_vars <- data.frame(
  Variable = c(
    "Strength (Y)", "Cement (X1)", "Slag (X2)", "FlyAsh (X3)",
    "Water (X4)", "Superplasticizer (X5)", "CoarseAgg (X6)",
    "FineAgg (X7)", "Age (X8)"
  ),
  UCI_Name = c(
    "Concrete compressive strength", "Cement (component 1)",
    "Blast Furnace Slag (component 2)", "Fly Ash (component 3)",
    "Water (component 4)", "Superplasticizer (component 5)",
    "Coarse Aggregate (component 6)", "Fine Aggregate (component 7)", "Age"
  ),
  Role  = c("Response", rep("Explanatory", 8)),
  Units = c("MPa", rep("kg/m^3", 7), "Days (1-365)")
)
write.csv(table1_vars, file.path("output", "tables", "table01_variables.csv"), row.names = FALSE)
save_table_png(table1_vars, file.path("output", "tables", "table01_variables.png"),
               title = "Table 1: Variables in the Concrete Compressive Strength Dataset (N = 1,030)")

# Table 2: Descriptive Statistics (Training Subsample, n = 515)
table2_desc <- train_data %>%
  select(all_of(colnames(concrete))) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Missing  = sum(is.na(Value)),
    Zero_Pct = round(100 * mean(Value == 0), 1),
    Mean     = mean(Value),
    SD       = sd(Value),
    Min      = min(Value),
    Median   = median(Value),
    Max      = max(Value),
    IQR      = IQR(Value),
    .groups  = "drop"
  ) %>%
  mutate(Variable = factor(Variable, levels = colnames(concrete))) %>%
  arrange(Variable) %>%
  as.data.frame()

write.csv(table2_desc, file.path("output", "tables", "table02_descriptive_stats.csv"), row.names = FALSE)
save_table_png(table2_desc, file.path("output", "tables", "table02_descriptive_stats.png"),
               title = "Table 2: Descriptive Statistics & Zero Proportions (Training Subsample, n = 515)")

# Table 3: Sample Partition Summary
table3_split <- data.frame(
  Subsample  = c("Training / Exploratory", "Validation / Confirmatory", "Total"),
  n          = c(n_train, n_val, n_total),
  Proportion = sprintf("%.1f%%", c(n_train, n_val, n_total) / n_total * 100),
  Usage      = c("Used in Parts I-VII & IX", "Locked until Part VIII", "Complete UCI Dataset")
)
write.csv(table3_split, file.path("output", "tables", "table03_sample_split.csv"), row.names = FALSE)
save_table_png(table3_split, file.path("output", "tables", "table03_sample_split.png"),
               title = "Table 3: Pre-Selection Random Sample Split Summary (Seed = 1205)")

# Figure 1: Faceted Scatterplots (OLS vs LOESS) on Training Subsample
train_long <- train_data %>%
  pivot_longer(cols = all_of(predictors), names_to = "Predictor", values_to = "Value") %>%
  mutate(Predictor = factor(Predictor, levels = predictors))

fig1 <- ggplot(train_long, aes(x = Value, y = Strength)) +
  geom_point(alpha = 0.35, size = 1.2, color = "#2c7bb6") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#d7191c", linewidth = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#1b9e77", linetype = "dashed", linewidth = 0.85) +
  facet_wrap(~ Predictor, scales = "free_x", ncol = 4) +
  theme_minimal(base_size = 11) +
  labs(
    title = "Strength vs. Each Explanatory Variable (Red: Linear Fit; Green Dashed: LOESS)",
    x = "Predictor Value",
    y = "Compressive Strength (MPa)"
  )
ggsave(file.path("output", "figures", "fig01_eda_scatterplots.png"),
       plot = fig1, width = 10, height = 6.5, dpi = 300, bg = "white")

# Figure 2: Pairwise Correlation Matrix Heatmap (Training Subsample)
cor_all <- cor(train_data[, colnames(concrete)])
cor_df  <- as.data.frame(as.table(cor_all))
colnames(cor_df) <- c("Var1", "Var2", "Correlation")

fig2 <- ggplot(cor_df, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Correlation)), size = 3.2) +
  scale_fill_gradient2(low = "#2c7bb6", mid = "white", high = "#d7191c", midpoint = 0, limits = c(-1, 1)) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.title = element_blank()) +
  labs(fill = "r", title = "Correlation Matrix of Concrete Mixture Variables (Training Subsample)")
ggsave(file.path("output", "figures", "fig02_correlation_heatmap.png"),
       plot = fig2, width = 8, height = 6.2, dpi = 300, bg = "white")

# ==============================================================================
# PART II: Initial Linear Regression Model (Tables 4-5)
# ==============================================================================
init_model <- lm(
  Strength ~ Cement + Slag + FlyAsh + Water +
    Superplasticizer + CoarseAgg + FineAgg + Age,
  data = train_data
)
init_sum  <- summary(init_model)
init_coef <- coef(init_sum)
init_ci   <- confint(init_model, level = 0.95)
f_init    <- init_sum$fstatistic
p_init    <- pf(f_init[1], f_init[2], f_init[3], lower.tail = FALSE)

# Table 4: Initial OLS Parameter Estimates
table4_init_coef <- data.frame(
  Term       = rownames(init_coef),
  Estimate   = round(init_coef[, 1], 4),
  Std_Error  = round(init_coef[, 2], 4),
  CI_95_Low  = round(init_ci[, 1], 4),
  CI_95_High = round(init_ci[, 2], 4),
  t_value    = round(init_coef[, 3], 3),
  p_value    = fmt_p(init_coef[, 4]),
  row.names  = NULL
)
write.csv(table4_init_coef, file.path("output", "tables", "table04_initial_ols_coefficients.csv"), row.names = FALSE)
save_table_png(table4_init_coef, file.path("output", "tables", "table04_initial_ols_coefficients.png"),
               title = "Table 4: Initial OLS Parameter Estimates (Training Subsample, n = 515)")

# Table 5: Initial Model Overall Goodness-of-Fit
table5_init_fit <- data.frame(
  Metric = c(
    "Multiple R-squared",
    "Adjusted R-squared",
    "Residual Standard Error (MPa)",
    "Residual Degrees of Freedom",
    "Overall F-statistic",
    "Overall F p-value"
  ),
  Value = c(
    sprintf("%.4f", init_sum$r.squared),
    sprintf("%.4f", init_sum$adj.r.squared),
    sprintf("%.4f", init_sum$sigma),
    sprintf("%d", init_sum$df[2]),
    sprintf("%.2f (df1 = %d, df2 = %d)", f_init[1], f_init[2], f_init[3]),
    fmt_p(p_init)
  )
)
write.csv(table5_init_fit, file.path("output", "tables", "table05_initial_ols_fit.csv"), row.names = FALSE)
save_table_png(table5_init_fit, file.path("output", "tables", "table05_initial_ols_fit.png"),
               title = "Table 5: Overall Goodness-of-Fit Summary of Initial OLS Model")

# ==============================================================================
# PART III: Diagnostics I - Unusual and Influential Observations (Tables 6-8, Fig 3)
# ==============================================================================
p_params <- length(coef(init_model)) # 9 parameters (intercept + 8 slopes)

stud_resid <- rstudent(init_model)
hat_vals   <- hatvalues(init_model)
cooks_d    <- cooks.distance(init_model)
dffits_val <- dffits(init_model)
dfbetas_m  <- dfbetas(init_model)

# Standard diagnostic cutoffs
bonf_crit  <- qt(1 - 0.05 / (2 * n_train), df = n_train - p_params - 1)
lev_2p     <- 2 * p_params / n_train
lev_3p     <- 3 * p_params / n_train
cook_4n    <- 4 / n_train
dffits_cut <- 2 * sqrt(p_params / n_train)
dfbeta_cut <- 2 / sqrt(n_train)

# Table 6: Diagnostic Thresholds & Flagged Observation Counts
table6_diag1_summary <- data.frame(
  Diagnostic_Measure = c(
    "Externally Studentized Residuals |t_i| > 3",
    "Bonferroni Outlier Cutoff |t_i| > t_{0.05/(2n)}",
    "Moderate Leverage h_ii > 2p/n",
    "High Leverage h_ii > 3p/n",
    "Cook's Distance D_i > 4/n",
    "Cook's Distance D_i > 0.5 (Major Influence)",
    "DFFITS |DFFITS_i| > 2*sqrt(p/n)",
    "Any |DFBETAS_ij| > 2/sqrt(n)"
  ),
  Threshold = c(
    "3.0000",
    sprintf("%.4f", bonf_crit),
    sprintf("%.4f", lev_2p),
    sprintf("%.4f", lev_3p),
    sprintf("%.4f", cook_4n),
    "0.5000",
    sprintf("%.4f", dffits_cut),
    sprintf("%.4f", dfbeta_cut)
  ),
  Flagged_Count = c(
    sum(abs(stud_resid) > 3),
    sum(abs(stud_resid) > bonf_crit),
    sum(hat_vals > lev_2p),
    sum(hat_vals > lev_3p),
    sum(cooks_d > cook_4n),
    sum(cooks_d > 0.5),
    sum(abs(dffits_val) > dffits_cut),
    sum(apply(abs(dfbetas_m) > dfbeta_cut, 1, any))
  ),
  Percent_of_Train = sprintf("%.2f%%", 100 * c(
    sum(abs(stud_resid) > 3),
    sum(abs(stud_resid) > bonf_crit),
    sum(hat_vals > lev_2p),
    sum(hat_vals > lev_3p),
    sum(cooks_d > cook_4n),
    sum(cooks_d > 0.5),
    sum(abs(dffits_val) > dffits_cut),
    sum(apply(abs(dfbetas_m) > dfbeta_cut, 1, any))
  ) / n_train)
)
write.csv(table6_diag1_summary, file.path("output", "tables", "table06_influence_thresholds.csv"), row.names = FALSE)
save_table_png(table6_diag1_summary, file.path("output", "tables", "table06_influence_thresholds.png"),
               title = "Table 6: Outlier, Leverage, and Influence Diagnostic Counts (n = 515)")

# Table 7: Top 10 Most Influential Observations Ranked by Cook's Distance
diag_df <- data.frame(
  Train_Row  = seq_len(n_train),
  Orig_ID    = train_idx,
  Strength   = train_data$Strength,
  Fitted     = round(fitted(init_model), 2),
  Stud_Resid = round(stud_resid, 3),
  Leverage   = round(hat_vals, 4),
  Cooks_D    = round(cooks_d, 5),
  DFFITS     = round(dffits_val, 3),
  Max_DFBETA = round(apply(abs(dfbetas_m), 1, max), 3)
)

table7_top_cooks <- diag_df %>%
  arrange(desc(Cooks_D)) %>%
  slice_head(n = 10) %>%
  as.data.frame()

write.csv(table7_top_cooks, file.path("output", "tables", "table07_top10_cooks_distance.csv"), row.names = FALSE)
save_table_png(table7_top_cooks, file.path("output", "tables", "table07_top10_cooks_distance.png"),
               title = "Table 7: Top 10 Most Influential Observations Ranked by Cook's Distance")

# Figure 3: 4-Panel Unusual & Influential Observations Diagnostic Plot
png(file.path("output", "figures", "fig03_influence_diagnostics.png"), width = 2200, height = 1600, res = 220)
par(mfrow = c(2, 2), mar = c(4.3, 4.3, 2.8, 1.2))

# Panel 1: Studentized Residuals vs Index
plot(seq_len(n_train), stud_resid, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.6),
     xlab = "Training Observation Index", ylab = "Externally Studentized Residual",
     main = "Externally Studentized Residuals")
abline(h = c(-3, 0, 3), col = c("#d7191c", "gray40", "#d7191c"), lty = c(2, 1, 2), lwd = 1.5)

# Panel 2: Hat Values (Leverage)
plot(seq_len(n_train), hat_vals, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.6),
     xlab = "Training Observation Index", ylab = "Hat Value (h_ii)",
     main = "Leverage Values (Hat Diagonal)")
abline(h = c(lev_2p, lev_3p), col = c("#fdae61", "#d7191c"), lty = 2, lwd = 1.6)
legend("topright", legend = c("2p/n", "3p/n"), col = c("#fdae61", "#d7191c"), lty = 2, lwd = 1.6, bty = "n")

# Panel 3: Cook's Distance
plot(seq_len(n_train), cooks_d, type = "h", col = "#2c7bb6", lwd = 1.2,
     xlab = "Training Observation Index", ylab = "Cook's Distance",
     main = "Cook's Distance (Cutoff = 4/n)")
abline(h = cook_4n, col = "#d7191c", lty = 2, lwd = 1.6)

# Panel 4: Bubble Plot (Studentized Residuals vs Leverage, sized by Cook's D)
symbols(hat_vals, stud_resid, circles = sqrt(cooks_d), inches = 0.22,
        fg = "#2c7bb6", bg = adjustcolor("#2c7bb6", 0.35),
        xlab = "Leverage (h_ii)", ylab = "Studentized Residual",
        main = "Influence Bubble Plot (Area ~ Cook's D)")
abline(h = c(-2, 0, 2), v = c(lev_2p, lev_3p), col = "gray60", lty = 3)

dev.off()

# Table 8: Sensitivity Analysis (Full Training OLS vs. Excluding High Cook's D > 4/n)
keep_non_infl <- which(cooks_d <= cook_4n)
init_no_infl  <- lm(
  Strength ~ Cement + Slag + FlyAsh + Water +
    Superplasticizer + CoarseAgg + FineAgg + Age,
  data = train_data[keep_non_infl, ]
)
coef_full_v <- coef(init_model)
coef_trim_v <- coef(init_no_infl)
pct_change  <- ifelse(abs(coef_full_v) > 1e-8, 100 * (coef_trim_v - coef_full_v) / abs(coef_full_v), NA)

table8_infl_sensitivity <- data.frame(
  Term           = names(coef_full_v),
  Full_Train_Est = round(coef_full_v, 4),
  Trimmed_Est    = round(coef_trim_v, 4),
  Abs_Diff       = round(coef_trim_v - coef_full_v, 4),
  Pct_Change     = round(pct_change, 2),
  Same_Sign      = sign(coef_full_v) == sign(coef_trim_v),
  row.names      = NULL
)
write.csv(table8_infl_sensitivity, file.path("output", "tables", "table08_influence_sensitivity.csv"), row.names = FALSE)
save_table_png(table8_infl_sensitivity, file.path("output", "tables", "table08_influence_sensitivity.png"),
               title = sprintf("Table 8: OLS Sensitivity Check (n = 515 vs. n = %d with Cook's D <= 4/n)", length(keep_non_infl)))

# ==============================================================================
# PART IV: Diagnostics II - Non-Normality, Heteroscedasticity, Nonlinearity (Tables 9-10, Figs 4-6)
# ==============================================================================
res_init <- residuals(init_model)
fit_init <- fitted(init_model)

# Formal diagnostic tests before respecification
sw_init    <- shapiro.test(res_init)
bp_init    <- lmtest::bptest(init_model)
reset_init <- lmtest::resettest(init_model, power = 2:3, type = "fitted")

# Figure 4: 4-Panel Classical Assumption Diagnostics (Initial Linear Model)
png(file.path("output", "figures", "fig04_initial_assumption_diagnostics.png"), width = 2200, height = 1600, res = 220)
par(mfrow = c(2, 2), mar = c(4.3, 4.3, 2.8, 1.2))

# Panel 1: Residuals vs Fitted + LOESS
plot(fit_init, res_init, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.55),
     xlab = "Fitted Values (MPa)", ylab = "Residuals (MPa)",
     main = "Residuals vs. Fitted (Initial Model)")
abline(h = 0, col = "#d7191c", lty = 2, lwd = 1.6)
lines(lowess(fit_init, res_init), col = "#1b9e77", lwd = 2)

# Panel 2: Normal Q-Q Plot
qqnorm(res_init, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.55),
       main = "Normal Q-Q Plot (Initial Model)")
qqline(res_init, col = "#d7191c", lwd = 1.8)

# Panel 3: Spread-Level Plot (sqrt(|Standardized Residuals|) vs Fitted)
std_res_init <- rstandard(init_model)
plot(fit_init, sqrt(abs(std_res_init)), pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.55),
     xlab = "Fitted Values (MPa)", ylab = expression(sqrt("|Standardized Residuals|")),
     main = "Scale-Location (Spread-Level) Plot")
lines(lowess(fit_init, sqrt(abs(std_res_init))), col = "#d7191c", lwd = 2)

# Panel 4: Histogram of Residuals with Normal Density Overlay
hist(res_init, breaks = 25, probability = TRUE, col = adjustcolor("#2c7bb6", 0.6), border = "white",
     xlab = "Residuals (MPa)", main = "Residual Distribution vs. Normal Curve")
curve(dnorm(x, mean = mean(res_init), sd = sd(res_init)), add = TRUE, col = "#d7191c", lwd = 2)

dev.off()

# Figure 5: Component-Plus-Residual (Partial Residual) Plots for All 8 Predictors
png(file.path("output", "figures", "fig05_cr_plots_initial.png"), width = 2400, height = 1400, res = 220)
car::crPlots(
  init_model,
  layout  = c(2, 4),
  pch     = 19,
  cex     = 0.6,
  col     = adjustcolor("#2c7bb6", 0.5),
  regLine = list(col = "#d7191c", lwd = 2),
  smooth  = list(col.smooth = "#1b9e77", col.spread = NA, lwd.smooth = 2),
  main    = "Component-Plus-Residual (CR) Plots: Initial Linear Model"
)
dev.off()

# Remedial Respecification: Replace linear Age with log(Age) + HC3 Robust Standard Errors
logage_model <- lm(
  Strength ~ Cement + Slag + FlyAsh + Water +
    Superplasticizer + CoarseAgg + FineAgg + logAge,
  data = train_data
)
logage_sum <- summary(logage_model)
res_logage <- residuals(logage_model)
fit_logage <- fitted(logage_model)

sw_logage    <- shapiro.test(res_logage)
bp_logage    <- lmtest::bptest(logage_model)
reset_logage <- lmtest::resettest(logage_model, power = 2:3, type = "fitted")

# Table 9: Diagnostic Test Comparison (Initial Linear Age vs. Respecified log(Age))
table9_diag_comparison <- data.frame(
  Metric_or_Test = c(
    "Multiple R-squared",
    "Adjusted R-squared",
    "Residual Standard Error (MPa)",
    "AIC",
    "BIC",
    "Shapiro-Wilk Normality W (p-value)",
    "Breusch-Pagan Heteroscedasticity BP (p-value)",
    "Ramsey RESET Nonlinearity F (p-value)"
  ),
  Initial_Linear_Age = c(
    sprintf("%.4f", init_sum$r.squared),
    sprintf("%.4f", init_sum$adj.r.squared),
    sprintf("%.4f", init_sum$sigma),
    sprintf("%.2f", AIC(init_model)),
    sprintf("%.2f", BIC(init_model)),
    sprintf("%.4f (%s)", sw_init$statistic, fmt_p(sw_init$p.value)),
    sprintf("%.2f (%s)", bp_init$statistic, fmt_p(bp_init$p.value)),
    sprintf("%.2f (%s)", reset_init$statistic, fmt_p(reset_init$p.value))
  ),
  Respecified_logAge = c(
    sprintf("%.4f", logage_sum$r.squared),
    sprintf("%.4f", logage_sum$adj.r.squared),
    sprintf("%.4f", logage_sum$sigma),
    sprintf("%.2f", AIC(logage_model)),
    sprintf("%.2f", BIC(logage_model)),
    sprintf("%.4f (%s)", sw_logage$statistic, fmt_p(sw_logage$p.value)),
    sprintf("%.2f (%s)", bp_logage$statistic, fmt_p(bp_logage$p.value)),
    sprintf("%.2f (%s)", reset_logage$statistic, fmt_p(reset_logage$p.value))
  )
)
write.csv(table9_diag_comparison, file.path("output", "tables", "table09_diagnostic_before_after.csv"), row.names = FALSE)
save_table_png(table9_diag_comparison, file.path("output", "tables", "table09_diagnostic_before_after.png"),
               title = "Table 9: Diagnostic Comparison Before (Linear Age) vs. After (log(Age)) Respecification")

# Table 10: Conventional OLS vs. Heteroscedasticity-Consistent (HC3) Standard Errors (logAge Model)
hc3_cov  <- sandwich::vcovHC(logage_model, type = "HC3")
hc3_test <- lmtest::coeftest(logage_model, vcov. = hc3_cov)
ols_c    <- coef(logage_sum)

table10_hc3 <- data.frame(
  Term      = rownames(ols_c),
  Estimate  = round(ols_c[, 1], 4),
  OLS_SE    = round(ols_c[, 2], 4),
  OLS_p     = fmt_p(ols_c[, 4]),
  HC3_SE    = round(hc3_test[, 2], 4),
  HC3_t     = round(hc3_test[, 3], 3),
  HC3_p     = fmt_p(hc3_test[, 4]),
  row.names = NULL
)
write.csv(table10_hc3, file.path("output", "tables", "table10_ols_vs_hc3_se.csv"), row.names = FALSE)
save_table_png(table10_hc3, file.path("output", "tables", "table10_ols_vs_hc3_se.png"),
               title = "Table 10: Conventional OLS vs. HC3 Robust Standard Errors (log(Age) Full Model)")

# Figure 6: Before vs. After Respecification Diagnostics (Residuals vs Fitted & Q-Q)
png(file.path("output", "figures", "fig06_before_after_diagnostics.png"), width = 2200, height = 1600, res = 220)
par(mfrow = c(2, 2), mar = c(4.3, 4.3, 2.8, 1.2))

plot(fit_init, res_init, pch = 19, cex = 0.65, col = adjustcolor("#d7191c", 0.5),
     xlab = "Fitted Values (MPa)", ylab = "Residuals (MPa)",
     main = "Before: Residuals vs. Fitted (Linear Age)")
abline(h = 0, lty = 2)
lines(lowess(fit_init, res_init), col = "#2c7bb6", lwd = 2)

plot(fit_logage, res_logage, pch = 19, cex = 0.65, col = adjustcolor("#1b9e77", 0.5),
     xlab = "Fitted Values (MPa)", ylab = "Residuals (MPa)",
     main = "After: Residuals vs. Fitted (log(Age))")
abline(h = 0, lty = 2)
lines(lowess(fit_logage, res_logage), col = "#2c7bb6", lwd = 2)

qqnorm(res_init, pch = 19, cex = 0.65, col = adjustcolor("#d7191c", 0.5),
       main = "Before: Normal Q-Q (Linear Age)")
qqline(res_init, col = "#2c7bb6", lwd = 1.8)

qqnorm(res_logage, pch = 19, cex = 0.65, col = adjustcolor("#1b9e77", 0.5),
       main = "After: Normal Q-Q (log(Age))")
qqline(res_logage, col = "#2c7bb6", lwd = 1.8)

dev.off()

# ==============================================================================
# PART V: Diagnostics III - Collinearity (Tables 11-12)
# ==============================================================================
vif_init   <- car::vif(init_model)
vif_logage <- car::vif(logage_model)

# Scaled design matrix eigenvalues and condition indices (Belsley-Kuh-Welsch)
X_scaled <- scale(model.matrix(logage_model)[, -1], center = TRUE, scale = TRUE)
svd_X    <- svd(X_scaled)
eigen_v  <- svd_X$d^2
cond_idx <- sqrt(max(eigen_v) / eigen_v)
cond_num <- max(cond_idx)

# Variance-Decomposition Proportions (VDP)
Phi     <- sweep(svd_X$v^2, 2, eigen_v, "/")
vdp_mat <- prop.table(Phi, margin = 1)
rownames(vdp_mat) <- colnames(X_scaled)

# Table 11: Variance Inflation Factors (VIF) & Tolerance
table11_vif <- data.frame(
  Predictor         = c(predictors[1:7], "Age / log(Age)"),
  VIF_Linear_Age    = round(as.numeric(vif_init), 3),
  VIF_logAge_Model  = round(as.numeric(vif_logage), 3),
  Tolerance_logAge  = round(1 / as.numeric(vif_logage), 4),
  R2_with_Others    = round(1 - 1 / as.numeric(vif_logage), 4),
  Collinearity_Flag = ifelse(as.numeric(vif_logage) >= 10, "Serious (>= 10)",
                             ifelse(as.numeric(vif_logage) >= 5, "Moderate (5-10)", "Acceptable (< 5)"))
)
write.csv(table11_vif, file.path("output", "tables", "table11_vif_collinearity.csv"), row.names = FALSE)
save_table_png(table11_vif, file.path("output", "tables", "table11_vif_collinearity.png"),
               title = "Table 11: Variance Inflation Factors (VIF) and Tolerance Across Predictors")

# Table 12: Eigenvalues, Condition Indices, and Variance-Decomposition Proportions
table12_cond <- cbind(
  data.frame(
    Component       = paste0("PC", seq_along(eigen_v)),
    Eigenvalue      = round(eigen_v, 4),
    Condition_Index = round(cond_idx, 2)
  ),
  round(t(vdp_mat), 3)
)
write.csv(table12_cond, file.path("output", "tables", "table12_condition_indices_vdp.csv"), row.names = FALSE)
save_table_png(table12_cond, file.path("output", "tables", "table12_condition_indices_vdp.png"),
               title = sprintf("Table 12: Eigenvalues, Condition Indices (Max kappa = %.2f), and VDP", cond_num))

# ==============================================================================
# PART VI: Model Selection (Tables 13-16, Fig 7)
# ==============================================================================
predictors_log <- c(
  "Cement", "Slag", "FlyAsh", "Water",
  "Superplasticizer", "CoarseAgg", "FineAgg", "logAge"
)
pred_abbr_log <- c(
  Cement = "Cem", Slag = "Slag", FlyAsh = "FA", Water = "Wat",
  Superplasticizer = "SP", CoarseAgg = "CA", FineAgg = "FAg", logAge = "logAge"
)

sigma2_full_log <- logage_sum$sigma^2
subset_grid     <- expand.grid(rep(list(c(0, 1)), 8))

enumerate_family <- function(pred_vec, abbr_vec, family_label, sigma2_ref) {
  colnames(subset_grid) <- pred_vec
  out <- vector("list", nrow(subset_grid))
  for (i in seq_len(nrow(subset_grid))) {
    sel <- pred_vec[as.logical(unlist(subset_grid[i, ]))]
    k <- length(sel)
    p <- k + 1
    K <- k + 2
    
    if (k == 0) {
      f_str <- "Strength ~ 1"
      p_str <- "(Intercept only)"
      s_str <- "(Intercept)"
    } else {
      f_str <- paste("Strength ~", paste(sel, collapse = " + "))
      p_str <- paste(sel, collapse = ", ")
      s_str <- paste(abbr_vec[sel], collapse = ", ")
    }
    
    fit <- lm(as.formula(f_str), data = train_data)
    sf  <- summary(fit)
    e   <- residuals(fit)
    h   <- hatvalues(fit)
    rss <- sum(e^2)
    
    aic_v  <- AIC(fit)
    aicc_v <- aic_v + (2 * K * (K + 1)) / (n_train - K - 1)
    bic_v  <- BIC(fit)
    cp_v   <- (rss / sigma2_ref) - (n_train - 2 * p)
    loocv  <- mean((e / (1 - h))^2)
    gcv    <- (rss / n_train) / (1 - p / n_train)^2
    
    out[[i]] <- data.frame(
      Family     = family_label,
      Size_k     = k,
      p_param    = p,
      Predictors = p_str,
      Pred_Short = s_str,
      Formula    = f_str,
      RSS        = rss,
      R2         = sf$r.squared,
      Adj_R2     = sf$adj.r.squared,
      Cp         = cp_v,
      AIC        = aic_v,
      AICc       = aicc_v,
      BIC        = bic_v,
      LOOCV_MSE  = loocv,
      GCV        = gcv,
      stringsAsFactors = FALSE
    )
  }
  bind_rows(out)
}

models_lin <- enumerate_family(predictors, pred_abbr, "Linear Age", init_sum$sigma^2)
models_log <- enumerate_family(predictors_log, pred_abbr_log, "log(Age)", sigma2_full_log)

# Table 13: Best Linear-Age vs. Best log(Age) Full & BIC-Selected Models
best_lin_bic <- models_lin %>% slice_min(BIC, n = 1, with_ties = FALSE)
best_log_bic <- models_log %>% slice_min(BIC, n = 1, with_ties = FALSE)

table13_family_comp <- bind_rows(
  models_lin %>% filter(Size_k == 8) %>% mutate(Specification = "Full Model (Linear Age)"),
  best_lin_bic %>% mutate(Specification = "Best BIC (Linear Age)"),
  models_log %>% filter(Size_k == 8) %>% mutate(Specification = "Full Model (log(Age))"),
  best_log_bic %>% mutate(Specification = "Best BIC (log(Age))")
) %>%
  select(Specification, k = Size_k, Adj_R2, Cp, AIC, AICc, BIC, LOOCV_MSE, GCV, Predictors = Pred_Short) %>%
  as.data.frame()

write.csv(table13_family_comp, file.path("output", "tables", "table13_family_comparison.csv"), row.names = FALSE)
save_table_png(table13_family_comp, file.path("output", "tables", "table13_family_comparison.png"),
               title = "Table 13: Model Selection Across Linear-Age vs. Respecified log(Age) Families")

# Focus all-subsets analysis on the statistically adequate log(Age) candidate family (256 subsets)
all_models <- models_log %>%
  mutate(
    Model_ID  = row_number(),
    Delta_BIC = BIC - min(BIC)
  ) %>%
  arrange(BIC)

write.csv(all_models, file.path("output", "tables", "all_subsets_256_logAge_models.csv"), row.names = FALSE)

best_adjr2 <- all_models %>% slice_max(Adj_R2, n = 1, with_ties = FALSE)
best_cp    <- all_models %>% slice_min(Cp, n = 1, with_ties = FALSE)
best_aic   <- all_models %>% slice_min(AIC, n = 1, with_ties = FALSE)
best_aicc  <- all_models %>% slice_min(AICc, n = 1, with_ties = FALSE)
best_bic   <- all_models %>% slice_min(BIC, n = 1, with_ties = FALSE)
best_loocv <- all_models %>% slice_min(LOOCV_MSE, n = 1, with_ties = FALSE)
best_gcv   <- all_models %>% slice_min(GCV, n = 1, with_ties = FALSE)

# Table 14: Preferred Candidate Models Across Selection Criteria (log(Age) Family)
table14_criteria <- bind_rows(
  best_adjr2 %>% mutate(Criterion = "Adjusted R^2",    Goal = "Maximize"),
  best_cp    %>% mutate(Criterion = "Mallows' Cp",     Goal = "Minimize"),
  best_loocv %>% mutate(Criterion = "LOOCV (PRESS/n)", Goal = "Minimize"),
  best_gcv   %>% mutate(Criterion = "GCV",             Goal = "Minimize"),
  best_aic   %>% mutate(Criterion = "AIC",             Goal = "Minimize"),
  best_aicc  %>% mutate(Criterion = "AICc",            Goal = "Minimize"),
  best_bic   %>% mutate(Criterion = "BIC",             Goal = "Minimize")
) %>%
  select(Criterion, Goal, k = Size_k, Adj_R2, Cp, LOOCV_MSE, GCV, AIC, BIC, Predictors = Pred_Short) %>%
  as.data.frame()

write.csv(table14_criteria, file.path("output", "tables", "table14_selection_criteria_comparison.csv"), row.names = FALSE)
save_table_png(table14_criteria, file.path("output", "tables", "table14_selection_criteria_comparison.png"),
               title = "Table 14: Preferred Candidate Models Across Seven Selection Criteria (Training Set)")

# Table 15: Best-Performing Model (Lowest BIC) by Model Size k = 0 to 8
best_by_size <- all_models %>%
  group_by(Size_k) %>%
  slice_min(BIC, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(Size_k)

table15_by_size <- best_by_size %>%
  select(Size_k, Best_Predictors = Pred_Short, R2, Adj_R2, Cp, LOOCV_MSE, BIC, Delta_BIC) %>%
  as.data.frame()

write.csv(table15_by_size, file.path("output", "tables", "table15_best_by_size.csv"), row.names = FALSE)
save_table_png(table15_by_size, file.path("output", "tables", "table15_best_by_size.png"),
               title = "Table 15: Lowest-BIC Model for Each Model Size k = 0 to 8 (log(Age) Family)")

# Figure 7: Minimum BIC & AIC Across Model Sizes k = 0 to 8
fig7_df <- best_by_size %>%
  select(Size_k, BIC, AIC) %>%
  pivot_longer(-Size_k, names_to = "Criterion", values_to = "Value")

fig7 <- ggplot(fig7_df, aes(x = Size_k, y = Value, color = Criterion)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 0:8) +
  scale_color_manual(values = c("AIC" = "#1b9e77", "BIC" = "#2c7bb6")) +
  theme_minimal(base_size = 11) +
  labs(
    title = "Best AIC and BIC Across Model Sizes (k = 0 to 8)",
    subtitle = "BIC penalizes complexity more strongly (ln(515) = 6.24 vs. 2 per parameter)",
    x = "Model Size (Number of Predictors, k)",
    y = "Information Criterion Value"
  )
ggsave(file.path("output", "figures", "fig07_bic_aic_by_size.png"),
       plot = fig7, width = 7.8, height = 4.6, dpi = 300, bg = "white")

# Table 16: Top 10 Candidate Models Ranked by BIC + 10-Fold CV MSE
set.seed(1205)
K_folds <- 10
fold_id <- sample(rep(seq_len(K_folds), length.out = n_train))

occam_models <- all_models %>% filter(Delta_BIC <= 6)
top_n_show   <- max(10, nrow(occam_models))
top_cand     <- all_models %>% slice_head(n = top_n_show)

cv10_vec <- numeric(nrow(top_cand))
for (i in seq_len(nrow(top_cand))) {
  f_i <- as.formula(top_cand$Formula[i])
  sq_err <- numeric(n_train)
  for (f in seq_len(K_folds)) {
    fit_f <- lm(f_i, data = train_data[fold_id != f, ])
    sq_err[fold_id == f] <- (train_data$Strength[fold_id == f] - predict(fit_f, newdata = train_data[fold_id == f, ]))^2
  }
  cv10_vec[i] <- mean(sq_err)
}

table16_top_models <- top_cand %>%
  mutate(
    CV10_MSE = round(cv10_vec, 3),
    Evidence_Tier = case_when(
      Delta_BIC == 0 ~ "Best BIC",
      Delta_BIC <= 2 ~ "Competing (<= 2)",
      Delta_BIC <= 6 ~ "Occam's Window (<= 6)",
      TRUE           ~ "Weak (> 6)"
    )
  ) %>%
  select(k = Size_k, Predictors = Pred_Short, Adj_R2, LOOCV_MSE, CV10_MSE, BIC, Delta_BIC, Evidence_Tier) %>%
  as.data.frame()

write.csv(table16_top_models, file.path("output", "tables", "table16_top_bic_models.csv"), row.names = FALSE)
save_table_png(table16_top_models, file.path("output", "tables", "table16_top_bic_models.png"),
               title = "Table 16: Top Candidate Models Ranked by BIC with Cross-Validation Metrics")

# ==============================================================================
# PART VII: Model Averaging (Tables 17-19, Figs 8-9)
# ==============================================================================
bma_models <- occam_models %>%
  mutate(
    Raw_Weight  = exp(-0.5 * Delta_BIC),
    Post_Weight = Raw_Weight / sum(Raw_Weight)
  )

# Table 17: Occam's Window Models & Posterior Model Weights
table17_bma_weights <- bma_models %>%
  select(k = Size_k, Predictors = Pred_Short, BIC, Delta_BIC, Posterior_Weight = Post_Weight) %>%
  as.data.frame()

write.csv(table17_bma_weights, file.path("output", "tables", "table17_bma_occams_window.csv"), row.names = FALSE)
save_table_png(table17_bma_weights, file.path("output", "tables", "table17_bma_occams_window.png"),
               title = "Table 17: Retained Models in Occam's Window (Delta BIC <= 6) & Posterior Weights")

n_bma     <- nrow(bma_models)
all_terms <- c("(Intercept)", predictors_log)

coef_mat <- matrix(0, nrow = n_bma, ncol = length(all_terms), dimnames = list(NULL, all_terms))
var_mat  <- matrix(0, nrow = n_bma, ncol = length(all_terms), dimnames = list(NULL, all_terms))
inc_mat  <- matrix(0, nrow = n_bma, ncol = length(all_terms), dimnames = list(NULL, all_terms))
pred_mat <- matrix(0, nrow = n_train, ncol = n_bma)

for (j in seq_len(n_bma)) {
  fit_j   <- lm(as.formula(bma_models$Formula[j]), data = train_data)
  s_j     <- summary(fit_j)$coefficients
  terms_j <- rownames(s_j)
  
  coef_mat[j, terms_j] <- s_j[, "Estimate"]
  var_mat[j, terms_j]  <- s_j[, "Std. Error"]^2
  inc_mat[j, terms_j]  <- 1
  pred_mat[, j]        <- predict(fit_j, newdata = train_data)
}

w             <- bma_models$Post_Weight
pip           <- as.numeric(crossprod(w, inc_mat))
bma_beta      <- as.numeric(crossprod(w, coef_mat))
bma_var       <- sapply(seq_along(all_terms), function(m) {
  sum(w * (var_mat[, m] + (coef_mat[, m] - bma_beta[m])^2))
})
bma_se        <- sqrt(bma_var)
bma_cond_beta <- ifelse(pip > 0, bma_beta / pip, 0)

best_bic_fit   <- lm(as.formula(best_bic$Formula), data = train_data)
best_bic_coefs <- setNames(rep(0, length(all_terms)), all_terms)
best_bic_coefs[names(coef(best_bic_fit))] <- coef(best_bic_fit)

# Table 18: Posterior Inclusion Probabilities (PIP) & BMA Coefficient Estimates
table18_bma_pip <- data.frame(
  Term         = all_terms,
  PIP          = pip,
  BMA_Est      = bma_beta,
  BMA_SE       = bma_se,
  Cond_Est     = bma_cond_beta,
  Best_BIC_Est = as.numeric(best_bic_coefs),
  row.names    = NULL
)
write.csv(table18_bma_pip, file.path("output", "tables", "table18_bma_pip_estimates.csv"), row.names = FALSE)
save_table_png(table18_bma_pip, file.path("output", "tables", "table18_bma_pip_estimates.png"),
               title = "Table 18: Posterior Inclusion Probabilities (PIP) and BMA Parameter Estimates")

# Figure 8: Posterior Inclusion Probabilities (PIP) Bar Plot
pip_plot_df <- table18_bma_pip %>%
  filter(Term != "(Intercept)") %>%
  arrange(PIP) %>%
  mutate(Term = factor(Term, levels = Term))

fig8 <- ggplot(pip_plot_df, aes(x = Term, y = PIP)) +
  geom_col(fill = "#2c7bb6", width = 0.65) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "#d7191c") +
  geom_text(aes(label = sprintf("%.3f", PIP)), hjust = -0.15, size = 3.5) +
  coord_flip() +
  ylim(0, 1.12) +
  theme_minimal(base_size = 11) +
  labs(
    title = "Posterior Inclusion Probabilities (PIP) Under BIC-Based BMA",
    subtitle = "Dashed line marks PIP = 0.50 (median probability model threshold)",
    x = NULL,
    y = "Posterior Inclusion Probability (PIP)"
  )
ggsave(file.path("output", "figures", "fig08_bma_pip.png"),
       plot = fig8, width = 7.5, height = 4.5, dpi = 300, bg = "white")

# Table 19: BMA Predictions vs. Single Best BIC Predictions (Training Set)
bma_pred      <- as.numeric(pred_mat %*% w)
best_bic_pred <- predict(best_bic_fit, newdata = train_data)
pred_diff     <- bma_pred - best_bic_pred

table19_bma_pred <- data.frame(
  Metric = c(
    "Training RMSE - Single Best BIC Model (MPa)",
    "Training RMSE - BMA (MPa)",
    "Correlation Between BMA & Best BIC Predictions",
    "Mean Absolute Difference |BMA - Best BIC| (MPa)",
    "Maximum Absolute Difference |BMA - Best BIC| (MPa)"
  ),
  Value = c(
    sqrt(mean((train_data$Strength - best_bic_pred)^2)),
    sqrt(mean((train_data$Strength - bma_pred)^2)),
    cor(bma_pred, best_bic_pred),
    mean(abs(pred_diff)),
    max(abs(pred_diff))
  )
)
write.csv(table19_bma_pred, file.path("output", "tables", "table19_bma_prediction_comparison.csv"), row.names = FALSE)
save_table_png(table19_bma_pred, file.path("output", "tables", "table19_bma_prediction_comparison.png"),
               title = "Table 19: Training-Set Prediction Comparison: BMA vs. Single Best BIC Model")

# Figure 9: BMA vs. Single Best BIC Predictions Scatterplot
fig9 <- ggplot(data.frame(Best_BIC = best_bic_pred, BMA = bma_pred), aes(x = Best_BIC, y = BMA)) +
  geom_point(alpha = 0.55, color = "#2c7bb6") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#d7191c", linewidth = 0.9) +
  theme_minimal(base_size = 11) +
  labs(
    title = "BMA Predictions vs. Single Best BIC Model Predictions",
    x = "Single Best BIC Predicted Strength (MPa)",
    y = "BMA Predicted Strength (MPa)"
  )
ggsave(file.path("output", "figures", "fig09_bma_vs_bestbic.png"),
       plot = fig9, width = 7, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# PART VIII: Model Validation (Tables 20-22, Fig 10)
# ==============================================================================
# Lock the minimum-BIC model from the respecified log(Age) family BEFORE inspecting val_data
locked_formula <- as.formula(best_bic$Formula)
cat("Locked Model Specification for Part VIII:", best_bic$Formula, "\n")

# Out-of-sample predictions using training-estimated model applied to untouched val_data
train_locked_fit <- lm(locked_formula, data = train_data)
val_oos_preds    <- predict(train_locked_fit, newdata = val_data)

oos_rmse <- sqrt(mean((val_data$Strength - val_oos_preds)^2))
oos_mae  <- mean(abs(val_data$Strength - val_oos_preds))
oos_r2   <- 1 - sum((val_data$Strength - val_oos_preds)^2) /
  sum((val_data$Strength - mean(val_data$Strength))^2)

# Confirmatory refit of the locked specification on the untouched validation subsample
val_conf_model <- lm(locked_formula, data = val_data)
val_sum        <- summary(val_conf_model)
val_coef       <- coef(val_sum)
val_ci         <- confint(val_conf_model, level = 0.95)
f_val          <- val_sum$fstatistic
p_val          <- pf(f_val[1], f_val[2], f_val[3], lower.tail = FALSE)

# Table 20: Out-of-Sample Predictive Performance & Confirmatory Fit Summary
table20_val_metrics <- data.frame(
  Metric = c(
    "Out-of-Sample Validation RMSE (MPa)",
    "Out-of-Sample Validation MAE (MPa)",
    "Out-of-Sample Validation R-squared",
    "Confirmatory Refit R-squared (n = 515)",
    "Confirmatory Refit Adjusted R-squared",
    "Confirmatory Refit RSE (MPa)",
    "Confirmatory Overall F-statistic (p-value)"
  ),
  Value = c(
    sprintf("%.4f", oos_rmse),
    sprintf("%.4f", oos_mae),
    sprintf("%.4f", oos_r2),
    sprintf("%.4f", val_sum$r.squared),
    sprintf("%.4f", val_sum$adj.r.squared),
    sprintf("%.4f", val_sum$sigma),
    sprintf("%.2f (%s)", f_val[1], fmt_p(p_val))
  )
)
write.csv(table20_val_metrics, file.path("output", "tables", "table20_validation_performance.csv"), row.names = FALSE)
save_table_png(table20_val_metrics, file.path("output", "tables", "table20_validation_performance.png"),
               title = "Table 20: Out-of-Sample Predictive Performance & Confirmatory Fit (n = 515)")

# Table 21: Confirmatory Refit Parameter Estimates & 95% CIs on Validation Subsample
table21_val_coef <- data.frame(
  Term       = rownames(val_coef),
  Estimate   = round(val_coef[, 1], 4),
  Std_Error  = round(val_coef[, 2], 4),
  CI_95_Low  = round(val_ci[, 1], 4),
  CI_95_High = round(val_ci[, 2], 4),
  t_value    = round(val_coef[, 3], 3),
  p_value    = fmt_p(val_coef[, 4]),
  row.names  = NULL
)
write.csv(table21_val_coef, file.path("output", "tables", "table21_confirmatory_coefficients.csv"), row.names = FALSE)
save_table_png(table21_val_coef, file.path("output", "tables", "table21_confirmatory_coefficients.png"),
               title = "Table 21: Confirmatory OLS Estimates on Untouched Validation Subsample (n = 515)")

# Table 22: Exploratory (Training) vs. Confirmatory (Validation) Parameter Stability
tr_locked_coef <- coef(summary(train_locked_fit))
table22_stability <- data.frame(
  Term       = rownames(tr_locked_coef),
  Train_Est  = round(tr_locked_coef[, 1], 4),
  Train_SE   = round(tr_locked_coef[, 2], 4),
  Val_Est    = round(val_coef[, 1], 4),
  Val_SE     = round(val_coef[, 2], 4),
  Difference = round(val_coef[, 1] - tr_locked_coef[, 1], 4),
  Val_p      = fmt_p(val_coef[, 4]),
  row.names  = NULL
)
write.csv(table22_stability, file.path("output", "tables", "table22_train_vs_val_stability.csv"), row.names = FALSE)
save_table_png(table22_stability, file.path("output", "tables", "table22_train_vs_val_stability.png"),
               title = "Table 22: Exploratory (Training) vs. Confirmatory (Validation) Parameter Stability")

# Figure 10: Validation Diagnostics (Observed vs Predicted, Residuals vs Fitted, Normal Q-Q)
png(file.path("output", "figures", "fig10_validation_diagnostics.png"), width = 2250, height = 900, res = 220)
par(mfrow = c(1, 3), mar = c(4.2, 4.2, 2.8, 1.0))

plot(val_oos_preds, val_data$Strength, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.55),
     xlab = "Predicted Strength (MPa)", ylab = "Observed Strength (MPa)",
     main = "Validation: Observed vs. Predicted")
abline(0, 1, col = "#d7191c", lwd = 2, lty = 2)

val_fit_v <- fitted(val_conf_model)
val_res_v <- residuals(val_conf_model)
plot(val_fit_v, val_res_v, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.55),
     xlab = "Fitted Values (MPa)", ylab = "Residuals (MPa)",
     main = "Validation: Residuals vs. Fitted")
abline(h = 0, col = "#d7191c", lwd = 1.5, lty = 2)
lines(lowess(val_fit_v, val_res_v), col = "#1b9e77", lwd = 2)

qqnorm(val_res_v, pch = 19, cex = 0.7, col = adjustcolor("#2c7bb6", 0.55),
       main = "Validation: Normal Q-Q Plot")
qqline(val_res_v, col = "#d7191c", lwd = 1.8)

dev.off()

# ==============================================================================
# PART IX: Polynomial Regression and Interaction Effects (Tables 23-26, Figs 11-12)
# ==============================================================================
# Two key predictors with physical & empirical curvature/synergy: Cement (X1) and Age (X2)
# Fit nested polynomial models on training subsample (honoring principle of marginality)

poly_m1_linear <- lm(Strength ~ Cement + Age, data = train_data)
poly_m2_quad   <- lm(Strength ~ Cement + Age + I(Cement^2) + I(Age^2), data = train_data)
poly_m3_cubic  <- lm(Strength ~ Cement + Age + I(Cement^2) + I(Age^2) + I(Age^3), data = train_data)
poly_m4_surf   <- lm(Strength ~ Cement + Age + I(Cement^2) + I(Age^2) + Cement:Age, data = train_data)

# Centered second-order response surface model (reduces nonessential polynomial collinearity)
poly_m4_centered <- lm(
  Strength ~ Cement_c + Age_c + I(Cement_c^2) + I(Age_c^2) + Cement_c:Age_c,
  data = train_data
)

# Table 23: Comparison of Nested Polynomial & Response-Surface Specifications
poly_models_list <- list(
  "M1: First-Order Linear (X1 + X2)"               = poly_m1_linear,
  "M2: Additive Quadratic (X1 + X2 + X1^2 + X2^2)" = poly_m2_quad,
  "M3: Cubic in Age (M2 + X2^3)"                   = poly_m3_cubic,
  "M4: Full Second-Order Surface (M2 + X1*X2)"     = poly_m4_surf
)

table23_poly_comp <- bind_rows(lapply(names(poly_models_list), function(nm) {
  m  <- poly_models_list[[nm]]
  sm <- summary(m)
  data.frame(
    Model      = nm,
    Parameters = length(coef(m)),
    R2         = round(sm$r.squared, 4),
    Adj_R2     = round(sm$adj.r.squared, 4),
    RSE_MPa    = round(sm$sigma, 4),
    AIC        = round(AIC(m), 2),
    BIC        = round(BIC(m), 2),
    stringsAsFactors = FALSE
  )
}))
write.csv(table23_poly_comp, file.path("output", "tables", "table23_polynomial_comparison.csv"), row.names = FALSE)
save_table_png(table23_poly_comp, file.path("output", "tables", "table23_polynomial_comparison.png"),
               title = "Table 23: Nested Polynomial & Response-Surface Model Comparison (Cement & Age)")

# Table 24: Nested ANOVA F-Tests for Polynomial & Interaction Terms
anova_m1_m2 <- anova(poly_m1_linear, poly_m2_quad)
anova_m2_m4 <- anova(poly_m2_quad, poly_m4_surf)
anova_m2_m3 <- anova(poly_m2_quad, poly_m3_cubic)

table24_poly_anova <- data.frame(
  Comparison = c(
    "M1 (Linear) vs. M2 (Add Quadratic: Cement^2 + Age^2)",
    "M2 (Quadratic) vs. M4 (Add Interaction: Cement * Age)",
    "M2 (Quadratic) vs. M3 (Add Cubic Age^3)"
  ),
  Df_Added = c(anova_m1_m2$Df[2], anova_m2_m4$Df[2], anova_m2_m3$Df[2]),
  RSS_Drop = round(c(anova_m1_m2$`Sum of Sq`[2], anova_m2_m4$`Sum of Sq`[2], anova_m2_m3$`Sum of Sq`[2]), 2),
  F_stat   = round(c(anova_m1_m2$F[2], anova_m2_m4$F[2], anova_m2_m3$F[2]), 3),
  p_value  = fmt_p(c(anova_m1_m2$`Pr(>F)`[2], anova_m2_m4$`Pr(>F)`[2], anova_m2_m3$`Pr(>F)`[2]))
)
write.csv(table24_poly_anova, file.path("output", "tables", "table24_polynomial_nested_anova.csv"), row.names = FALSE)
save_table_png(table24_poly_anova, file.path("output", "tables", "table24_polynomial_nested_anova.png"),
               title = "Table 24: Nested Model F-Tests for Quadratic, Cubic, and Interaction Terms")

# Table 25: Second-Order Response Surface Parameter Estimates (Raw vs. Mean-Centered)
s_raw <- coef(summary(poly_m4_surf))
s_cen <- coef(summary(poly_m4_centered))

table25_surface_coef <- data.frame(
  Term         = c("(Intercept)", "Cement (X1)", "Age (X2)", "Cement^2 (X1^2)", "Age^2 (X2^2)", "Cement x Age (X1*X2)"),
  Raw_Estimate = round(s_raw[, 1], 6),
  Raw_SE       = round(s_raw[, 2], 6),
  Raw_p        = fmt_p(s_raw[, 4]),
  Centered_Est = round(s_cen[, 1], 6),
  Centered_SE  = round(s_cen[, 2], 6),
  Centered_p   = fmt_p(s_cen[, 4]),
  row.names    = NULL
)
write.csv(table25_surface_coef, file.path("output", "tables", "table25_response_surface_coefficients.csv"), row.names = FALSE)
save_table_png(table25_surface_coef, file.path("output", "tables", "table25_response_surface_coefficients.png"),
               title = "Table 25: Second-Order Response Surface Coefficients (Raw & Mean-Centered)")

# Table 26: Conditional Partial Slopes Across Representative Curing Ages & Cement Levels
b_surf <- coef(poly_m4_surf)
# dY/dCement = b1 + 2*b3*Cement + b5*Age
# dY/dAge    = b2 + 2*b4*Age    + b5*Cement
grid_cond <- expand.grid(
  Cement_Level = c(200, 300, 450),
  Age_Days     = c(7, 28, 90, 180)
) %>%
  mutate(
    Partial_Slope_Cement = round(b_surf["Cement"] + 2 * b_surf["I(Cement^2)"] * Cement_Level + b_surf["Cement:Age"] * Age_Days, 4),
    Partial_Slope_Age    = round(b_surf["Age"]    + 2 * b_surf["I(Age^2)"]    * Age_Days     + b_surf["Cement:Age"] * Cement_Level, 4),
    Predicted_Strength   = round(predict(poly_m4_surf, newdata = data.frame(Cement = Cement_Level, Age = Age_Days)), 2)
  )

write.csv(grid_cond, file.path("output", "tables", "table26_conditional_partial_slopes.csv"), row.names = FALSE)
save_table_png(grid_cond, file.path("output", "tables", "table26_conditional_partial_slopes.png"),
               title = "Table 26: Conditional Partial Slopes & Predicted Strength Across Cement and Age")

# Figure 11: Effect Display Slices (Strength vs. Age Across Cement Quantiles)
cem_q   <- round(quantile(train_data$Cement, probs = c(0.25, 0.50, 0.75)))
age_seq <- seq(min(train_data$Age), max(train_data$Age), length.out = 150)
effect_grid_age <- expand.grid(Age = age_seq, Cement = as.numeric(cem_q)) %>%
  mutate(
    Pred         = predict(poly_m4_surf, newdata = .),
    Cement_Group = factor(paste0("Cement = ", Cement, " kg/m^3"),
                          levels = paste0("Cement = ", cem_q, " kg/m^3"))
  )

fig11 <- ggplot(effect_grid_age, aes(x = Age, y = Pred, color = Cement_Group)) +
  geom_line(linewidth = 1.15) +
  scale_color_manual(values = c("#2c7bb6", "#1b9e77", "#d7191c")) +
  theme_minimal(base_size = 11) +
  labs(
    title = "Second-Order Polynomial Effect Display: Predicted Strength vs. Age",
    subtitle = "Evaluated at 25th, 50th, and 75th percentiles of Cement (Model M4)",
    x = "Curing Age (Days)",
    y = "Predicted Compressive Strength (MPa)",
    color = "Mixture Cement Level"
  )
ggsave(file.path("output", "figures", "fig11_polynomial_effect_slices.png"),
       plot = fig11, width = 8, height = 5, dpi = 300, bg = "white")

# Figure 12: 2D Contour Plot & 3D Perspective Surface for Second-Order Model M4
cem_grid <- seq(min(train_data$Cement), max(train_data$Cement), length.out = 40)
age_grid <- seq(min(train_data$Age), max(train_data$Age), length.out = 40)
z_mat <- outer(cem_grid, age_grid, function(c_val, a_val) {
  predict(poly_m4_surf, newdata = data.frame(Cement = c_val, Age = a_val))
})

png(file.path("output", "figures", "fig12_response_surface_2d_3d.png"), width = 2200, height = 1050, res = 220)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.8, 1.5))

# Left Panel: Filled Contour Plot
image(cem_grid, age_grid, z_mat, col = hcl.colors(20, "YlGnBu", rev = TRUE),
      xlab = "Cement (kg/m^3)", ylab = "Curing Age (Days)",
      main = "2D Response Surface Contours (MPa)")
contour(cem_grid, age_grid, z_mat, add = TRUE, drawlabels = TRUE, labcex = 0.85, col = "gray20")

# Right Panel: 3D Perspective Surface
persp(cem_grid, age_grid, z_mat,
      theta = 35, phi = 25, expand = 0.65,
      col = adjustcolor("#2c7bb6", 0.75), border = "gray35", shade = 0.35,
      ticktype = "detailed",
      xlab = "Cement", ylab = "Age (Days)", zlab = "Strength (MPa)",
      main = "3D Second-Order Regression Surface")

dev.off()

cat("\n--------------------------------------------------------------------\n")
cat("SUCCESS: All SA2 outputs generated in:\n")
cat(normalizePath(getwd(), winslash = "/"), "\n")
cat("  - Dataset : data/Concrete_Compressive_Strength_Dataset.xlsx\n")
cat("  - Tables  : 26 formatted tables (CSV + PNG) + all_subsets_256_logAge_models.csv\n")
cat("  - Figures : 12 high-resolution diagnostic & surface plots (PNG)\n")
cat("--------------------------------------------------------------------\n")