
# Figure S3. Residual QQ plots wrapped by gas
# Models:
#   CH4   : log(1 + CH4_24h)   ~ PondType × Season + (1 | PondID)
#   N2O   : log(1 + N2O_24h)   ~ PondType × Season + (1 | PondID)
#   CO2   : CO2_24h OR log(1 + CO2_24h) ~ PondType × Season + (1 | PondID)
#           The code automatically uses log(1 + CO2_24h) if CO2 skewness > 1.
#   CO2e  : log(1 + CO2e24h)  ~ PondType × Season + (1 | PondID)

library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(lme4)
library(lmerTest)
library(ggplot2)

# 2. File path and output folder

input_file <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "supplementary_figures"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# -----------------------------
# 3. Read the correct dataset
# -----------------------------
# D2 is the 24 h replicate-level dataset.
d2 <- read_excel(input_file, sheet = "D2_24h_replicate")

# 4. Check required columns

required_cols <- c(
  "pond_id",
  "pond_type",
  "season",
  "CH4_24h_g_ha_day",
  "N2O_24h_g_ha_day",
  "CO2_24h_g_ha_day",
  "CO2e_24h_g_ha_day_workbook_GWP",
  "log1p_CH4_24h",
  "log1p_N2O_24h",
  "log1p_CO2_24h",
  "log1p_CO2e_24h"
)

missing_cols <- setdiff(required_cols, names(d2))

if (length(missing_cols) > 0) {
  stop(
    paste(
      "These required columns are missing from D2_24h_replicate:",
      paste(missing_cols, collapse = ", ")
    )
  )
}

# 5. Prepare factors and clean model data
d2_model <- d2 %>%
  mutate(
    pond_type = factor(
      pond_type,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    season = factor(
      season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    pond_id = factor(pond_id)
  )

cat("Rows in D2_24h_replicate:", nrow(d2_model), "\n")
cat("Number of ponds:", length(unique(d2_model$pond_id)), "\n")

# -----------------------------
# 6. Helper function for skewness
# -----------------------------
# This avoids needing an extra package such as e1071 or moments.
skewness_manual <- function(x) {
  x <- x[is.finite(x)]
  m <- mean(x, na.rm = TRUE)
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) {
    return(NA_real_)
  }
  mean(((x - m) / s)^3, na.rm = TRUE)
}

co2_skew <- skewness_manual(d2_model$CO2_24h_g_ha_day)

cat("Skewness of raw CO2_24h_g_ha_day:", round(co2_skew, 3), "\n")

# -----------------------------
# 7. Decide gas-specific response variables
# -----------------------------
# CH4, N2O and CO2e use log1p response variables.
# CO2 uses raw CO2 if skewness <= 1, otherwise log1p CO2.
# This follows the analysis plan: log-transform CO2 only if skewness > 1.

co2_response <- ifelse(
  !is.na(co2_skew) && co2_skew > 1,
  "log1p_CO2_24h",
  "CO2_24h_g_ha_day"
)

co2_label <- ifelse(
  co2_response == "log1p_CO2_24h",
  "CO2: log(1 + CO2_24h)",
  "CO2: raw CO2_24h"
)

model_specs <- tibble::tibble(
  gas = c(
    "CH4",
    "N2O",
    "CO2",
    "CO2e"
  ),
  gas_label = c(
    "CH4: log(1 + CH4_24h)",
    "N2O: log(1 + N2O_24h)",
    co2_label,
    "CO2e: log(1 + CO2e24h)"
  ),
  response = c(
    "log1p_CH4_24h",
    "log1p_N2O_24h",
    co2_response,
    "log1p_CO2e_24h"
  )
)

print(model_specs)

# -----------------------------
# 8. Function to fit model and extract standardized residuals
# -----------------------------
fit_gas_model <- function(gas_name, gas_label, response_col, data) {
  
  model_data <- data %>%
    filter(
      !is.na(pond_id),
      !is.na(pond_type),
      !is.na(season),
      !is.na(.data[[response_col]])
    )
  
  model_formula <- as.formula(
    paste0(response_col, " ~ pond_type * season + (1 | pond_id)")
  )
  
  fitted_model <- lmer(
    model_formula,
    data = model_data,
    REML = TRUE,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  )
  
  cat("\n====================================================\n")
  cat("Gas:", gas_name, "\n")
  cat("Response:", response_col, "\n")
  cat("Observations:", nrow(model_data), "\n")
  cat("Singular fit:", isSingular(fitted_model, tol = 1e-4), "\n")
  cat("====================================================\n")
  print(summary(fitted_model))
  
  residual_data <- model_data %>%
    mutate(
      gas = gas_name,
      gas_label = gas_label,
      response_variable = response_col,
      fitted_value = fitted(fitted_model),
      raw_residual = residuals(fitted_model),
      standardized_residual = residuals(fitted_model) / sigma(fitted_model)
    ) %>%
    select(
      gas,
      gas_label,
      response_variable,
      pond_id,
      pond_type,
      season,
      fitted_value,
      raw_residual,
      standardized_residual
    )
  
  return(
    list(
      model = fitted_model,
      residual_data = residual_data
    )
  )
}

# -----------------------------
# 9. Fit all gas models
# -----------------------------
model_outputs <- pmap(
  list(
    model_specs$gas,
    model_specs$gas_label,
    model_specs$response
  ),
  fit_gas_model,
  data = d2_model
)

names(model_outputs) <- model_specs$gas

# -----------------------------
# 10. Combine residuals
# -----------------------------
qq_data_all <- bind_rows(
  lapply(model_outputs, function(x) x$residual_data)
)

qq_data_all <- qq_data_all %>%
  mutate(
    gas_label = factor(
      gas_label,
      levels = model_specs$gas_label
    )
  )

# Check residual dataset
print(
  qq_data_all %>%
    group_by(gas, response_variable) %>%
    summarise(
      n = n(),
      mean_standardized_residual = mean(standardized_residual, na.rm = TRUE),
      sd_standardized_residual = sd(standardized_residual, na.rm = TRUE),
      .groups = "drop"
    )
)

# -----------------------------
# 11. Make Figure S3 wrapped by gas
# -----------------------------
fig_s3 <- ggplot(
  qq_data_all,
  aes(sample = standardized_residual)
) +
  stat_qq(
    size = 1.8,
    alpha = 0.75
  ) +
  stat_qq_line(
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ gas_label,
    scales = "free",
    ncol = 2
  ) +
  labs(
    subtitle = "Each panel shows standardized residuals from Gas ~ PondType × Season + (1 | PondID)",
    x = "Theoretical quantiles",
    y = "Standardized residuals"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 11),
    strip.text = element_text(face = "bold", size = 11),
    axis.title = element_text(size = 13),
    axis.text = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

# Show figure in RStudio
print(fig_s3)

# -----------------------------
# 12. Save Figure S3
# -----------------------------
ggsave(
  filename = file.path(output_dir, "Figure_S3_Residual_QQ_plots_wrapped_by_gas.tiff"),
  plot = fig_s3,
  width = 11,
  height = 8.5,
  dpi = 600
)

# -----------------------------
# 13. Save residual values for transparency
# -----------------------------
write.csv(
  qq_data_all,
  file = file.path(output_dir, "Figure_S3_residual_values_by_gas.csv"),
  row.names = FALSE
)

# -----------------------------
# 14. Optional: save model summaries as text
# -----------------------------
sink(file.path(output_dir, "Figure_S3_model_summaries_by_gas.txt"))

cat("Figure S3 model summaries by gas\n")
cat("Dataset: D2_24h_replicate\n")
cat("Model structure: response ~ pond_type * season + (1 | pond_id)\n")
cat("CO2 skewness:", round(co2_skew, 3), "\n")
cat("CO2 response used:", co2_response, "\n\n")

for (gas_name in names(model_outputs)) {
  cat("\n\n====================================================\n")
  cat("Gas:", gas_name, "\n")
  cat("Response:", model_specs$response[model_specs$gas == gas_name], "\n")
  cat("====================================================\n")
  print(summary(model_outputs[[gas_name]]$model))
}

sink()

cat("\nFigure S3 saved successfully in:", output_dir, "\n")
cat("Files created:\n")
cat("1. Figure_S3_Residual_QQ_plots_wrapped_by_gas.png\n")
cat("2. Figure_S3_Residual_QQ_plots_wrapped_by_gas.pdf\n")
cat("3. Figure_S3_residual_values_by_gas.csv\n")
cat("4. Figure_S3_model_summaries_by_gas.txt\n")