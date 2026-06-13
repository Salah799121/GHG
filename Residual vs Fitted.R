
# Figure S4. Residual versus fitted plots wrapped by gas

# Models fitted separately for each gas:
# log(1 + CH4_24h)  ~ PondType × Season + (1 | PondID)
# log(1 + N2O_24h)  ~ PondType × Season + (1 | PondID)
# log(1 + CO2_24h)  ~ PondType × Season + (1 | PondID)
# log(1 + CO2e_24h) ~ PondType × Season + (1 | PondID)

library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(lme4)
library(lmerTest)
library(ggplot2)

# 2. File path and output folder

input_file <-  "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "supplementary_figures"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# 3. Read the correct dataset

d2 <- read_excel(input_file, sheet = "D2_24h_replicate")

# 4. Check required columns
required_cols <- c(
  "pond_id",
  "pond_type",
  "season",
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

# 5. Prepare variables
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

cat("Total records in D2:", nrow(d2_model), "\n")
cat("Number of ponds:", length(unique(d2_model$pond_id)), "\n")
cat("Pond types:", paste(levels(d2_model$pond_type), collapse = ", "), "\n")
cat("Seasons:", paste(levels(d2_model$season), collapse = ", "), "\n")

# -----------------------------
# 6. Define gas models
# -----------------------------
gas_models <- tibble(
  gas = c("CH4", "N2O", "CO2", "CO2e"),
  gas_label = c(
    "CH\u2084",
    "N\u2082O",
    "CO\u2082",
    "CO\u2082e"
  ),
  response = c(
    "log1p_CH4_24h",
    "log1p_N2O_24h",
    "log1p_CO2_24h",
    "log1p_CO2e_24h"
  )
)

# -----------------------------
# 7. Function to fit each mixed model and extract residuals
# -----------------------------
fit_extract_residuals <- function(response_var, gas_name, gas_lab, data) {
  
  model_formula <- as.formula(
    paste0(response_var, " ~ pond_type * season + (1 | pond_id)")
  )
  
  model_data <- data %>%
    filter(
      !is.na(pond_id),
      !is.na(pond_type),
      !is.na(season),
      !is.na(.data[[response_var]])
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
  
  cat("\n========================================\n")
  cat("Gas:", gas_name, "\n")
  cat("Response:", response_var, "\n")
  cat("Observations used:", nrow(model_data), "\n")
  cat("Model convergence code:", fitted_model@optinfo$conv$opt, "\n")
  cat("Singular fit:", isSingular(fitted_model), "\n")
  print(summary(fitted_model))
  
  residual_output <- model_data %>%
    mutate(
      gas = gas_name,
      gas_label = gas_lab,
      response_variable = response_var,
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
  
  return(residual_output)
}

# -----------------------------
# 8. Fit all gas models and combine residuals
# -----------------------------
rvf_data <- pmap_dfr(
  list(
    gas_models$response,
    gas_models$gas,
    gas_models$gas_label
  ),
  ~ fit_extract_residuals(
    response_var = ..1,
    gas_name = ..2,
    gas_lab = ..3,
    data = d2_model
  )
)

rvf_data <- rvf_data %>%
  mutate(
    gas_label = factor(
      gas_label,
      levels = c("CH\u2084", "N\u2082O", "CO\u2082", "CO\u2082e")
    )
  )

# -----------------------------
# 9. Make Figure S4: residual vs fitted wrapped by gases
# -----------------------------
fig_s4 <- ggplot(
  rvf_data,
  aes(x = fitted_value, y = standardized_residual)
) +
  geom_point(
    size = 1.9,
    alpha = 0.75
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.7
  ) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ gas_label,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    subtitle = "Each panel shows standardized residuals from a separate gas-specific model",
    x = "Fitted values from log(1 + gas flux) model",
    y = "Standardized residuals"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 15),
    plot.subtitle = element_text(hjust = 0.5, size = 11),
    strip.text = element_text(face = "bold", size = 13),
    axis.title = element_text(size = 13),
    axis.text = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(fig_s4)

# -----------------------------
# 10. Save Figure S4
# -----------------------------
ggsave(
  filename = file.path(output_dir, "Figure_S4_Residual_vs_Fitted_by_Gas.tiff"),
  plot = fig_s4,
  width = 10,
  height = 8,
  dpi = 600
)



# -----------------------------
# 11. Save residual and fitted values for transparency
# -----------------------------
write.csv(
  rvf_data,
  file = file.path(output_dir, "Figure_S4_residual_vs_fitted_by_gas_values.csv"),
  row.names = FALSE
)

cat("\nFigure S4 saved successfully in:", output_dir, "\n")
