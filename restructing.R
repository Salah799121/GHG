
# Section 3.4 Seasonal restructuring under monsoon forcing
# Figure 4 + Table 4
# Dataset: D2_24h_replicate
# Model: Gas ~ PondType * Season + (1 | PondID)

packages <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "tibble",
  "ggplot2",
  "lme4",
  "lmerTest",
  "emmeans",
  "purrr",
  "readr",
  "stringr"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages, dependencies = TRUE)
}

invisible(lapply(packages, library, character.only = TRUE))

emmeans_options(pbkrtest.limit = 5000, lmerTest.limit = 5000)

# ----------------------------
# 2. File path
# ----------------------------
data_file <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

# If the file is in the working directory, this fallback will work
if (!file.exists(data_file)) {
  data_file <- "AnalysisReady_IMTA_GHG_Dataset v1(3).xlsx"
}

if (!file.exists(data_file)) {
  stop("Excel file not found. Please check data_file path.")
}

out_dir <- "Section_3_4_outputs"
dir.create(out_dir, showWarnings = FALSE)

# ----------------------------
# 3. Read correct sheet
# ----------------------------
raw_d2 <- read_excel(data_file, sheet = "D2_24h_replicate")

required_cols <- c(
  "pond_id",
  "pond_type",
  "season",
  "season_order",
  "CH4_24h_g_ha_day",
  "N2O_24h_g_ha_day",
  "CO2_24h_g_ha_day",
  "CO2e_24h_g_ha_day_workbook_GWP"
)

missing_cols <- setdiff(required_cols, names(raw_d2))
if (length(missing_cols) > 0) {
  stop(
    paste0(
      "These required columns are missing from D2_24h_replicate: ",
      paste(missing_cols, collapse = ", ")
    )
  )
}

d2 <- raw_d2 %>%
  transmute(
    PondID = factor(pond_id),
    PondType = factor(
      pond_type,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    Season = factor(
      season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    season_order = season_order,
    CH4 = CH4_24h_g_ha_day,
    N2O = N2O_24h_g_ha_day,
    CO2 = CO2_24h_g_ha_day,
    CO2e = CO2e_24h_g_ha_day_workbook_GWP
  ) %>%
  filter(
    !is.na(PondID),
    !is.na(PondType),
    !is.na(Season)
  ) %>%
  droplevels()

# Quick check
print(d2 %>% count(PondType, Season))

# ----------------------------
# 4. Helper functions
# ----------------------------
skewness_manual <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || sd(x) == 0) return(0)
  mean((x - mean(x))^3) / sd(x)^3
}

format_p <- function(p) {
  ifelse(
    is.na(p),
    NA_character_,
    ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
  )
}

backtransform_emm <- function(df, use_log, shift) {
  if (use_log) {
    df %>%
      mutate(
        emmean_response = exp(emmean) - shift,
        lower_response = exp(lower.CL) - shift,
        upper_response = exp(upper.CL) - shift,
        reported_scale = "Back-transformed EMM"
      )
  } else {
    df %>%
      mutate(
        emmean_response = emmean,
        lower_response = lower.CL,
        upper_response = upper.CL,
        reported_scale = "Raw-scale EMM"
      )
  }
}

convert_contrast_effect <- function(df, use_log) {
  if (use_log) {
    df %>%
      mutate(
        effect_metric = "Fold-change: first pond type / second pond type",
        effect = exp(estimate),
        effect_lower = exp(lower.CL),
        effect_upper = exp(upper.CL),
        direction = case_when(
          p.value < 0.05 & effect > 1 ~ "First group significantly higher",
          p.value < 0.05 & effect < 1 ~ "First group significantly lower",
          TRUE ~ "No significant difference"
        )
      )
  } else {
    df %>%
      mutate(
        effect_metric = "Difference: first pond type - second pond type",
        effect = estimate,
        effect_lower = lower.CL,
        effect_upper = upper.CL,
        direction = case_when(
          p.value < 0.05 & effect > 0 ~ "First group significantly higher",
          p.value < 0.05 & effect < 0 ~ "First group significantly lower",
          TRUE ~ "No significant difference"
        )
      )
  }
}

convert_season_effect <- function(df, use_log) {
  if (use_log) {
    df %>%
      mutate(
        effect_metric = "Fold-change: After-culture / active-season reference",
        effect = exp(estimate),
        effect_lower = exp(lower.CL),
        effect_upper = exp(upper.CL),
        interpretation_hint = case_when(
          p.value < 0.05 & effect > 1 ~ "After-culture higher: possible delayed emission or persistent legacy",
          p.value < 0.05 & effect < 1 ~ "After-culture lower: possible recovery/reduction",
          TRUE ~ "No significant after-culture shift"
        )
      )
  } else {
    df %>%
      mutate(
        effect_metric = "Difference: After-culture - active-season reference",
        effect = estimate,
        effect_lower = lower.CL,
        effect_upper = upper.CL,
        interpretation_hint = case_when(
          p.value < 0.05 & effect > 0 ~ "After-culture higher: possible delayed emission or persistent legacy",
          p.value < 0.05 & effect < 0 ~ "After-culture lower: possible recovery/reduction",
          TRUE ~ "No significant after-culture shift"
        )
      )
  }
}

# ----------------------------
# 5. Gas model specifications
# ----------------------------
# CH4, N2O, and CO2e are log-transformed.
# CO2 is automatically log-transformed only if skewness > 1.
gas_specs <- tibble::tribble(
  ~gas_label, ~value_col, ~transform_rule,
  "CH4",      "CH4",      "log1p",
  "N2O",      "N2O",      "log1p",
  "CO2",      "CO2",      "auto_co2",
  "CO2e",     "CO2e",     "log1p"
)

# ----------------------------
# 6. Fit one gas model and extract outputs
# ----------------------------
fit_one_gas <- function(gas_label, value_col, transform_rule) {
  
  dat <- d2 %>%
    select(PondID, PondType, Season, response = all_of(value_col)) %>%
    filter(is.finite(response)) %>%
    droplevels()
  
  gas_skew <- skewness_manual(dat$response)
  
  use_log <- transform_rule == "log1p" ||
    (transform_rule == "auto_co2" && abs(gas_skew) > 1)
  
  shift <- if (use_log) {
    min_y <- min(dat$response, na.rm = TRUE)
    if (min_y <= 0) abs(min_y) + 1 else 1
  } else {
    0
  }
  
  transformation_label <- if (use_log) {
    paste0("log(response + ", round(shift, 4), ")")
  } else {
    "raw response"
  }
  
  dat <- dat %>%
    mutate(
      model_y = if (use_log) log(response + shift) else response
    )
  
  model <- lmer(
    model_y ~ PondType * Season + (1 | PondID),
    data = dat,
    REML = FALSE,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 2e5)
    )
  )
  
  # Interaction / fixed-effect tests
  interaction_tests <- joint_tests(model) %>%
    as.data.frame() %>%
    mutate(
      Gas = gas_label,
      transformation = transformation_label,
      skewness_raw = gas_skew
    ) %>%
    relocate(Gas, transformation, skewness_raw)
  
  # Estimated marginal means for Figure 4
  emm_all <- emmeans(model, ~ PondType * Season)
  
  emm_df <- summary(emm_all, infer = c(TRUE, TRUE)) %>%
    as.data.frame() %>%
    backtransform_emm(use_log = use_log, shift = shift) %>%
    mutate(
      Gas = gas_label,
      transformation = transformation_label,
      skewness_raw = gas_skew
    ) %>%
    relocate(Gas, PondType, Season)
  
  # Season-specific pond-type contrasts for Table 4
  emm_by_season <- emmeans(model, ~ PondType | Season)
  
  pond_contrast_list <- list(
    "IMTA - Polyculture" = c(0, -1, 1),
    "IMTA - Control" = c(-1, 0, 1),
    "Polyculture - Control" = c(-1, 1, 0)
  )
  
  contrast_df <- contrast(
    emm_by_season,
    method = pond_contrast_list
  ) %>%
    summary(infer = c(TRUE, TRUE), adjust = "holm") %>%
    as.data.frame() %>%
    convert_contrast_effect(use_log = use_log) %>%
    mutate(
      Gas = gas_label,
      transformation = transformation_label,
      skewness_raw = gas_skew,
      p_formatted = format_p(p.value),
      significant_0.05 = p.value < 0.05
    ) %>%
    relocate(Gas, Season, contrast)
  
  # After-culture legacy / recovery tests
  # These test whether After-culture is lower, higher, or similar to each active season.
  emm_by_pond <- emmeans(model, ~ Season | PondType)
  
  season_contrast_list <- list(
    "After-culture - Pre-monsoon" = c(-1, 0, 0, 1),
    "After-culture - Monsoon" = c(0, -1, 0, 1),
    "After-culture - Post-monsoon" = c(0, 0, -1, 1)
  )
  
  legacy_df <- contrast(
    emm_by_pond,
    method = season_contrast_list
  ) %>%
    summary(infer = c(TRUE, TRUE), adjust = "holm") %>%
    as.data.frame() %>%
    convert_season_effect(use_log = use_log) %>%
    mutate(
      Gas = gas_label,
      transformation = transformation_label,
      skewness_raw = gas_skew,
      p_formatted = format_p(p.value),
      significant_0.05 = p.value < 0.05
    ) %>%
    relocate(Gas, PondType, contrast)
  
  list(
    model = model,
    interaction_tests = interaction_tests,
    emms = emm_df,
    contrasts = contrast_df,
    legacy = legacy_df
  )
}

# ----------------------------
# 7. Run all four gas models
# ----------------------------
model_results <- purrr::pmap(
  gas_specs,
  function(gas_label, value_col, transform_rule) {
    fit_one_gas(gas_label, value_col, transform_rule)
  }
)

names(model_results) <- gas_specs$gas_label

emm_table <- bind_rows(map(model_results, "emms"))
table4_contrasts <- bind_rows(map(model_results, "contrasts"))
legacy_tests <- bind_rows(map(model_results, "legacy"))
interaction_tests <- bind_rows(map(model_results, "interaction_tests"))

# ----------------------------
# 8. Save Table 4 and supporting outputs
# ----------------------------
write_csv(
  emm_table,
  file.path(out_dir, "Table4_EMMs_by_PondType_Season.csv")
)

write_csv(
  table4_contrasts,
  file.path(out_dir, "Table4_Season_specific_pond_type_contrasts.csv")
)

write_csv(
  table4_contrasts %>% filter(contrast == "IMTA - Polyculture"),
  file.path(out_dir, "Table4_IMTA_vs_Polyculture_only.csv")
)

write_csv(
  legacy_tests,
  file.path(out_dir, "Table4_After_culture_legacy_tests.csv")
)

write_csv(
  interaction_tests,
  file.path(out_dir, "Table4_PondType_Season_interaction_tests.csv")
)

# ----------------------------
# 9. Figure 4: EMM lines across seasons
# ----------------------------
g# ----------------------------
# 9. Figure 4: Colorful EMM lines across seasons
# ----------------------------

gas_facet_labels <- c(
  CH4 = "CH[4]",
  N2O = "N[2]*O",
  CO2 = "CO[2]",
  CO2e = "CO[2]*e"
)

fig4_df <- emm_table %>%
  mutate(
    Gas = factor(Gas, levels = c("CH4", "N2O", "CO2", "CO2e")),
    Season = factor(
      Season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    PondType = factor(
      PondType,
      levels = c("Control", "Polyculture", "IMTA")
    )
  )

pd <- position_dodge(width = 0.15)

fig4 <- ggplot(
  fig4_df,
  aes(
    x = Season,
    y = emmean_response,
    group = PondType,
    color = PondType,
    shape = PondType
  )
) +
  geom_line(
    position = pd,
    linewidth = 0.95
  ) +
  geom_point(
    position = pd,
    size = 3.1
  ) +
  geom_errorbar(
    aes(
      ymin = lower_response,
      ymax = upper_response
    ),
    position = pd,
    width = 0.12,
    linewidth = 0.65
  ) +
  facet_wrap(
    ~ Gas,
    scales = "free_y",
    ncol = 2,
    labeller = as_labeller(gas_facet_labels, label_parsed)
  ) +
  scale_color_manual(
    values = c(
      "Control" = "#1f77b4",
      "Polyculture" = "#ff7f0e",
      "IMTA" = "#2ca02c"
    )
  ) +
  scale_shape_manual(
    values = c(
      "Control" = 16,
      "Polyculture" = 17,
      "IMTA" = 15
    )
  ) +
  labs(
    x = NULL,
    y = expression("Estimated marginal mean flux (g ha"^-1~day^-1*")"),
    color = "Pond type",
    shape = "Pond type"
  ) +
  theme_bw(base_size = 14) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 16
    ),
    legend.position = "bottom",
    legend.title = element_text(size = 13, face = "bold"),
    legend.text = element_text(size = 12),
    panel.grid.major = element_line(linewidth = 0.25, colour = "grey85"),
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(
      face = "bold",
      size = 14
    ),
    axis.text.x = element_text(
      angle = 25,
      hjust = 1,
      size = 12
    ),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 13),
    panel.spacing = unit(1.0, "lines")
  )

print(fig4)

ggsave(
  filename = file.path(out_dir, "Figure4_Seasonal_restructuring_EMMs_colorful.tiff"),
  plot = fig4,
  width = 16,
  height = 8,
  dpi = 600,
)



# ----------------------------
# 10. Console summary for quick interpretation
# ----------------------------
cat("\n============================================================\n")
cat("Section 3.4 completed.\n")
cat("Outputs saved in folder:", out_dir, "\n")
cat("============================================================\n\n")

cat("Main IMTA vs Polyculture season-specific contrasts:\n\n")

table4_contrasts %>%
  filter(contrast == "IMTA - Polyculture") %>%
  select(
    Gas,
    Season,
    contrast,
    effect_metric,
    effect,
    effect_lower,
    effect_upper,
    p_formatted,
    significant_0.05,
    direction
  ) %>%
  print(n = Inf)

cat("\nInteraction tests:\n\n")
print(interaction_tests)