
# Figure 3. Active culture vs after-culture recovery

packages <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "lme4",
  "lmerTest",
  "emmeans",
  "scales",
  "stringr"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

if (length(new_packages) > 0) {
  install.packages(new_packages, dependencies = TRUE)
}

invisible(lapply(packages, library, character.only = TRUE))


# 2. File path
data_file <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

if (!file.exists(data_file)) {
  data_file <- file.choose()
}

out_dir <- file.path(dirname(data_file), "Figure_3_outputs")

if (!dir.exists(out_dir)) {
  dir.create(out_dir)
}

# ----------------------------
# 3. Read D2 24-h replicate data
# ----------------------------
d2_raw <- readxl::read_excel(
  path = data_file,
  sheet = "D2_24h_replicate"
)

# ----------------------------
# 4. Check important columns
# ----------------------------
required_cols <- c(
  "pond_id",
  "pond_type",
  "replicate_index",
  "season",
  "culture_status",
  "CH4_24h_g_ha_day",
  "N2O_24h_g_ha_day",
  "CO2_24h_g_ha_day",
  "CO2e_24h_g_ha_day_workbook_GWP"
)

missing_cols <- setdiff(required_cols, names(d2_raw))

if (length(missing_cols) > 0) {
  stop(
    paste(
      "These required columns are missing from D2_24h_replicate:",
      paste(missing_cols, collapse = ", ")
    )
  )
}

cat("\nUnique seasons in D2:\n")
print(unique(d2_raw$season))

cat("\nUnique culture_status values in D2:\n")
print(unique(d2_raw$culture_status))

# ----------------------------
# 5. Rebuild culture-transition dataset from D2
# ----------------------------
# This is the important correction:
# We are not using D4 directly.
# We rebuild active vs after-culture means from D2 24-h replicate records.

fig3_data <- d2_raw %>%
  mutate(
    season_clean = str_to_lower(str_trim(as.character(season))),
    culture_status_clean = str_to_lower(str_trim(as.character(culture_status))),
    
    CultureStatus = case_when(
      season_clean %in% c("pre-monsoon", "monsoon", "post-monsoon") ~ "Active Culture",
      season_clean %in% c("after-culture", "after culture", "non-culture", "non culture") ~ "After Culture",
      str_detect(culture_status_clean, "^active") ~ "Active Culture",
      str_detect(culture_status_clean, "^after") ~ "After Culture",
      TRUE ~ NA_character_
    ),
    
    PondID = as.character(pond_id),
    PondType = as.character(pond_type),
    ReplicateID = as.character(replicate_index),
    
    CH4_24h = as.numeric(CH4_24h_g_ha_day),
    N2O_24h = as.numeric(N2O_24h_g_ha_day),
    CO2_24h = as.numeric(CO2_24h_g_ha_day),
    CO2e_24h = as.numeric(CO2e_24h_g_ha_day_workbook_GWP)
  ) %>%
  filter(
    !is.na(PondID),
    !is.na(PondType),
    !is.na(ReplicateID),
    !is.na(CultureStatus),
    !is.na(CO2e_24h),
    CO2e_24h >= 0
  ) %>%
  group_by(
    PondID,
    PondType,
    ReplicateID,
    CultureStatus
  ) %>%
  summarise(
    n_observations = n(),
    seasons_included = paste(sort(unique(season)), collapse = "; "),
    CH4 = mean(CH4_24h, na.rm = TRUE),
    N2O = mean(N2O_24h, na.rm = TRUE),
    CO2 = mean(CO2_24h, na.rm = TRUE),
    CO2e = mean(CO2e_24h, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    PondID = factor(PondID),
    PondType = factor(
      PondType,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    CultureStatus = factor(
      CultureStatus,
      levels = c("Active Culture", "After Culture")
    )
  ) %>%
  filter(
    !is.na(PondType),
    !is.na(CultureStatus),
    !is.na(CO2e)
  )

# ----------------------------
# 6. Confirm data balance
# ----------------------------
cat("\nData balance after rebuilding from D2:\n")
print(table(fig3_data$PondType, fig3_data$CultureStatus))

cat("\nObservation-count check:\n")
print(
  fig3_data %>%
    count(PondType, CultureStatus, n_observations)
)

cat("\nSeason-combination check:\n")
print(
  fig3_data %>%
    distinct(CultureStatus, seasons_included) %>%
    arrange(CultureStatus)
)

# Expected:
# Each PondType should have:
# Active Culture = 18 rows
# After Culture  = 18 rows

if (nlevels(droplevels(fig3_data$CultureStatus)) < 2) {
  stop("CultureStatus has fewer than 2 levels. Check season/culture_status names.")
}

if (nlevels(droplevels(fig3_data$PondType)) < 2) {
  stop("PondType has fewer than 2 levels. Check pond_type names.")
}

# Save the exact extracted Figure 3 analysis data
write.csv(
  fig3_data,
  file = file.path(out_dir, "Figure_3_extracted_analysis_data_from_D2.csv"),
  row.names = FALSE
)

# ----------------------------
# 7. Fit mixed-effects model
# ----------------------------
model_fig3 <- lmerTest::lmer(
  log1p(CO2e) ~ PondType * CultureStatus + (1 | PondID),
  data = fig3_data,
  REML = FALSE
)

cat("\nModel summary:\n")
print(summary(model_fig3))

cat("\nType III ANOVA:\n")
print(anova(model_fig3, type = 3))

# ----------------------------
# 8. Model-estimated means
# ----------------------------
emm_fig3 <- emmeans::emmeans(
  model_fig3,
  ~ PondType * CultureStatus
)

emm_ci <- as.data.frame(
  confint(emm_fig3, level = 0.95)
)

# Robust CI column handling for different emmeans versions
if ("asymp.LCL" %in% names(emm_ci)) {
  names(emm_ci)[names(emm_ci) == "asymp.LCL"] <- "lower.CL"
}

if ("asymp.UCL" %in% names(emm_ci)) {
  names(emm_ci)[names(emm_ci) == "asymp.UCL"] <- "upper.CL"
}

plot_df <- emm_ci %>%
  mutate(
    CO2e_est = expm1(emmean),
    CO2e_lwr = pmax(0, expm1(lower.CL)),
    CO2e_upr = expm1(upper.CL),
    
    PondType = factor(
      PondType,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    
    CultureStatus = factor(
      CultureStatus,
      levels = c("Active Culture", "After Culture")
    )
  )

cat("\nBack-transformed model-estimated CO2e means:\n")
print(plot_df)

write.csv(
  plot_df,
  file = file.path(out_dir, "Figure_3_model_estimated_CO2e_means.csv"),
  row.names = FALSE
)

# ----------------------------
# 9. Figure colors
# ----------------------------
pond_cols <- c(
  "Control" = "#B7A642",
  "Polyculture" = "#00A6B4",
  "IMTA" = "#D96DD8"
)

# ----------------------------
# 10. Make Figure 3
# ----------------------------
pd <- position_dodge(width = 0.14)

fig3 <- ggplot(
  plot_df,
  aes(
    x = CultureStatus,
    y = CO2e_est,
    group = PondType,
    color = PondType
  )
) +
  geom_line(
    position = pd,
    linewidth = 1.35
  ) +
  geom_point(
    position = pd,
    size = 4.3
  ) +
  geom_errorbar(
    aes(
      ymin = CO2e_lwr,
      ymax = CO2e_upr
    ),
    position = pd,
    width = 0.08,
    linewidth = 0.85
  ) +
  scale_color_manual(
    values = pond_cols,
    name = "Pond type"
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0.05, 0.12))
  ) +
  labs(
    x = "Culture status",
    y = expression("Model-estimated CO"[2]*"e (g ha"^{-1}*" day"^{-1}*")")
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 17
    ),
    axis.title = element_text(
      face = "bold",
      size = 14
    ),
    axis.text = element_text(
      color = "black",
      size = 12
    ),
    legend.title = element_text(
      face = "bold",
      size = 13
    ),
    legend.text = element_text(size = 12),
    legend.position = "right",
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.8
    )
  )

print(fig3)

# ----------------------------
# 11. Save Figure 3
# ----------------------------

ggsave(
  filename = file.path(out_dir, "Figure_3_Active_vs_After_Culture_CO2e.tiff"),
  plot = fig3,
  width = 10,
  height = 5.5,
  dpi = 600,
)

# ----------------------------
# 12. Done
# ----------------------------
cat("\nDone. Accurate Figure 3 outputs saved in:\n")
cat(out_dir, "\n\n")

cat("Files created:\n")
cat("1. Figure_3_extracted_analysis_data_from_D2.csv\n")
cat("2. Figure_3_model_estimated_CO2e_means.csv\n")
cat("3. Figure_3_Active_vs_After_Culture_CO2e.png\n")
cat("4. Figure_3_Active_vs_After_Culture_CO2e.pdf\n")
cat("5. Figure_3_Active_vs_After_Culture_CO2e.tiff\n")

