
# Figure S7: Alternative GWP CO2e sensitivity

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# 2. File paths

file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

out_dir <- "D:/All/GHG/Manuscript/results/section36_outputs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)


# -----------------------------
# 3. Read D2 24-h replicate data
# -----------------------------

d2 <- read_excel(file_path, sheet = "D2_24h_replicate")


# -----------------------------
# 4. Check required columns
# -----------------------------

required_cols <- c(
  "season_order",
  "season",
  "pond_type",
  "CH4_24h_g_ha_day",
  "N2O_24h_g_ha_day",
  "CO2_24h_g_ha_day",
  "CO2e_24h_g_ha_day_workbook_GWP"
)

missing_cols <- setdiff(required_cols, names(d2))

if (length(missing_cols) > 0) {
  stop(
    "These required columns are missing from D2_24h_replicate: ",
    paste(missing_cols, collapse = ", ")
  )
}


# -----------------------------
# 5. Define factor order
# -----------------------------

season_levels <- c(
  "Pre-monsoon",
  "Monsoon",
  "Post-monsoon",
  "After-culture"
)

pond_levels <- c(
  "Control",
  "Polyculture",
  "IMTA"
)


# -----------------------------
# 6. Define GWP values
# -----------------------------

# Workbook convention
GWP_CH4_workbook <- 25
GWP_N2O_workbook <- 298

# Alternative AR6-style sensitivity
GWP_CH4_AR6 <- 27.2
GWP_N2O_AR6 <- 273


# -----------------------------
# 7. Recalculate CO2e values
# -----------------------------

d2_sensitivity <- d2 %>%
  mutate(
    season = factor(season, levels = season_levels),
    pond_type = factor(pond_type, levels = pond_levels),
    
    CH4_24h_g_ha_day = as.numeric(CH4_24h_g_ha_day),
    N2O_24h_g_ha_day = as.numeric(N2O_24h_g_ha_day),
    CO2_24h_g_ha_day = as.numeric(CO2_24h_g_ha_day),
    
    # Original workbook GWP formula
    CO2e_workbook_recalculated =
      CO2_24h_g_ha_day +
      GWP_CH4_workbook * CH4_24h_g_ha_day +
      GWP_N2O_workbook * N2O_24h_g_ha_day,
    
    # Alternative AR6-style sensitivity formula
    CO2e_AR6_sensitivity =
      CO2_24h_g_ha_day +
      GWP_CH4_AR6 * CH4_24h_g_ha_day +
      GWP_N2O_AR6 * N2O_24h_g_ha_day
  )


# -----------------------------
# 8. Optional validation check
# -----------------------------

max_abs_difference <- max(
  abs(
    d2_sensitivity$CO2e_workbook_recalculated -
      d2_sensitivity$CO2e_24h_g_ha_day_workbook_GWP
  ),
  na.rm = TRUE
)

message(
  "Maximum absolute difference between workbook CO2e column and recalculated workbook CO2e = ",
  round(max_abs_difference, 10)
)


# -----------------------------
# 9. Create Figure S7 data table
# -----------------------------

figure_s7_data <- d2_sensitivity %>%
  group_by(season_order, season, pond_type) %>%
  summarise(
    n = n(),
    
    mean_CO2e_workbook_GWP =
      mean(CO2e_workbook_recalculated, na.rm = TRUE),
    
    mean_CO2e_AR6_sensitivity =
      mean(CO2e_AR6_sensitivity, na.rm = TRUE),
    
    absolute_difference_AR6_minus_workbook =
      mean_CO2e_AR6_sensitivity - mean_CO2e_workbook_GWP,
    
    percent_change_AR6_vs_workbook =
      100 * absolute_difference_AR6_minus_workbook / mean_CO2e_workbook_GWP,
    
    .groups = "drop"
  ) %>%
  arrange(season_order, pond_type)

print(figure_s7_data)


# -----------------------------
# 10. Save Figure S7 data as CSV
# -----------------------------

write.csv(
  figure_s7_data,
  file = file.path(out_dir, "FigureS7_GWP_CO2e_sensitivity_data.csv"),
  row.names = FALSE
)


# -----------------------------
# 11. Prepare data for plotting
# -----------------------------

group_levels <- figure_s7_data %>%
  mutate(group_label = paste(season, pond_type, sep = "\n")) %>%
  pull(group_label)

plot_data <- figure_s7_data %>%
  mutate(group_label = paste(season, pond_type, sep = "\n")) %>%
  select(
    season_order,
    season,
    pond_type,
    group_label,
    mean_CO2e_workbook_GWP,
    mean_CO2e_AR6_sensitivity
  ) %>%
  pivot_longer(
    cols = c(mean_CO2e_workbook_GWP, mean_CO2e_AR6_sensitivity),
    names_to = "GWP_scenario",
    values_to = "mean_CO2e"
  ) %>%
  mutate(
    group_label = factor(group_label, levels = group_levels),
    
    GWP_scenario = recode(
      GWP_scenario,
      "mean_CO2e_workbook_GWP" =
        "Workbook GWP (CH4 = 25; N2O = 298)",
      "mean_CO2e_AR6_sensitivity" =
        "AR6 sensitivity (CH4 = 27.2; N2O = 273)"
    ),
    
    GWP_scenario = factor(
      GWP_scenario,
      levels = c(
        "Workbook GWP (CH4 = 25; N2O = 298)",
        "AR6 sensitivity (CH4 = 27.2; N2O = 273)"
      )
    )
  )


# -----------------------------
# 12. Create Figure S7
# -----------------------------

fig_s7 <- ggplot(
  plot_data,
  aes(
    x = group_label,
    y = mean_CO2e,
    fill = GWP_scenario
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.68,
    color = "black",
    linewidth = 0.15
  ) +
  scale_fill_manual(
    values = c(
      "Workbook GWP (CH4 = 25; N2O = 298)" = "#1F78B4",
      "AR6 sensitivity (CH4 = 27.2; N2O = 273)" = "#FF7F00"
    )
  ) +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = NULL,
    y = expression("Mean CO"[2]*"e (g ha"^{-1}*" day"^{-1}*")"),
    fill = NULL
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 12
    ),
    
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.35),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 12,
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 12,
      color = "black"
    ),
    
    axis.title.y = element_text(
      size = 12,
      color = "black"
    ),
    
    legend.position = c(0.73, 0.92),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.text = element_text(size = 12)
  )


# -----------------------------
# 13. Display figure
# -----------------------------

print(fig_s7)


# -----------------------------
# 14. Save Figure S7
# -----------------------------

ggsave(
  filename = file.path(out_dir, "FigureS7_GWP_CO2e_sensitivity.tiff"),
  plot = fig_s7,
  width = 13,
  height = 6.5,
  dpi = 600,
  bg = "white"
)



# -----------------------------
# 15. Expected figure-data check
# -----------------------------
# The printed data should contain 12 rows:
# 4 seasons × 3 pond types.
# Each PondType × Season group should have n = 18.
# The largest sensitivity difference should occur in Polyculture during Monsoon.
