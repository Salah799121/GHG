
# Figure 8: Climate-smart performance heatmap
# Climate-smart score:
#   Mean standardized performance across:
#   1. CO2e mean
#   2. CH4 mean
#   3. N2O mean
#   4. 90th-percentile hotspot probability
#   5. CO2e robust CV
#   6. Recovery toward season-specific Control
#


required_pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2")

to_install <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(to_install) > 0) install.packages(to_install)

invisible(lapply(required_pkgs, library, character.only = TRUE))


# 1. File path

file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "D:/All/GHG/Manuscript/results/Section3.8_Figure8"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)


# -----------------------------
# 2. Read D3 pond-season dataset
# -----------------------------

if (!file.exists(file_path)) {
  stop("File not found. Please check file_path.")
}

available_sheets <- readxl::excel_sheets(file_path)

if (!"D3_Pond_season" %in% available_sheets) {
  stop("Sheet 'D3_Pond_season' not found in workbook.")
}

d3 <- readxl::read_excel(file_path, sheet = "D3_Pond_season")


# -----------------------------
# 3. Check required columns
# -----------------------------

required_cols <- c(
  "season",
  "season_order",
  "pond_id",
  "pond_type",
  "CH4_mean",
  "N2O_mean",
  "CO2e_mean",
  "CO2e_robust_cv",
  "CO2e_hotspot_90_count",
  "CO2e_hotspot_90_total"
)

missing_cols <- setdiff(required_cols, names(d3))

if (length(missing_cols) > 0) {
  stop(
    paste(
      "Missing required columns in D3_Pond_season:",
      paste(missing_cols, collapse = ", ")
    )
  )
}


# -----------------------------
# 4. Factor order
# -----------------------------

pond_levels <- c("Control", "Polyculture", "IMTA")

season_levels <- c(
  "Pre-monsoon",
  "Monsoon",
  "Post-monsoon",
  "After-culture"
)


# -----------------------------
# 5. Build pond type × season indicators
# -----------------------------

figure8_data <- d3 %>%
  mutate(
    pond_type = factor(pond_type, levels = pond_levels),
    season = factor(season, levels = season_levels)
  ) %>%
  filter(
    !is.na(pond_type),
    !is.na(season)
  ) %>%
  group_by(pond_type, season, season_order) %>%
  summarise(
    n_ponds = n_distinct(pond_id),
    
    CO2e_mean = mean(CO2e_mean, na.rm = TRUE),
    CH4_mean  = mean(CH4_mean, na.rm = TRUE),
    N2O_mean  = mean(N2O_mean, na.rm = TRUE),
    
    hotspot_count = sum(CO2e_hotspot_90_count, na.rm = TRUE),
    hotspot_total = sum(CO2e_hotspot_90_total, na.rm = TRUE),
    
    hotspot_probability = ifelse(
      hotspot_total > 0,
      hotspot_count / hotspot_total,
      NA_real_
    ),
    
    robust_CV = mean(CO2e_robust_cv, na.rm = TRUE),
    
    .groups = "drop"
  )


# -----------------------------
# 6. Recovery toward Control
# -----------------------------
# Recovery is defined as closeness to the season-specific Control CO2e mean.
# Higher value = better recovery.
# Control itself gets 0 because distance from Control is zero.
# Other systems get negative values depending on distance from Control.

control_reference <- figure8_data %>%
  filter(pond_type == "Control") %>%
  select(
    season,
    Control_CO2e_mean = CO2e_mean
  )

figure8_data <- figure8_data %>%
  left_join(control_reference, by = "season") %>%
  mutate(
    recovery_to_control =
      -abs(log1p(CO2e_mean) - log1p(Control_CO2e_mean))
  )


# -----------------------------
# 7. Standardization helper
# -----------------------------

safe_z <- function(x) {
  s <- sd(x, na.rm = TRUE)
  m <- mean(x, na.rm = TRUE)
  
  if (is.na(s) || s == 0) {
    return(rep(0, length(x)))
  } else {
    return((x - m) / s)
  }
}


# -----------------------------
# 8. Climate-smart score calculation
# -----------------------------

indicators <- c(
  "CO2e_mean",
  "CH4_mean",
  "N2O_mean",
  "hotspot_probability",
  "robust_CV",
  "recovery_to_control"
)

lower_is_better <- c(
  "CO2e_mean",
  "CH4_mean",
  "N2O_mean",
  "hotspot_probability",
  "robust_CV"
)

higher_is_better <- c("recovery_to_control")


climate_calc <- figure8_data %>%
  mutate(
    across(
      all_of(indicators),
      safe_z,
      .names = "Z_{.col}"
    )
  )

for (ind in indicators) {
  
  z_col <- paste0("Z_", ind)
  perf_col <- paste0("Performance_", ind)
  
  if (ind %in% lower_is_better) {
    climate_calc[[perf_col]] <- -climate_calc[[z_col]]
  } else {
    climate_calc[[perf_col]] <- climate_calc[[z_col]]
  }
}

performance_cols <- paste0("Performance_", indicators)

climate_calc <- climate_calc %>%
  mutate(
    climate_smart_score = rowMeans(
      across(all_of(performance_cols)),
      na.rm = TRUE
    ),
    rank = rank(-climate_smart_score, ties.method = "min")
  ) %>%
  arrange(rank)


# -----------------------------
# 9. Save calculation table for checking
# -----------------------------

table7_check <- climate_calc %>%
  select(
    rank,
    pond_type,
    season,
    climate_smart_score,
    CO2e_mean,
    CH4_mean,
    N2O_mean,
    hotspot_probability,
    robust_CV,
    recovery_to_control,
    n_ponds
  )

write.csv(
  table7_check,
  file.path(output_dir, "Figure8_climate_smart_score_check_table.csv"),
  row.names = FALSE
)


# -----------------------------
# 10. Prepare heatmap data
# -----------------------------

heatmap_data <- climate_calc %>%
  mutate(
    season = factor(season, levels = season_levels),
    pond_type = factor(pond_type, levels = pond_levels),
    
    # Reverse y-axis so Control appears at top
    pond_type_plot = factor(as.character(pond_type), levels = rev(pond_levels)),
    
    label_value = sprintf("%.2f", climate_smart_score)
  )

max_abs_score <- max(abs(heatmap_data$climate_smart_score), na.rm = TRUE)


# -----------------------------
# 11. Figure 8 heatmap
# -----------------------------

figure8 <- ggplot(
  heatmap_data,
  aes(
    x = season,
    y = pond_type_plot,
    fill = climate_smart_score
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.9
  ) +
  geom_text(
    aes(label = label_value),
    size = 4,
    color = "black"
  ) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-max_abs_score, max_abs_score),
    name = "Climate-smart\nscore"
  ) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(
    expand = c(0, 0),
    name = "Pond type"
  ) +
  labs(
    x = "Season",
    y = "Pond type"
  ) +
  coord_equal() +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      vjust = 1,
      color = "black"
    ),
    axis.text.y = element_text(color = "black"),
    axis.title.x = element_text(color = "black", face = "plain"),
    axis.title.y = element_text(color = "black", face = "bold"),
    
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.6
    ),
    
    legend.title = element_text(size = 12, face = "plain"),
    legend.text = element_text(size = 12),
    
    plot.margin = margin(6, 8, 6, 6)
  )


# -----------------------------
# 12. Display figure
# -----------------------------

print(figure8)


# -----------------------------
# 13. Save Figure 8
# -----------------------------

ggsave(
  filename = file.path(output_dir, "Figure_8_ClimateSmart_Heatmap.tiff"),
  plot = figure8,
  width = 9,
  height = 3.8,
  dpi = 600,
)


# -----------------------------
# 14. Print heatmap values in console
# -----------------------------

heatmap_values <- climate_calc %>%
  select(
    pond_type,
    season,
    climate_smart_score
  ) %>%
  mutate(
    climate_smart_score = round(climate_smart_score, 3)
  ) %>%
  tidyr::pivot_wider(
    names_from = season,
    values_from = climate_smart_score
  ) %>%
  arrange(factor(pond_type, levels = pond_levels))

print(heatmap_values)

cat("\nFigure 8 saved in:\n", output_dir, "\n")
