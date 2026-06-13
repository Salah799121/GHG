# Figure S10: Climate-smart ranking sensitivity

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(scales)

# 2. File path

file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"
output_dir <- "D:/All/GHG/Manuscript/results/Section3.8_FigureS10"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 3. Read D3 pond-season dataset
d3 <- readxl::read_excel(file_path, sheet = "D3_Pond_season")


# -----------------------------
# 4. Check required columns
# -----------------------------

required_cols <- c(
  "pond_type",
  "season",
  "season_order",
  "pond_id",
  "CO2e_mean",
  "CH4_mean",
  "N2O_mean",
  "CO2e_hotspot_90_percent",
  "CO2e_robust_cv"
)

missing_cols <- setdiff(required_cols, names(d3))

if (length(missing_cols) > 0) {
  stop(
    "Missing required columns in D3_Pond_season: ",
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
# 6. Build pond type x season summary
# -----------------------------
# D3 already contains pond-season summaries.
# Here, each pond type x season value is calculated as the mean across ponds.

index_data <- d3 %>%
  dplyr::mutate(
    pond_type = factor(pond_type, levels = pond_levels),
    season = factor(season, levels = season_levels)
  ) %>%
  dplyr::group_by(pond_type, season, season_order) %>%
  dplyr::summarise(
    n_pond_seasons = dplyr::n_distinct(pond_id),
    
    CO2e_mean = mean(CO2e_mean, na.rm = TRUE),
    CH4_mean = mean(CH4_mean, na.rm = TRUE),
    N2O_mean = mean(N2O_mean, na.rm = TRUE),
    
    hotspot_probability = mean(CO2e_hotspot_90_percent, na.rm = TRUE) / 100,
    robust_CV = mean(CO2e_robust_cv, na.rm = TRUE),
    
    .groups = "drop"
  )


# -----------------------------
# 7. Calculate recovery toward Control
# -----------------------------
# Recovery definition:
# Higher = closer to season-specific Control CO2e condition.
#
# recovery_to_control =
# - absolute distance from season-specific Control CO2e mean on log scale

control_reference <- index_data %>%
  dplyr::filter(pond_type == "Control") %>%
  dplyr::select(
    season,
    Control_CO2e_mean = CO2e_mean
  )

index_data <- index_data %>%
  dplyr::left_join(control_reference, by = "season") %>%
  dplyr::mutate(
    recovery_to_control =
      -abs(log1p(CO2e_mean) - log1p(Control_CO2e_mean))
  )


# -----------------------------
# 8. Define climate-smart indicators
# -----------------------------

all_indicators <- c(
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

higher_is_better <- c(
  "recovery_to_control"
)


# -----------------------------
# 9. Function to calculate climate-smart score
# -----------------------------

calculate_index <- function(data, indicators_use) {
  
  out <- data
  
  performance_cols <- c()
  
  for (indicator in indicators_use) {
    
    z_col <- paste0("Z_", indicator)
    perf_col <- paste0("Performance_", indicator)
    
    indicator_mean <- mean(out[[indicator]], na.rm = TRUE)
    indicator_sd <- sd(out[[indicator]], na.rm = TRUE)
    
    if (is.na(indicator_sd) || indicator_sd == 0) {
      out[[z_col]] <- 0
    } else {
      out[[z_col]] <- (out[[indicator]] - indicator_mean) / indicator_sd
    }
    
    # Direction adjustment
    # Lower-is-better indicators are multiplied by -1.
    # Higher-is-better indicators are kept positive.
    if (indicator %in% lower_is_better) {
      out[[perf_col]] <- -1 * out[[z_col]]
    } else {
      out[[perf_col]] <- out[[z_col]]
    }
    
    performance_cols <- c(performance_cols, perf_col)
  }
  
  out <- out %>%
    dplyr::mutate(
      climate_smart_score = rowMeans(
        dplyr::select(., dplyr::all_of(performance_cols)),
        na.rm = TRUE
      ),
      rank = rank(-climate_smart_score, ties.method = "min")
    )
  
  return(out)
}


# -----------------------------
# 10. Full climate-smart ranking
# -----------------------------

full_index <- calculate_index(index_data, all_indicators) %>%
  dplyr::arrange(rank, pond_type, season) %>%
  dplyr::mutate(
    system_season = paste(pond_type, season, sep = " | ")
  )


# -----------------------------
# 11. Save Table S14 calculation transparency
# -----------------------------

table_s14 <- full_index %>%
  dplyr::select(
    pond_type,
    season,
    season_order,
    n_pond_seasons,
    
    CO2e_mean,
    CH4_mean,
    N2O_mean,
    hotspot_probability,
    robust_CV,
    Control_CO2e_mean,
    recovery_to_control,
    
    dplyr::starts_with("Z_"),
    dplyr::starts_with("Performance_"),
    
    climate_smart_score,
    rank
  ) %>%
  dplyr::arrange(rank)

write.csv(
  table_s14,
  file.path(output_dir, "Table_S14_ClimateSmart_Ranking_Calculation.csv"),
  row.names = FALSE
)


# -----------------------------
# 12. Build sensitivity scenarios
# -----------------------------
# Full index + leave-one-indicator-out scenarios

scenario_list <- list(
  "Full index" = all_indicators,
  "Drop CO2e" = setdiff(all_indicators, "CO2e_mean"),
  "Drop CH4" = setdiff(all_indicators, "CH4_mean"),
  "Drop N2O" = setdiff(all_indicators, "N2O_mean"),
  "Drop hotspot" = setdiff(all_indicators, "hotspot_probability"),
  "Drop robust CV" = setdiff(all_indicators, "robust_CV"),
  "Drop recovery" = setdiff(all_indicators, "recovery_to_control")
)

sensitivity_data <- purrr::map_dfr(
  names(scenario_list),
  function(scenario_name) {
    
    scenario_index <- calculate_index(
      index_data,
      scenario_list[[scenario_name]]
    ) %>%
      dplyr::mutate(
        scenario = scenario_name,
        system_season = paste(pond_type, season, sep = " | ")
      ) %>%
      dplyr::select(
        scenario,
        pond_type,
        season,
        system_season,
        climate_smart_score,
        rank
      )
    
    scenario_index
  }
)


# -----------------------------
# 13. Order system-season rows by full-index ranking
# -----------------------------

system_order <- full_index %>%
  dplyr::arrange(rank) %>%
  dplyr::pull(system_season)

scenario_order <- names(scenario_list)

sensitivity_data <- sensitivity_data %>%
  dplyr::mutate(
    system_season = factor(system_season, levels = rev(system_order)),
    scenario = factor(scenario, levels = scenario_order)
  )


# -----------------------------
# 14. Save sensitivity data
# -----------------------------

write.csv(
  sensitivity_data,
  file.path(output_dir, "Figure_S10_Ranking_Sensitivity_Data.csv"),
  row.names = FALSE
)


# -----------------------------
# 15. Figure S10: Ranking sensitivity heatmap
# -----------------------------

figure_s10 <- ggplot(
  sensitivity_data,
  aes(
    x = scenario,
    y = system_season,
    fill = rank
  )
) +
  geom_tile(color = "white", linewidth = 0.6) +
  
  geom_text(
    aes(label = rank),
    size = 3.2,
    color = "black"
  ) +
  
  scale_fill_gradient(
    low = "#1a9850",
    high = "#d73027",
    breaks = seq(1, 12, by = 1),
    limits = c(1, 12),
    name = "Rank\n(1 = best)"
  ) +
  
  labs(
    x = "Sensitivity scenario",
    y = "System-season combination"
  ) +
  
  theme_bw(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    
    axis.text.x = element_text(
      angle = 35,
      hjust = 1,
      vjust = 1
    ),
    
    axis.text.y = element_text(size = 12),
    
    axis.title.x = element_text(size = 12, face = "plain"),
    axis.title.y = element_text(size = 12, face = "bold"),
    
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 8),
    
    plot.margin = margin(8, 12, 8, 8)
  )

print(figure_s10)
# -----------------------------
# 16. Save Figure S10
# -----------------------------

ggsave(
  filename = file.path(output_dir, "Figure_S10_ClimateSmart_Ranking_Sensitivity.tiff"),
  plot = figure_s10,
  width = 8.8,
  height = 5.8,
  dpi = 600,
)


# -----------------------------
# 17. Print ranking summary
# -----------------------------

cat("\nFigure S10 created successfully.\n")
cat("Files saved in:\n", output_dir, "\n\n")

cat("Top full-index ranked combinations:\n")
print(
  full_index %>%
    dplyr::select(rank, pond_type, season, climate_smart_score) %>%
    dplyr::arrange(rank)
)

cat("\nSensitivity figure saved as:\n")
cat("Figure_S10_ClimateSmart_Ranking_Sensitivity.png\n")
cat("Figure_S10_ClimateSmart_Ranking_Sensitivity.tiff\n")

