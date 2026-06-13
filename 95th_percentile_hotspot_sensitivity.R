
# Figure format:
#   Rows    = hotspot definition: 90th percentile and 95th percentile
#   Columns = season
#   Bars    = observed hotspot percentage by pond type
#   Labels  = hotspot count / total records
#
# Hotspot definitions:
#   Primary hotspot     = CO2e_24h > season-specific 90th percentile
#   Sensitivity hotspot = CO2e_24h > season-specific 95th percentile

packages <- c("readxl", "dplyr", "tidyr", "ggplot2", "scales")

install_if_missing <- function(pkgs) {
  missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(missing_pkgs) > 0) {
    install.packages(missing_pkgs, dependencies = TRUE)
  }
}
install_if_missing(packages)

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# -----------------------------
# 1. File paths
# -----------------------------
file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

if (!file.exists(file_path)) {
  message("Workbook not found at file_path. Please select AnalysisReady_IMTA_GHG_Dataset v1(8).xlsx manually.")
  file_path <- file.choose()
}

output_dir <- "D:/All/GHG/Manuscript/results/Section3.7_FigureS6"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------
# 2. Read and check D2 dataset
# -----------------------------
d2_raw <- readxl::read_excel(file_path, sheet = "D2_24h_replicate")

required_d2 <- c(
  "season",
  "pond_type",
  "pond_id",
  "replicate_index",
  "CO2e_24h_g_ha_day_workbook_GWP"
)

missing_d2 <- setdiff(required_d2, names(d2_raw))
if (length(missing_d2) > 0) {
  stop("Missing required columns in D2_24h_replicate: ", paste(missing_d2, collapse = ", "))
}

pond_levels <- c("Control", "Polyculture", "IMTA")
season_levels <- c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")

d2 <- d2_raw %>%
  dplyr::rename(
    Season = season,
    PondType = pond_type,
    PondID = pond_id,
    Replicate = replicate_index,
    CO2e_24h = CO2e_24h_g_ha_day_workbook_GWP
  ) %>%
  dplyr::mutate(
    Season = factor(Season, levels = season_levels),
    PondType = factor(PondType, levels = pond_levels),
    PondID = factor(PondID),
    Replicate = factor(Replicate),
    CO2e_24h = as.numeric(CO2e_24h)
  ) %>%
  dplyr::filter(
    !is.na(Season),
    !is.na(PondType),
    !is.na(PondID),
    is.finite(CO2e_24h)
  )

if (nrow(d2) == 0) {
  stop("No usable rows found after filtering D2_24h_replicate.")
}

cat("\nDataset check for Supplementary Figure S6\n")
cat("Rows used from D2_24h_replicate:", nrow(d2), "\n")
cat("Expected structure: 18 ponds x 4 seasons x 3 replicates = 216 records\n")
cat("Pond types:", paste(levels(droplevels(d2$PondType)), collapse = ", "), "\n")
cat("Seasons:", paste(levels(droplevels(d2$Season)), collapse = ", "), "\n")
cat("CO2e range:", round(min(d2$CO2e_24h, na.rm = TRUE), 3), "to", round(max(d2$CO2e_24h, na.rm = TRUE), 3), "\n")

# -----------------------------
# 3. Recalculate season-specific 90th and 95th percentile thresholds
# -----------------------------
hotspot_thresholds <- d2 %>%
  dplyr::group_by(Season) %>%
  dplyr::summarise(
    CO2e_p90_season = stats::quantile(CO2e_24h, probs = 0.90, na.rm = TRUE, type = 7),
    CO2e_p95_season = stats::quantile(CO2e_24h, probs = 0.95, na.rm = TRUE, type = 7),
    n_records = dplyr::n(),
    .groups = "drop"
  )

d2 <- d2 %>%
  dplyr::left_join(hotspot_thresholds, by = "Season") %>%
  dplyr::mutate(
    Hotspot90 = as.integer(CO2e_24h > CO2e_p90_season),
    Hotspot95 = as.integer(CO2e_24h > CO2e_p95_season)
  )

cat("\nSeason-specific CO2e thresholds used for hotspot sensitivity:\n")
print(hotspot_thresholds)

# -----------------------------
# 4. Optional validation against workbook hotspot columns
# -----------------------------
as_binary_flag <- function(x) {
  if (is.logical(x)) {
    return(as.integer(x))
  }
  if (is.numeric(x)) {
    return(as.integer(x))
  }
  x_chr <- tolower(trimws(as.character(x)))
  as.integer(x_chr %in% c("true", "t", "yes", "y", "1"))
}

if (all(c("CO2e_hotspot_90pct_season", "CO2e_hotspot_95pct_season") %in% names(d2_raw))) {
  workbook_hotspots <- d2_raw %>%
    dplyr::transmute(
      D2_row = dplyr::row_number(),
      Workbook_Hotspot90 = as_binary_flag(CO2e_hotspot_90pct_season),
      Workbook_Hotspot95 = as_binary_flag(CO2e_hotspot_95pct_season)
    )
  
  validation_check <- d2 %>%
    dplyr::mutate(D2_row = dplyr::row_number()) %>%
    dplyr::left_join(workbook_hotspots, by = "D2_row") %>%
    dplyr::summarise(
      mismatches_90th = sum(Hotspot90 != Workbook_Hotspot90, na.rm = TRUE),
      mismatches_95th = sum(Hotspot95 != Workbook_Hotspot95, na.rm = TRUE)
    )
  
  cat("\nValidation against workbook hotspot flags:\n")
  print(validation_check)
}

# -----------------------------
# 5. Build observed hotspot sensitivity summary
# -----------------------------
sensitivity_long <- d2 %>%
  dplyr::select(
    Season,
    PondType,
    PondID,
    Replicate,
    CO2e_24h,
    Hotspot90,
    Hotspot95
  ) %>%
  tidyr::pivot_longer(
    cols = c(Hotspot90, Hotspot95),
    names_to = "Hotspot_definition",
    values_to = "Hotspot"
  ) %>%
  dplyr::mutate(
    Hotspot_definition = dplyr::recode(
      Hotspot_definition,
      Hotspot90 = "90th percentile\nhotspot percentage",
      Hotspot95 = "95th percentile\nhotspot percentage"
    ),
    Hotspot_definition = factor(
      Hotspot_definition,
      levels = c(
        "90th percentile\nhotspot percentage",
        "95th percentile\nhotspot percentage"
      )
    )
  )

sensitivity_summary <- sensitivity_long %>%
  dplyr::group_by(Hotspot_definition, Season, PondType) %>%
  dplyr::summarise(
    hotspot_count = sum(Hotspot, na.rm = TRUE),
    total_records = dplyr::n(),
    hotspot_percent = 100 * hotspot_count / total_records,
    label = paste0(hotspot_count, "/", total_records),
    .groups = "drop"
  ) %>%
  tidyr::complete(
    Hotspot_definition,
    Season = factor(season_levels, levels = season_levels),
    PondType = factor(pond_levels, levels = pond_levels),
    fill = list(
      hotspot_count = 0,
      total_records = 0,
      hotspot_percent = 0,
      label = "0/0"
    )
  ) %>%
  dplyr::mutate(
    Season = factor(Season, levels = season_levels),
    PondType = factor(PondType, levels = pond_levels),
    Hotspot_definition = factor(
      Hotspot_definition,
      levels = c(
        "90th percentile\nhotspot percentage",
        "95th percentile\nhotspot percentage"
      )
    ),
    label_y = dplyr::if_else(hotspot_percent == 0, 1.4, hotspot_percent + 1.2)
  )

cat("\nObserved 90th vs 95th hotspot sensitivity summary:\n")
print(
  sensitivity_summary %>%
    dplyr::arrange(Hotspot_definition, Season, PondType)
)

cat("\nOverall hotspot count by pond type and definition:\n")
print(
  sensitivity_long %>%
    dplyr::group_by(Hotspot_definition, PondType) %>%
    dplyr::summarise(
      hotspots = sum(Hotspot, na.rm = TRUE),
      total = dplyr::n(),
      percent = round(100 * hotspots / total, 1),
      .groups = "drop"
    )
)

# Save source data used in the figure
utils::write.csv(
  hotspot_thresholds,
  file.path(output_dir, "FigureS6_season_specific_CO2e_thresholds.csv"),
  row.names = FALSE
)

utils::write.csv(
  sensitivity_summary,
  file.path(output_dir, "FigureS6_90_vs_95_hotspot_sensitivity_summary.csv"),
  row.names = FALSE
)

utils::write.csv(
  sensitivity_long,
  file.path(output_dir, "FigureS6_record_level_hotspot_sensitivity_data.csv"),
  row.names = FALSE
)

# -----------------------------
# 6. Figure style
# -----------------------------
pond_cols <- c(
  "Control" = "#4C78A8",
  "Polyculture" = "#F58518",
  "IMTA" = "#54A24B"
)

y_upper <- max(40, ceiling((max(sensitivity_summary$hotspot_percent, na.rm = TRUE) + 5) / 5) * 5)

base_theme <- ggplot2::theme_bw(base_size = 12) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_line(linewidth = 0.20, color = "grey88"),
    
    # Remove grey facet boxes
    strip.background = ggplot2::element_blank(),
    strip.placement = "outside",
    strip.text.x = ggplot2::element_text(face = "bold", size = 12, color = "black"),
    strip.text.y.left = ggplot2::element_text(face = "plain", size = 11, color = "black", angle = 90),
    
    axis.title = ggplot2::element_text(face = "plain", size = 11, color = "black"),
    axis.text = ggplot2::element_text(size = 10, color = "black"),
    axis.text.x = ggplot2::element_text(angle = 40, hjust = 1),
    
    plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, size = 14),
    legend.position = "none",
    panel.spacing.x = grid::unit(1.0, "lines"),
    panel.spacing.y = grid::unit(1.2, "lines"),
    plot.margin = ggplot2::margin(t = 8, r = 10, b = 8, l = 8)
  )

# -----------------------------
# 7. Create Figure S6
# -----------------------------
figureS6 <- ggplot2::ggplot(
  sensitivity_summary,
  ggplot2::aes(x = PondType, y = hotspot_percent, fill = PondType)
) +
  ggplot2::geom_col(
    width = 0.68,
    alpha = 0.72,
    color = "grey30",
    linewidth = 0.35
  ) +
  ggplot2::geom_text(
    ggplot2::aes(y = pmin(label_y, y_upper - 0.8), label = label),
    size = 3.2,
    color = "black"
  ) +
  ggplot2::facet_grid(
    rows = ggplot2::vars(Hotspot_definition),
    cols = ggplot2::vars(Season),
    switch = "y"
  ) +
  ggplot2::scale_fill_manual(values = pond_cols, drop = FALSE) +
  ggplot2::scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    breaks = seq(0, y_upper, by = 5),
    limits = c(0, y_upper),
    expand = ggplot2::expansion(mult = c(0, 0.03))
  ) +
  ggplot2::labs(
    x = NULL,
    y = NULL
  ) +
  base_theme

print(figureS6)


# 8. Save outputs
ggplot2::ggsave(
  filename = file.path(output_dir, "FigureS6_95th_percentile_hotspot_sensitivity.tiff"),
  plot = figureS6,
  width = 12,
  height = 7,
  dpi = 600
)

cat("\nFigure S6 completed successfully. Files saved to:\n")
cat(output_dir, "\n")

cat("\nExpected key pattern from the current dataset:\n")
cat("90th definition: Control = 3/72, Polyculture = 17/72, IMTA = 4/72\n")
cat("95th definition: Control = 2/72, Polyculture = 8/72, IMTA = 2/72\n")