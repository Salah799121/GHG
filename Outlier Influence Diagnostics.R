# ============================================================
#  Figure S5: Outlier Influence Diagnostics

packages <- c("readxl", "dplyr", "ggplot2", "patchwork", "scales")

install_if_missing <- function(pkgs) {
  missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(missing_pkgs) > 0) {
    install.packages(missing_pkgs, dependencies = TRUE)
  }
}
install_if_missing(packages)

library(readxl)
library(dplyr)
library(ggplot2)
library(patchwork)
library(scales)

# 1. File paths

file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

if (!file.exists(file_path)) {
  message("Workbook not found at file_path. Please select AnalysisReady_IMTA_GHG_Dataset v1(8).xlsx manually.")
  file_path <- file.choose()
}

output_dir <- "D:/All/GHG/Manuscript/results/Section3.7_FigureS5"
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

cat("\nDataset check for Figure S5\n")
cat("Rows used from D2_24h_replicate:", nrow(d2), "\n")
cat("Pond types:", paste(levels(droplevels(d2$PondType)), collapse = ", "), "\n")
cat("Seasons:", paste(levels(droplevels(d2$Season)), collapse = ", "), "\n")
cat("CO2e range:", round(min(d2$CO2e_24h, na.rm = TRUE), 3), "to", round(max(d2$CO2e_24h, na.rm = TRUE), 3), "\n")

# -----------------------------
# 3. Recalculate season-specific hotspot thresholds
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
    Hotspot95 = as.integer(CO2e_24h > CO2e_p95_season),
    Hotspot90_label = ifelse(Hotspot90 == 1, "90th hotspot", "Non-hotspot"),
    Hotspot90_label = factor(Hotspot90_label, levels = c("Non-hotspot", "90th hotspot"))
  )

cat("\nSeason-specific CO2e hotspot thresholds:\n")
print(hotspot_thresholds)

cat("\n90th-percentile hotspot count by pond type:\n")
print(
  d2 %>%
    dplyr::group_by(PondType) %>%
    dplyr::summarise(
      Hotspots_90 = sum(Hotspot90, na.rm = TRUE),
      Total = dplyr::n(),
      Hotspot_percent = round(100 * mean(Hotspot90, na.rm = TRUE), 1),
      .groups = "drop"
    )
)

# -----------------------------
# 4. Outlier influence diagnostic model
# -----------------------------
outlier_data <- d2 %>%
  dplyr::mutate(
    Observation = dplyr::row_number(),
    log1p_CO2e = log1p(CO2e_24h)
  )

outlier_lm <- stats::lm(log1p_CO2e ~ PondType * Season, data = outlier_data)

outlier_data <- outlier_data %>%
  dplyr::mutate(
    Fitted = stats::fitted(outlier_lm),
    Studentized_residual = stats::rstudent(outlier_lm),
    Cooks_D = stats::cooks.distance(outlier_lm),
    Leverage = stats::hatvalues(outlier_lm),
    Influence_threshold = 4 / dplyr::n(),
    High_Cooks_D = Cooks_D > Influence_threshold,
    Extreme_studentized_residual = abs(Studentized_residual) > 3
  )

top_influence_records <- outlier_data %>%
  dplyr::arrange(dplyr::desc(Cooks_D)) %>%
  dplyr::slice_head(n = 15) %>%
  dplyr::select(
    Observation,
    Season,
    PondType,
    PondID,
    Replicate,
    CO2e_24h,
    CO2e_p90_season,
    CO2e_p95_season,
    Hotspot90,
    Hotspot95,
    log1p_CO2e,
    Fitted,
    Studentized_residual,
    Cooks_D,
    Leverage,
    High_Cooks_D,
    Extreme_studentized_residual
  )

cat("\nTop 15 influential records by Cook's distance:\n")
print(top_influence_records)

utils::write.csv(
  outlier_data,
  file.path(output_dir, "FigureS5_outlier_diagnostic_plot_data.csv"),
  row.names = FALSE
)

utils::write.csv(
  top_influence_records,
  file.path(output_dir, "FigureS5_top_influence_records.csv"),
  row.names = FALSE
)

# -----------------------------
# 5. Figure style
# -----------------------------
pond_cols <- c(
  "Control" = "#4C78A8",
  "Polyculture" = "#F58518",
  "IMTA" = "#54A24B"
)

base_theme <- ggplot2::theme_bw(base_size = 12) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_line(linewidth = 0.20, color = "grey88"),
    strip.background = ggplot2::element_blank(),
    strip.placement = "outside",
    strip.text = ggplot2::element_text(face = "bold", size = 12, color = "black"),
    axis.title = ggplot2::element_text(face = "plain", size = 12, color = "black"),
    axis.text = ggplot2::element_text(size = 9, color = "black"),
    plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, size = 12),
    plot.tag = ggplot2::element_text(face = "bold", size = 12),
    legend.position = "bottom",
    legend.title = ggplot2::element_blank(),
    legend.box = "horizontal"
  )

# -----------------------------
# 6. Panel A: Cook's distance
# -----------------------------
s5a <- ggplot2::ggplot(
  outlier_data,
  ggplot2::aes(x = Observation, y = Cooks_D)
) +
  ggplot2::geom_point(
    ggplot2::aes(color = PondType, shape = Hotspot90_label),
    size = 1.9,
    alpha = 0.80,
    stroke = 0.65
  ) +
  ggplot2::geom_hline(
    yintercept = unique(outlier_data$Influence_threshold),
    linetype = "dashed",
    linewidth = 0.35,
    color = "black"
  ) +
  ggplot2::scale_color_manual(values = pond_cols, drop = FALSE) +
  ggplot2::scale_shape_manual(values = c("Non-hotspot" = 16, "90th hotspot" = 1), drop = FALSE) +
  ggplot2::labs(
    x = "Observation index",
    y = "Cook's D"
  ) +
  base_theme

# -----------------------------
# 7. Panel B: Studentized residuals vs fitted values
# -----------------------------
s5b <- ggplot2::ggplot(
  outlier_data,
  ggplot2::aes(x = Fitted, y = Studentized_residual)
) +
  ggplot2::geom_point(
    ggplot2::aes(color = PondType, shape = Hotspot90_label),
    size = 1.9,
    alpha = 0.80,
    stroke = 0.65
  ) +
  ggplot2::geom_hline(yintercept = 0, linetype = "solid", linewidth = 0.30, color = "black") +
  ggplot2::geom_hline(yintercept = c(-3, 3), linetype = "dashed", linewidth = 0.35, color = "black") +
  ggplot2::scale_color_manual(values = pond_cols, drop = FALSE) +
  ggplot2::scale_shape_manual(values = c("Non-hotspot" = 16, "90th hotspot" = 1), drop = FALSE) +
  ggplot2::labs(
    x = expression("Fitted log(1 + "*CO[2]*"e)"),
    y = "Studentized residual"
  ) +
  base_theme

# -----------------------------
# 8. Panel C: Raw CO2e distribution and hotspot records
# -----------------------------
outlier_data_positive <- outlier_data %>%
  dplyr::filter(is.finite(CO2e_24h), CO2e_24h > 0)

if (nrow(outlier_data_positive) < nrow(outlier_data)) {
  warning(nrow(outlier_data) - nrow(outlier_data_positive), " rows removed from Panel C because CO2e_24h <= 0 or non-finite.")
}

s5c <- ggplot2::ggplot(
  outlier_data_positive,
  ggplot2::aes(x = PondType, y = CO2e_24h)
) +
  ggplot2::geom_boxplot(
    ggplot2::aes(fill = PondType),
    alpha = 0.45,
    width = 0.60,
    outlier.shape = NA,
    linewidth = 0.35,
    color = "grey35"
  ) +
  ggplot2::geom_point(
    ggplot2::aes(color = PondType, shape = Hotspot90_label),
    position = ggplot2::position_jitter(width = 0.13, height = 0),
    size = 1.8,
    alpha = 0.82,
    stroke = 0.65
  ) +
  ggplot2::facet_wrap(~ Season, nrow = 1, strip.position = "bottom") +
  ggplot2::scale_fill_manual(values = pond_cols, drop = FALSE) +
  ggplot2::scale_color_manual(values = pond_cols, drop = FALSE) +
  ggplot2::scale_shape_manual(values = c("Non-hotspot" = 16, "90th hotspot" = 1), drop = FALSE) +
  ggplot2::scale_y_log10(
    labels = scales::comma,
    breaks = scales::trans_breaks("log10", function(x) 10^x),
    minor_breaks = NULL
  ) +
  ggplot2::labs(
    x = "Pond type",
    y = expression(CO[2]*e[24*h]~"(g ha"^{-1}~"day"^{-1}*", log"[10]~"scale)")
  ) +
  ggplot2::guides(
    fill = "none",
    color = ggplot2::guide_legend(order = 1, override.aes = list(shape = 16, size = 3)),
    shape = ggplot2::guide_legend(order = 2, override.aes = list(color = "black", size = 3))
  ) +
  base_theme +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 35, hjust = 1),
    panel.spacing.x = grid::unit(0.85, "lines"),
    plot.margin = ggplot2::margin(t = 5, r = 5, b = 5, l = 5)
  )

# -----------------------------
# 9. Combine and save Figure S5
# -----------------------------
figureS5 <- (s5a | s5b) / s5c +
  patchwork::plot_layout(heights = c(1.00, 1.25), guides = "collect") +
  patchwork::plot_annotation(
    tag_levels = "A"
  ) &
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, size = 12),
    legend.position = "bottom"
  )

print(figureS5)

ggplot2::ggsave(
  filename = file.path(output_dir, "FigureS5_outlier_influence_diagnostics.tiff"),
  plot = figureS5,
  width = 16,
  height = 8,
  dpi = 600
)

cat("\nFigure S5 completed successfully. Files saved to:\n")
cat(output_dir, "\n")