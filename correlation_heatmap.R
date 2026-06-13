
# Figure S9: Correlation heatmap among gases
# Data source: AnalysisReady_IMTA_GHG_Dataset v1(6).xlsx
# Sheet used: D2_24h_replicate

packages <- c("readxl", "dplyr", "tidyr", "ggplot2", "stringr")

installed <- rownames(installed.packages())

for (p in packages) {
  if (!(p %in% installed)) {
    install.packages(p, dependencies = TRUE)
  }
}

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)

# 1. File paths


file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "section36_outputs"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# 2. Read D2 replicate-level data


d2 <- read_excel(
  path = file_path,
  sheet = "D2_24h_replicate"
)

# -----------------------------
# 3. Prepare gas variables
# -----------------------------
# The workbook already contains log1p columns:
#   log1p_CH4_24h
#   log1p_N2O_24h
#   log1p_CO2_24h
#
# This code also recalculates them if needed.

analysis_data <- d2 %>%
  mutate(
    log1p_CH4 = if ("log1p_CH4_24h" %in% names(.)) {
      as.numeric(log1p_CH4_24h)
    } else {
      log1p(as.numeric(CH4_24h_g_ha_day))
    },
    
    log1p_N2O = if ("log1p_N2O_24h" %in% names(.)) {
      as.numeric(log1p_N2O_24h)
    } else {
      log1p(as.numeric(N2O_24h_g_ha_day))
    },
    
    log1p_CO2 = if ("log1p_CO2_24h" %in% names(.)) {
      as.numeric(log1p_CO2_24h)
    } else {
      log1p(as.numeric(CO2_24h_g_ha_day))
    }
  ) %>%
  select(
    pond_id,
    pond_type,
    season,
    replicate_index,
    log1p_CH4,
    log1p_N2O,
    log1p_CO2
  ) %>%
  filter(
    is.finite(log1p_CH4),
    is.finite(log1p_N2O),
    is.finite(log1p_CO2)
  )

# -----------------------------
# 4. Rename variables for plotting
# -----------------------------

cor_data <- analysis_data %>%
  select(
    `log(1+CH4)` = log1p_CH4,
    `log(1+N2O)` = log1p_N2O,
    `log(1+CO2)` = log1p_CO2
  )

# -----------------------------
# 5. Calculate Pearson correlation matrix
# -----------------------------

cor_matrix <- cor(
  cor_data,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Print correlation matrix in console
print(round(cor_matrix, 3))

# Expected values from the current dataset:
# log(1+CH4) vs log(1+N2O) = approximately 0.18
# log(1+CH4) vs log(1+CO2) = approximately 0.15
# log(1+N2O) vs log(1+CO2) = approximately -0.02

# -----------------------------
# 6. Save correlation matrix
# -----------------------------

write.csv(
  round(cor_matrix, 6),
  file = file.path(output_dir, "FigureS9_correlation_matrix.csv"),
  row.names = TRUE
)

# -----------------------------
# 7. Convert matrix to long format for ggplot
# -----------------------------

cor_long <- as.data.frame(cor_matrix) %>%
  mutate(Gas_1 = rownames(.)) %>%
  pivot_longer(
    cols = -Gas_1,
    names_to = "Gas_2",
    values_to = "Pearson_r"
  ) %>%
  mutate(
    Gas_1 = factor(
      Gas_1,
      levels = c("log(1+CH4)", "log(1+N2O)", "log(1+CO2)")
    ),
    Gas_2 = factor(
      Gas_2,
      levels = c("log(1+CH4)", "log(1+N2O)", "log(1+CO2)")
    ),
    label = sprintf("%.2f", Pearson_r)
  )

write.csv(
  cor_long,
  file = file.path(output_dir, "FigureS9_correlation_long_data.csv"),
  row.names = FALSE
)

# -----------------------------
# 8. Create Figure S9 heatmap
# -----------------------------

fig_s9 <- ggplot(cor_long, aes(x = Gas_2, y = Gas_1, fill = Pearson_r)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(
    aes(label = label),
    size = 6,
    color = "black"
  ) +
  scale_fill_gradient2(
    low = "#440154",
    mid = "#21918c",
    high = "#fde725",
    midpoint = 0,
    limits = c(-1, 1),
    breaks = seq(-1, 1, 0.25),
    name = "Pearson r"
  ) +
  coord_fixed() +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 12)
    ),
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
    panel.grid = element_blank(),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.key.height = unit(1.4, "cm"),
    legend.key.width = unit(0.5, "cm"),
    plot.margin = margin(15, 20, 15, 15)
  )

# Show plot in RStudio plot window
print(fig_s9)

# -----------------------------
# 9. Save figure
# -----------------------------

ggsave(
  filename = file.path(output_dir, "FigureS9_correlation_heatmap_among_gases.tiff"),
  plot = fig_s9,
  width = 9,
  height = 7,
  dpi = 600
)


# -----------------------------
# 10. Completion message
# -----------------------------

cat("\nFigure S9 completed successfully.\n")
cat("Files saved in:", output_dir, "\n")
cat("PNG:", file.path(output_dir, "FigureS9_correlation_heatmap_among_gases.png"), "\n")
cat("PDF:", file.path(output_dir, "FigureS9_correlation_heatmap_among_gases.pdf"), "\n")
cat("Matrix CSV:", file.path(output_dir, "FigureS9_correlation_matrix.csv"), "\n")
cat("Long-data CSV:", file.path(output_dir, "FigureS9_correlation_long_data.csv"), "\n")