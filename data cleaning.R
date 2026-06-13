
# Figure S1. Data-cleaning workflow

packages_needed <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "tibble"
)

installed_packages <- rownames(installed.packages())

for (pkg in packages_needed) {
  if (!pkg %in% installed_packages) {
    install.packages(pkg)
  }
}

library(readxl)
library(dplyr)
library(ggplot2)
library(tibble)

# 2. File path and output folder

excel_file <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "Supplementary_Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir)
}


############################
# 3. Read sheets
############################

D0 <- read_excel(excel_file, sheet = "D0_Raw_long")
D1 <- read_excel(excel_file, sheet = "D1_Period_level")
D2 <- read_excel(excel_file, sheet = "D2_24h_replicate")
D3 <- read_excel(excel_file, sheet = "D3_Pond_season")
D4 <- read_excel(excel_file, sheet = "D4_Culture_transition")


############################
# 4. Get record counts
############################

n_D0 <- nrow(D0)
n_D1 <- nrow(D1)
n_D2 <- nrow(D2)
n_D3 <- nrow(D3)
n_D4 <- nrow(D4)


############################
# 5. Build workflow text
############################

workflow_boxes <- tibble(
  x = 0.5,
  y = c(5, 4, 3, 2, 1),
  label = c(
    paste0(
      "D0 Raw long gas records\n",
      "n = ", n_D0, "\n",
      "18 ponds × 4 seasons × 3 replicates ×\n",
      "2 photoperiods × 3 gases"
    ),
    paste0(
      "D1 Period-level day/night records\n",
      "n = ", n_D1, "\n",
      "Raw gas values harmonized into\n",
      "CH4, N2O, and CO2 period records"
    ),
    paste0(
      "D2 24 h replicate records\n",
      "n = ", n_D2, "\n",
      "Day + night integrated to 24 h flux\n",
      "and CO2e metrics"
    ),
    paste0(
      "D3 Pond-season summaries\n",
      "n = ", n_D3, "\n",
      "Mean, median, SD, CV, MAD, and\n",
      "hotspot metrics by pond × season"
    ),
    paste0(
      "D4 Culture-transition summaries\n",
      "n = ", n_D4, "\n",
      "Active-culture vs after-culture\n",
      "summaries across pond systems"
    )
  )
)

arrow_data <- tibble(
  x = 0.5,
  xend = 0.5,
  y = c(4.63, 3.63, 2.63, 1.63),
  yend = c(4.37, 3.37, 2.37, 1.37)
)


############################
# 6. Create Figure S1
############################

fig_s1 <- ggplot() +
  geom_label(
    data = workflow_boxes,
    aes(x = x, y = y, label = label),
    fill = "white",
    colour = "black",
    label.size = 0.7,
    size = 4.4,
    lineheight = 0.95,
    label.padding = unit(0.60, "lines")
  ) +
  geom_segment(
    data = arrow_data,
    aes(x = x, y = y, xend = xend, yend = yend),
    linewidth = 0.8,
    colour = "black",
    arrow = arrow(length = unit(0.22, "cm"))
  ) +
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0.45, 5.55),
    clip = "off"
  ) +
  theme_void(base_size = 14) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 35,
      margin = margin(b = 25)
    ),
    plot.margin = margin(20, 25, 20, 25)
  )

print(fig_s1)


############################
# 7. Save outputs
############################
ggsave(
  filename = file.path(output_dir, "Figure_S1_Data_cleaning_workflow.tiff"),
  plot = fig_s1,
  width = 10,
  height = 10,
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

