
# Figure S2. Raw pond-by-pond CO2e profiles

packages_needed <- c(
  "readxl",
  "dplyr",
  "ggplot2",
  "stringr",
  "tibble",
  "scales",
  "ggrepel"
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
library(stringr)
library(tibble)
library(scales)
library(ggrepel)



# 2. File path

excel_file <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "Supplementary_Figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir)
}

# 3. Read D2 replicate-level data

D2 <- read_excel(excel_file, sheet = "D2_24h_replicate")

# 4. Define plotting order
season_order <- c(
  "Pre-monsoon",
  "Monsoon",
  "Post-monsoon",
  "After-culture"
)

control_ponds <- paste0("Control ", 1:6)

polyculture_ponds <- c(
  "Pond 1",
  "Pond 8",
  "Pond 9",
  "Pond 10",
  "Pond 11",
  "Pond 12"
)

imta_ponds <- c(
  "Pond 2",
  "Pond 3",
  "Pond 4",
  "Pond 5",
  "Pond 6",
  "Pond 7"
)

pond_order <- c(
  control_ponds,
  polyculture_ponds,
  imta_ponds
)

# 5. Prepare raw replicate-level data
fig_s2_raw <- D2 %>%
  transmute(
    pond_type = pond_type,
    pond_id = pond_id,
    season = season,
    replicate_index = replicate_index,
    CO2e_24h = CO2e_24h_g_ha_day_workbook_GWP
  ) %>%
  filter(!is.na(CO2e_24h)) %>%
  mutate(
    pond_type = factor(
      pond_type,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    pond_id = factor(
      pond_id,
      levels = pond_order
    ),
    season = factor(
      season,
      levels = season_order
    ),
    season_index = as.numeric(season)
  )

# Log-scale check
if (any(fig_s2_raw$CO2e_24h <= 0, na.rm = TRUE)) {
  stop(
    "Some CO2e values are zero or negative. ",
    "A log10 y-axis cannot be used unless these values are handled first."
  )
}
# 6. Calculate pond-season means

fig_s2_mean <- fig_s2_raw %>%
  group_by(pond_type, pond_id, season, season_index) %>%
  summarise(
    CO2e_mean = mean(CO2e_24h, na.rm = TRUE),
    .groups = "drop"
  )

# Labels at the last season for each pond
fig_s2_labels <- fig_s2_mean %>%
  group_by(pond_type, pond_id) %>%
  filter(season_index == max(season_index, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    pond_label = case_when(
      str_detect(as.character(pond_id), "Control") ~
        str_replace(as.character(pond_id), "Control ", "C"),
      TRUE ~ str_replace(as.character(pond_id), "Pond ", "P")
    )
  )

# 7.  Figure S2

fig_s2 <- ggplot() +
  # Raw replicate-level observations
  geom_point(
    data = fig_s2_raw,
    aes(
      x = season_index,
      y = CO2e_24h
    ),
    position = position_jitter(
      width = 0.045,
      height = 0
    ),
    colour = "grey45",
    alpha = 0.35,
    size = 1.4
  ) +
  # Pond-season mean lines
  geom_line(
    data = fig_s2_mean,
    aes(
      x = season_index,
      y = CO2e_mean,
      group = pond_id,
      colour = pond_id
    ),
    linewidth = 0.75,
    alpha = 0.95
  ) +
  # Pond-season mean points
  geom_point(
    data = fig_s2_mean,
    aes(
      x = season_index,
      y = CO2e_mean,
      colour = pond_id
    ),
    size = 2.4,
    alpha = 0.95
  ) +
  # Direct labels
  geom_text_repel(
    data = fig_s2_labels,
    aes(
      x = season_index,
      y = CO2e_mean,
      label = pond_label,
      colour = pond_id
    ),
    nudge_x = 0.35,
    direction = "y",
    hjust = 0,
    segment.size = 0.25,
    segment.alpha = 0.6,
    size = 3.2,
    show.legend = FALSE,
    max.overlaps = Inf
  ) +
  facet_wrap(
    ~ pond_type,
    nrow = 1
  ) +
  scale_x_continuous(
    breaks = 1:4,
    labels = season_order,
    limits = c(0.8, 4.75),
    expand = expansion(mult = c(0.02, 0.15))
  ) +
  scale_y_log10(
    breaks = c(
      100,
      300,
      1000,
      3000,
      10000,
      30000,
      100000
    ),
    labels = label_number(big.mark = ",")
  ) +
  annotation_logticks(
    sides = "l",
    linewidth = 0.3
  ) +
  labs(
    x = "Season",
    y = expression(
      CO[2]*"e"[24*h]*" (g ha"^-1*" day"^-1*", log scale)"
    )
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 18,
      margin = margin(b = 10)
    ),
    strip.background = element_rect(
      fill = "grey90",
      colour = "black",
      linewidth = 0.6
    ),
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    axis.title = element_text(
      face = "bold"
    ),
    axis.text.x = element_text(
      angle = 35,
      hjust = 1,
      colour = "black"
    ),
    axis.text.y = element_text(
      colour = "black"
    ),
    panel.grid.major = element_line(
      linewidth = 0.35,
      linetype = "dashed",
      colour = "grey80"
    ),
    panel.grid.minor = element_line(
      linewidth = 0.25,
      linetype = "dashed",
      colour = "grey88"
    ),
    legend.position = "none",
    plot.margin = margin(15, 35, 15, 15)
  ) +
  coord_cartesian(
    clip = "off"
  )

print(fig_s2)

# 8. Save Figure S2

ggsave(
  filename = file.path(output_dir, "Figure_S2_Raw_pond_by_pond_CO2e_profiles.tiff"),
  plot = fig_s2,
  width = 14,
  height = 6,
  dpi = 600,
  bg = "white"
)

