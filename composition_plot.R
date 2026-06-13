
# Figure 6: Gas composition and climate trade-offs


packages <- c("readxl", "dplyr", "tidyr", "ggplot2", "scales")

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

if (length(new_packages) > 0) {
  install.packages(new_packages, dependencies = TRUE)
}

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# 1. File path

file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

out_dir <- "Figure6_outputs"

if (!dir.exists(out_dir)) {
  dir.create(out_dir)
}

# 2. Read D2 24-h replicate data
d2 <- read_excel(file_path, sheet = "D2_24h_replicate")


# -----------------------------
# 3. Check required columns
# -----------------------------

required_cols <- c(
  "season",
  "season_order",
  "pond_type",
  "CH4_24h_g_ha_day",
  "N2O_24h_g_ha_day",
  "CO2_24h_g_ha_day"
)

missing_cols <- setdiff(required_cols, names(d2))

if (length(missing_cols) > 0) {
  stop(
    paste(
      "Missing required columns:",
      paste(missing_cols, collapse = ", ")
    )
  )
}


# -----------------------------
# 4. Recalculate gas CO2e components
# -----------------------------
# Do not average percentage columns here.
# First calculate gas components, then pool components by PondType x Season.

d2_components <- d2 %>%
  mutate(
    CH4_CO2e_component = 25 * CH4_24h_g_ha_day,
    N2O_CO2e_component = 298 * N2O_24h_g_ha_day,
    CO2_CO2e_component = CO2_24h_g_ha_day,
    
    CO2e_recalculated = CH4_CO2e_component +
      N2O_CO2e_component +
      CO2_CO2e_component
  ) %>%
  filter(
    !is.na(pond_type),
    !is.na(season),
    !is.na(CH4_CO2e_component),
    !is.na(N2O_CO2e_component),
    !is.na(CO2_CO2e_component),
    CO2e_recalculated > 0
  )


# -----------------------------
# 5. Create corrected Figure 6 table
# -----------------------------
# Correct method:
# share = pooled gas CO2e component / pooled total CO2e component
#
# This is mathematically identical to:
# share = mean component / sum of mean components
# because each PondType x Season group has equal n.

fig6_data_wide <- d2_components %>%
  group_by(pond_type, season, season_order) %>%
  summarise(
    n = n(),
    
    CH4_component_sum = sum(CH4_CO2e_component, na.rm = TRUE),
    N2O_component_sum = sum(N2O_CO2e_component, na.rm = TRUE),
    CO2_component_sum = sum(CO2_CO2e_component, na.rm = TRUE),
    
    CO2e_sum = sum(CO2e_recalculated, na.rm = TRUE),
    CO2e_mean = mean(CO2e_recalculated, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  mutate(
    CH4_share_percent = (CH4_component_sum / CO2e_sum) * 100,
    N2O_share_percent = (N2O_component_sum / CO2e_sum) * 100,
    CO2_share_percent = (CO2_component_sum / CO2e_sum) * 100,
    
    total_share_check = CH4_share_percent +
      N2O_share_percent +
      CO2_share_percent,
    
    Dominant_component = case_when(
      CH4_share_percent >= N2O_share_percent &
        CH4_share_percent >= CO2_share_percent ~ "CH4",
      N2O_share_percent >= CH4_share_percent &
        N2O_share_percent >= CO2_share_percent ~ "N2O",
      TRUE ~ "CO2"
    )
  ) %>%
  mutate(
    PondType = factor(
      pond_type,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    Season = factor(
      season,
      levels = c(
        "Pre-monsoon",
        "Monsoon",
        "Post-monsoon",
        "After-culture"
      )
    )
  ) %>%
  arrange(Season, PondType) %>%
  select(
    PondType,
    Season,
    season_order,
    n,
    CH4_share_percent,
    N2O_share_percent,
    CO2_share_percent,
    total_share_check,
    CO2e_mean,
    Dominant_component
  )


# -----------------------------
# 6. Convert to long format for plotting
# -----------------------------

fig6_data_long <- fig6_data_wide %>%
  pivot_longer(
    cols = c(
      CH4_share_percent,
      N2O_share_percent,
      CO2_share_percent
    ),
    names_to = "Gas",
    values_to = "Share_percent"
  ) %>%
  mutate(
    Gas = recode(
      Gas,
      "CH4_share_percent" = "CH4",
      "N2O_share_percent" = "N2O",
      "CO2_share_percent" = "CO2"
    ),
    Gas = factor(Gas, levels = c("CH4", "N2O", "CO2"))
  )


# -----------------------------
# 7. Export corrected data
# -----------------------------

write.csv(
  fig6_data_wide,
  file.path(out_dir, "Figure6_corrected_data_wide_matches_Table5A.csv"),
  row.names = FALSE
)

write.csv(
  fig6_data_long,
  file.path(out_dir, "Figure6_corrected_data_long_matches_Table5A.csv"),
  row.names = FALSE
)


# -----------------------------
# 8. Print corrected values for checking
# -----------------------------

print(fig6_data_wide)

# Optional check:
# Every row should be exactly or very close to 100.
summary(fig6_data_wide$total_share_check)


# -----------------------------
# 9. Create corrected Figure 6
# -----------------------------

figure6 <- ggplot(
  fig6_data_long,
  aes(
    x = PondType,
    y = Share_percent,
    fill = Gas
  )
) +
  geom_col(
    width = 0.72,
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(
      label = ifelse(
        Share_percent >= 5,
        paste0(round(Share_percent, 1), "%"),
        ""
      )
    ),
    position = position_stack(vjust = 0.5),
    size = 3.2,
    color = "black"
  ) +
  facet_wrap(
    ~ Season,
    nrow = 1
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_manual(
    values = c(
      "CH4" = "#1b9e77",
      "N2O" = "#d95f02",
      "CO2" = "#7570b3"
    ),
    labels = c(
      expression(CH[4]),
      expression(N[2]*O),
      expression(CO[2])
    )
  ) +
  labs(
    x = "Pond type",
    y = expression("Contribution to " * CO[2] * "e (%)"),
    fill = "Gas"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 12),
    axis.title.x = element_text(face = "plain"),
    axis.title.y = element_text(face = "bold"),
    axis.text.x = element_text(angle = 35, hjust = 1),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold", size = 12),
    strip.background = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )


# -----------------------------
# 10. Show and save figure
# -----------------------------

print(figure6)

ggsave(
  filename = file.path(out_dir, "Figure6_corrected_100pct_stacked_bar_matches_Table5A.tiff"),
  plot = figure6,
  width = 11,
  height = 5.5,
  dpi = 600,
  bg = "white"
)

