
# Figure S8: Day-night ratio by pond and season

packages_needed <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "scales",
  "readr"
)

installed <- rownames(installed.packages())

for (pkg in packages_needed) {
  if (!pkg %in% installed) {
    install.packages(pkg)
  }
}

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(readr)

# -----------------------------
# 1. Helper function for log-scale minor breaks
# -----------------------------

log10_minor_break <- function() {
  function(limits) {
    limits <- limits[is.finite(limits)]
    
    if (length(limits) < 2) {
      return(NULL)
    }
    
    min_power <- floor(log10(min(limits)))
    max_power <- ceiling(log10(max(limits)))
    
    minor_breaks <- as.vector(
      outer(1:9, 10^(min_power:max_power))
    )
    
    minor_breaks[
      minor_breaks >= min(limits) &
        minor_breaks <= max(limits)
    ]
  }
}

# 2. File path and output folder

# Change this if your Excel file is in another folder.
file_path <-"D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "Section3.5_FigureS8_outputs"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# -----------------------------
# 3. Read D1 period-level data
# -----------------------------

d1 <- read_excel(file_path, sheet = "D1_Period_level")

# -----------------------------
# 4. Define factor orders
# -----------------------------

season_levels <- c(
  "Pre-monsoon",
  "Monsoon",
  "Post-monsoon",
  "After-culture"
)

pond_type_levels <- c(
  "Control",
  "Polyculture",
  "IMTA"
)

gas_levels <- c(
  "CH4",
  "N2O",
  "CO2"
)

# 5. Prepare long period-level gas dataset


period_long <- d1 %>%
  transmute(
    PondID      = pond_id,
    PondType    = pond_type,
    Season      = season,
    SeasonOrder = season_order,
    ReplicateID = replicate_index,
    Photoperiod = photoperiod,
    CH4 = CH4_period_flux_g_ha_day,
    N2O = N2O_period_flux_g_ha_day,
    CO2 = CO2_period_flux_g_ha_day
  ) %>%
  mutate(
    PondType = factor(PondType, levels = pond_type_levels),
    Season = factor(Season, levels = season_levels),
    Photoperiod = factor(Photoperiod, levels = c("Day", "Night"))
  ) %>%
  pivot_longer(
    cols = c(CH4, N2O, CO2),
    names_to = "Gas",
    values_to = "Flux"
  ) %>%
  mutate(
    Gas = factor(Gas, levels = gas_levels)
  )

# -----------------------------
# 6. Pair Day and Night values
# -----------------------------

day_night_full <- period_long %>%
  pivot_wider(
    id_cols = c(
      Gas,
      PondID,
      PondType,
      Season,
      SeasonOrder,
      ReplicateID
    ),
    names_from = Photoperiod,
    values_from = Flux
  ) %>%
  rename(
    Day_flux = Day,
    Night_flux = Night
  ) %>%
  mutate(
    Day_minus_Night = Day_flux - Night_flux,
    
    DayNight_Ratio = case_when(
      is.na(Day_flux) | is.na(Night_flux) ~ NA_real_,
      Night_flux == 0 & Day_flux == 0 ~ NA_real_,
      Night_flux == 0 & Day_flux > 0 ~ Inf,
      TRUE ~ Day_flux / Night_flux
    ),
    
    Ratio_note = case_when(
      is.na(DayNight_Ratio) ~ "Undefined: day and/or night missing, or both zero",
      is.infinite(DayNight_Ratio) ~ "Infinite: night flux = 0 and day flux > 0",
      DayNight_Ratio == 0 ~ "Zero: day flux = 0 and night flux > 0",
      DayNight_Ratio < 0 ~ "Negative ratio: opposite flux direction",
      TRUE ~ "Finite"
    )
  ) %>%
  arrange(
    Gas,
    PondType,
    PondID,
    SeasonOrder,
    ReplicateID
  )

# Save full supplementary day/night ratio table
write_csv(
  day_night_full,
  file.path(output_dir, "Table_S9_DN_ratios_full.csv")
)

# -----------------------------
# 7. Summarise to pond-season medians
# -----------------------------

pond_ratio_data <- day_night_full %>%
  group_by(
    Gas,
    PondType,
    PondID,
    Season,
    SeasonOrder
  ) %>%
  summarise(
    n = n(),
    
    finite_positive_n = sum(
      is.finite(DayNight_Ratio) &
        DayNight_Ratio > 0,
      na.rm = TRUE
    ),
    
    undefined_n = sum(
      is.na(DayNight_Ratio) |
        is.infinite(DayNight_Ratio),
      na.rm = TRUE
    ),
    
    non_positive_n = sum(
      is.finite(DayNight_Ratio) &
        DayNight_Ratio <= 0,
      na.rm = TRUE
    ),
    
    median_ratio = ifelse(
      finite_positive_n > 0,
      median(
        DayNight_Ratio[
          is.finite(DayNight_Ratio) &
            DayNight_Ratio > 0
        ],
        na.rm = TRUE
      ),
      NA_real_
    ),
    
    mean_ratio = ifelse(
      finite_positive_n > 0,
      mean(
        DayNight_Ratio[
          is.finite(DayNight_Ratio) &
            DayNight_Ratio > 0
        ],
        na.rm = TRUE
      ),
      NA_real_
    ),
    
    day_mean = mean(Day_flux, na.rm = TRUE),
    night_mean = mean(Night_flux, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  mutate(
    Gas = factor(Gas, levels = gas_levels),
    PondType = factor(PondType, levels = pond_type_levels),
    Season = factor(Season, levels = season_levels)
  ) %>%
  arrange(
    Gas,
    PondType,
    PondID,
    SeasonOrder
  )

# Save Figure S8 plot data
write_csv(
  pond_ratio_data,
  file.path(output_dir, "FigureS8_pond_ratio_data.csv")
)

# -----------------------------
# 8. Prepare plotting data
# -----------------------------

ratio_floor <- 0.02

plot_data <- pond_ratio_data %>%
  mutate(
    ratio_plot = case_when(
      is.na(median_ratio) ~ NA_real_,
      median_ratio <= ratio_floor ~ ratio_floor,
      TRUE ~ median_ratio
    ),
    
    Gas_label = case_when(
      Gas == "CH4" ~ "CH\u2084 day/night ratio\n(log scale)",
      Gas == "N2O" ~ "N\u2082O day/night ratio\n(log scale)",
      Gas == "CO2" ~ "CO\u2082 day/night ratio\n(log scale)",
      TRUE ~ as.character(Gas)
    ),
    
    Gas_label = factor(
      Gas_label,
      levels = c(
        "CH\u2084 day/night ratio\n(log scale)",
        "N\u2082O day/night ratio\n(log scale)",
        "CO\u2082 day/night ratio\n(log scale)"
      )
    )
  )

# -----------------------------
# 9. Create Figure S8
# -----------------------------
fig_s8 <- ggplot(
  plot_data,
  aes(
    x = Season,
    y = ratio_plot,
    group = PondID,
    colour = PondID
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    linewidth = 0.5,
    colour = "#2C7BE5"
  ) +
  geom_line(
    linewidth = 0.6,
    alpha = 0.85,
    na.rm = TRUE
  ) +
  geom_point(
    size = 2.1,
    alpha = 0.85,
    na.rm = TRUE
  ) +
  facet_grid(
    rows = vars(Gas_label),
    cols = vars(PondType),
    scales = "free_y",
    switch = "y"
  ) +
  scale_y_log10(
    limits = c(ratio_floor, NA),
    breaks = trans_breaks("log10", function(x) 10^x),
    labels = trans_format("log10", math_format(10^.x)),
    minor_breaks = log10_minor_break()
  ) +
  scale_x_discrete(drop = FALSE) +
  labs(
    x = NULL,
    y = NULL,
   ) +
  theme_bw(base_size = 12) +
  theme(
    # White backgrounds
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    
    # Top grey facet boxes: Control, Polyculture, IMTA
    strip.background.x = element_rect(
      fill = "grey85",
      colour = "grey55",
      linewidth = 0.5
    ),
    strip.text.x = element_text(
      face = "bold",
      size = 12,
      colour = "black",
      margin = margin(5, 5, 5, 5)
    ),
    
    # Remove left-side grey boxes for gas labels
    strip.background.y = element_blank(),
    strip.text.y.left = element_text(
      angle = 90,
      face = "plain",
      size = 12,
      colour = "black",
      margin = margin(0, 5, 0, 0)
    ),
    
    strip.placement = "outside",
    
    # Title and caption
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 12
    ),
    plot.caption = element_text(
      hjust = 0.5,
      size = 12
    ),
    
    # X-axis text
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      colour = "black"
    ),
    axis.text.y = element_text(
      colour = "black"
    ),
    
    # Grid lines on white background
    panel.grid.major = element_line(
      linewidth = 0.25,
      colour = "grey85"
    ),
    panel.grid.minor = element_line(
      linewidth = 0.15,
      colour = "grey92"
    ),
    
    # Remove legend completely
    legend.position = "none",
    legend.background = element_blank(),
    legend.box.background = element_blank(),
    
    plot.margin = margin(10, 15, 10, 15)
  )
# -----------------------------
# 10. Save Figure S8
# -----------------------------

ggsave(
  filename = file.path(
    output_dir,
    "FigureS8_DayNight_ratio_by_pond_season.tiff"
  ),
  plot = fig_s8,
  width = 14,
  height = 9,
  dpi = 600,
)

# -----------------------------
# 11. Print figure
# -----------------------------

print(fig_s8)

# -----------------------------
# 12. Quick checks
# -----------------------------

cat("\nFigure S8 and data files saved in:", output_dir, "\n")
cat("Full day/night ratio rows:", nrow(day_night_full), "\n")
cat("Pond-season summary rows:", nrow(pond_ratio_data), "\n")
cat("Positive finite ratios used for plotting:", sum(!is.na(plot_data$ratio_plot)), "\n")
