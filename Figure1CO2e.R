
# Figure 1: CO2e violin + boxplot + observed points + EMMs


library(readxl)
library(dplyr)
library(ggplot2)
library(scales)

file_path <- "D:/All/GHG/Manuscript/results/Section3.1_CO2e_results_and_supplement.xlsx"

raw_data <- read_excel(file_path, sheet = "Analysis_dataset")

emm_data <- read_excel(file_path, sheet = "EMMs_Figure1")

# 2. Set factor order


season_order <- c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
pond_order   <- c("Control", "Polyculture", "IMTA")

raw_data <- raw_data %>%
  mutate(
    Season = factor(Season, levels = season_order),
    PondType = factor(PondType, levels = pond_order)
  )

emm_data <- emm_data %>%
  mutate(
    Season = factor(Season, levels = season_order),
    PondType = factor(PondType, levels = pond_order)
  )

# -----------------------------
# 3. Create figure
# -----------------------------

set.seed(123)

fig1 <- ggplot(raw_data, aes(x = PondType, y = CO2e24h)) +
  
  # Violin plot
  geom_violin(
    fill = "#B2DFEE",
    colour = "grey35",
    linewidth = 0.6,
    trim = FALSE,
    width = 0.75
  ) +
  
  # Boxplot
  geom_boxplot(
    width = 0.22,
    fill = "#00EE00",
    colour = "black",
    outlier.shape = NA,
    linewidth = 0.6
  ) +
  
  # Raw observed points
  geom_point(
    position = position_jitter(width = 0.08, height = 0, seed = 123),
    shape = 21,
    size = 2.1,
    fill = "grey45",
    colour = "black",
    alpha = 0.75,
    stroke = 0.4
  ) +
  
  # EMM confidence intervals
  geom_linerange(
    data = emm_data,
    aes(
      x = PondType,
      ymin = lower_95_CO2e,
      ymax = upper_95_CO2e
    ),
    inherit.aes = FALSE,
    colour = "red",
    linewidth = 1.1
  ) +
  
  # EMM red points
  geom_point(
    data = emm_data,
    aes(
      x = PondType,
      y = EMM_CO2e
    ),
    inherit.aes = FALSE,
    colour = "red",
    fill = "red",
    size = 2.8
  ) +
  
  # Facets by season
  facet_wrap(
    ~ Season,
    nrow = 1,
    scales = "free_y"
  ) +
  
  # Log10 y-axis
  scale_y_log10(
    breaks = scales::breaks_log(n = 5),
    labels = scales::label_number()
  ) +
  
  # Labels
  labs(
    x = "Pond type",
    y = expression(atop(
      CO[2]*e[24*h]~"(g ha"^{-1}~"day"^{-1}*")",
      log[10]~"scale"
    ))
  ) +
  
  # Theme
  theme_bw(base_size = 10) +
  theme(
    panel.grid.major = element_line(colour = "grey90", linewidth = 0.6),
    panel.grid.minor = element_blank(),
    
    # Remove season label boxes
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 9),
    
    axis.text.x = element_text(angle = 35, hjust = 1, size = 9),
    axis.text.y = element_text(size = 9),
    
    # Reduce x and y axis title size
    axis.title.x = element_text(size = 10, margin = margin(t = 5)),
    axis.title.y = element_text(size = 10, margin = margin(r = 5)),
    
    panel.border = element_rect(colour = "grey25", fill = NA, linewidth = 0.7),
    plot.background = element_rect(fill = "white", colour = NA),
    legend.position = "none"
  )

# Show plot
print(fig1)

# -----------------------------
# 4. Save figure
# -----------------------------

ggsave(
  filename = "Figure1_CO2e_violin_boxplot_EMM_logY.tiff",
  plot = fig1,
  width = 12,
  height = 5,
  units = "in",
  dpi = 600,
  bg = "white"
)

