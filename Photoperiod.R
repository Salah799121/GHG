
# Figure 5: Photoperiod regulation of greenhouse-gas exchange

# Model:
# log(1 + Gas) ~ PondType × Season × Photoperiod
#              + (1 | PondID)
#              + (1 | PondID:Season:ReplicateID)

packages <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "lme4",
  "lmerTest",
  "emmeans",
  "purrr",
  "stringr"
)

installed <- packages %in% rownames(installed.packages())
if (any(!installed)) {
  install.packages(packages[!installed])
}

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lme4)
library(lmerTest)
library(emmeans)
library(purrr)
library(stringr)


# Option A: If the Excel file is in your working directory
file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

# Option B: If R cannot find the file, uncomment this line and select manually
# file_path <- file.choose()

d1_raw <- read_excel(file_path, sheet = "D1_Period_level")


# 2. Prepare analysis dataset

d1 <- d1_raw %>%
  rename(
    PondType = pond_type,
    Season = season,
    PondID = pond_id,
    Photoperiod = photoperiod,
    ReplicateID = replicate_index,
    CH4_period = CH4_period_flux_g_ha_day,
    N2O_period = N2O_period_flux_g_ha_day,
    CO2_period = CO2_period_flux_g_ha_day
  ) %>%
  mutate(
    PondType = factor(
      PondType,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    Season = factor(
      Season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    Photoperiod = factor(
      Photoperiod,
      levels = c("Day", "Night")
    ),
    PondID = factor(PondID),
    ReplicateID = factor(ReplicateID),
    
    # Random-effect grouping term equivalent to:
    # PondID:Season:ReplicateID
    PondSeasonReplicate = interaction(
      PondID, Season, ReplicateID,
      drop = TRUE,
      sep = "_"
    )
  )


# -----------------------------
# 3. Convert gases into long format
# -----------------------------

d1_long <- d1 %>%
  select(
    PondID,
    PondType,
    Season,
    Photoperiod,
    ReplicateID,
    PondSeasonReplicate,
    CH4_period,
    N2O_period,
    CO2_period
  ) %>%
  pivot_longer(
    cols = c(CH4_period, N2O_period, CO2_period),
    names_to = "Gas",
    values_to = "Flux"
  ) %>%
  mutate(
    Gas = recode(
      Gas,
      CH4_period = "CH4",
      N2O_period = "N2O",
      CO2_period = "CO2"
    ),
    Gas = factor(Gas, levels = c("CH4", "N2O", "CO2")),
    
    # Safety for log(1 + Flux)
    # If any negative values exist below -1, the model cannot use log1p().
    Flux = as.numeric(Flux)
  ) %>%
  filter(
    !is.na(Flux),
    Flux > -1,
    !is.na(PondType),
    !is.na(Season),
    !is.na(Photoperiod),
    !is.na(PondID),
    !is.na(ReplicateID)
  )


# -----------------------------
# 4. Fit model separately for each gas
# -----------------------------

fit_photoperiod_model <- function(dat) {
  lmer(
    log1p(Flux) ~ PondType * Season * Photoperiod +
      (1 | PondID) +
      (1 | PondSeasonReplicate),
    data = dat,
    REML = FALSE,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 100000)
    )
  )
}

models <- d1_long %>%
  group_by(Gas) %>%
  nest() %>%
  mutate(
    model = map(data, fit_photoperiod_model)
  )


# -----------------------------
# 5. Extract estimated marginal means
# -----------------------------

emm_data <- models %>%
  mutate(
    emm = map(
      model,
      ~ emmeans(
        .x,
        ~ PondType * Season * Photoperiod
      )
    ),
    emm_summary = map(
      emm,
      ~ as.data.frame(summary(.x, infer = TRUE))
    )
  ) %>%
  select(Gas, emm_summary) %>%
  unnest(emm_summary) %>%
  mutate(
    Gas = factor(Gas, levels = c("CH4", "N2O", "CO2")),
    PondType = factor(
      PondType,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    Season = factor(
      Season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    Photoperiod = factor(
      Photoperiod,
      levels = c("Day", "Night")
    ),
    
    # Back-transform from log(1 + flux)
    EMM_flux = exp(emmean) - 1,
    lower_flux = exp(lower.CL) - 1,
    upper_flux = exp(upper.CL) - 1
  )


# -----------------------------
# 6. Optional: model interaction test
# -----------------------------
# This gives the formal test for the three-way interaction.
# Full model vs reduced model without PondType:Season:Photoperiod

test_three_way <- function(dat) {
  
  full_model <- lmer(
    log1p(Flux) ~ PondType * Season * Photoperiod +
      (1 | PondID) +
      (1 | PondSeasonReplicate),
    data = dat,
    REML = FALSE,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 100000)
    )
  )
  
  reduced_model <- lmer(
    log1p(Flux) ~
      PondType + Season + Photoperiod +
      PondType:Season +
      PondType:Photoperiod +
      Season:Photoperiod +
      (1 | PondID) +
      (1 | PondSeasonReplicate),
    data = dat,
    REML = FALSE,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 100000)
    )
  )
  
  test <- anova(reduced_model, full_model)
  
  data.frame(
    LR_chisq = test$Chisq[2],
    df = test$Df[2],
    p_value = test$`Pr(>Chisq)`[2]
  )
}


three_way_tests <- d1_long %>%
  group_by(Gas) %>%
  nest() %>%
  mutate(test = map(data, test_three_way)) %>%
  select(Gas, test) %>%
  unnest(test)

print(three_way_tests)


# -----------------------------
# 7. Create Figure 5
# -----------------------------

figure5 <- ggplot(
  emm_data,
  aes(
    x = Photoperiod,
    y = EMM_flux,
    group = PondType,
    color = PondType,
    shape = PondType
  )
) +
  geom_line(
    linewidth = 0.8,
    position = position_dodge(width = 0.18)
  ) +
  geom_point(
    size = 2.8,
    position = position_dodge(width = 0.18)
  ) +
  geom_errorbar(
    aes(
      ymin = lower_flux,
      ymax = upper_flux
    ),
    width = 0.10,
    linewidth = 0.6,
    position = position_dodge(width = 0.18)
  ) +
  facet_grid(
    Gas ~ Season,
    scales = "free_y"
  ) +
  labs(
    x = "Photoperiod",
    y = expression("Model-estimated period flux (g ha"^-1*" day"^-1*")"),
    color = "Pond type",
    shape = "Pond type"
  ) +
  theme_bw(base_size = 12) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    strip.text.y.right = element_text(
      angle = 0,
      face = "bold",
      size = 12
    ),
    axis.text.x = element_text(
      angle = 0,
      hjust = 0.5,
      size = 12
    ),
    axis.title.y = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.x = element_text(
      face = "plain",
      size = 12
    ),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )
print(figure5)


# -----------------------------
# 8. Save Figure 5
# -----------------------------

ggsave(
  filename = "Figure5_Photoperiod_day_night_paired_plot.tiff",
  plot = figure5,
  width = 18,
  height = 10,
  dpi = 600
)



# -----------------------------
# 9. Export Figure 5 EMM data
# -----------------------------
# Optional but useful for manuscript transparency

write.csv(
  emm_data,
  "Figure5_EMM_data.csv",
  row.names = FALSE
)

write.csv(
  three_way_tests,
  "Figure5_three_way_interaction_tests.csv",
  row.names = FALSE
)