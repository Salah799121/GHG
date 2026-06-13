
# READY R CODE: Figure 1 CO2e

packages <- c("dplyr", "ggplot2", "lme4", "lmerTest", "emmeans", "writexl")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}

library(dplyr)
library(ggplot2)
library(lme4)
library(lmerTest)
library(emmeans)
library(writexl)

# 2) Optional: automatically set working directory to this R script folder in RStudio
if (requireNamespace("rstudioapi", quietly = TRUE)) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (!is.null(script_path) && script_path != "") {
    setwd(dirname(script_path))
  }
}

# 3) Read ready-made data
# File needed: Figure1_CO2e_ready_data.csv
df <- read.csv("D:/All/GHG/Manuscript/Figure1_CO2e_ready_R_package/Figure1_CO2e_model_outputs.xlsx", stringsAsFactors = FALSE)

# 4) Prepare variables
df <- df %>%
  mutate(
    PondID = factor(PondID),
    PondType = factor(PondType, levels = c("Control", "Polyculture", "IMTA")),
    Season = factor(Season, levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")),
    CO2e24h = as.numeric(CO2e24h),
    log_CO2e24h = log1p(CO2e24h)
  ) %>%
  filter(!is.na(PondID), !is.na(PondType), !is.na(Season), !is.na(CO2e24h))

# Check data balance
print(dim(df))
print(table(df$PondType, df$Season))

# 5) Mixed model
m1 <- lmer(log_CO2e24h ~ PondType * Season + (1 | PondID), data = df, REML = TRUE)

print(summary(m1))
print(anova(m1))

# 6) Model-estimated means
emm <- emmeans(m1, ~ PondType | Season)

emm_df <- as.data.frame(emm) %>%
  mutate(
    CO2e_emmean = exp(emmean) - 1,
    CO2e_lower = exp(lower.CL) - 1,
    CO2e_upper = exp(upper.CL) - 1
  )

print(emm_df)

# 7) Pairwise contrasts within season, Holm adjusted
posthoc_df <- as.data.frame(pairs(emm, adjust = "holm"))
print(posthoc_df)

# 8) Save model tables
write_xlsx(
  list(
    Ready_data = df,
    Estimated_marginal_means = emm_df,
    Posthoc_Holm = posthoc_df,
    ANOVA = as.data.frame(anova(m1)),
    Fixed_effects = as.data.frame(summary(m1)$coefficients)
  ),
  "Figure1_CO2e_model_outputs.xlsx"
)

# 9) Figure 1: violin + boxplot + estimated means
figure1 <- ggplot(df, aes(x = PondType, y = CO2e24h)) +
  geom_violin(trim = FALSE, fill = "grey85", color = "grey35", linewidth = 0.35) +
  geom_boxplot(width = 0.18, fill = "white", color = "black", outlier.shape = NA, linewidth = 0.45) +
  geom_jitter(width = 0.08, alpha = 0.45, size = 1.4) +
  geom_pointrange(
    data = emm_df,
    aes(x = PondType, y = CO2e_emmean, ymin = CO2e_lower, ymax = CO2e_upper),
    inherit.aes = FALSE,
    color = "red",
    linewidth = 0.75,
    size = 0.45
  ) +
  facet_wrap(~ Season, scales = "free_y", nrow = 1) +
  labs(
    x = "Pond type",
    y = expression(CO[2]*"e"[24*h]*" (g ha"^-1*" day"^-1*")")
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.grid.minor = element_blank()
  )

print(figure1)
ggsave("Figure1_CO2e_violin_boxplot_EMM.tiff", figure1, width = 16, height = 6, dpi = 600)

# 10) Log-y version for highly skewed CO2e values
figure1_log <- figure1 +
  scale_y_log10() +
  labs(y = expression(CO[2]*"e"[24*h]*" (g ha"^-1*" day"^-1*", log"[10]*" scale)"))

print(figure1_log)
ggsave("Figure1_CO2e_violin_boxplot_EMM_logY.tiff", figure1_log, width = 12, height = 5, dpi = 600)


# Done
cat("\nDone. Files created:\n")
cat("1. Figure1_CO2e_violin_boxplot_EMM.tiff\n")
cat("3. Figure1_CO2e_violin_boxplot_EMM_logY.tiff\n")
cat("5. Figure1_CO2e_model_outputs.xlsx\n")

