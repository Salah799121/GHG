
# TABLE 1: Mixed-model results for CO2e
# Model: log(1 + CO2e24h) ~ PondType * Season + (1 | PondID)

packages <- c(
  "dplyr", "lme4", "lmerTest", "broom.mixed",
  "performance", "writexl"
)

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}

library(dplyr)
library(lme4)
library(lmerTest)
library(broom.mixed)
library(performance)
library(writexl)


df <- read.csv("Figure1_CO2e_ready_data.csv")

df <- df %>%
  mutate(
    PondType = factor(PondType, levels = c("Control", "Polyculture", "IMTA")),
    Season = factor(
      Season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    PondID = factor(PondID),
    CO2e24h = as.numeric(CO2e24h),
    log_CO2e24h = log1p(CO2e24h)
  )

# 2. Fit mixed model

model <- lmer(
  log_CO2e24h ~ PondType * Season + (1 | PondID),
  data = df,
  REML = TRUE
)

# 3. Fixed-effect results

fixed_table <- broom.mixed::tidy(
  model,
  effects = "fixed"
) %>%
  mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = ifelse(
      p.value < 0.001,
      "<0.001",
      sprintf("%.4f", p.value)
    )
  ) %>%
  rename(
    Term = term,
    Estimate = estimate,
    SE = std.error,
    Test_statistic = statistic,
    P_value = p.value
  )

# 4. Random-effect variance
random_var <- as.data.frame(VarCorr(model)) %>%
  select(grp, vcov) %>%
  rename(
    Random_effect = grp,
    Variance = vcov
  ) %>%
  mutate(
    Variance = round(Variance, 4)
  )

# 5. R2 values

r2_values <- performance::r2_nakagawa(model)

r2_table <- data.frame(
  Metric = c("Marginal R2", "Conditional R2"),
  Value = c(
    round(r2_values$R2_marginal, 4),
    round(r2_values$R2_conditional, 4)
  )
)


# 6. Final Table 1


print(fixed_table)
print(random_var)
print(r2_table)

write_xlsx(
  list(
    Table1_fixed_effects = fixed_table,
    Random_effect_variance = random_var,
    Model_R2 = r2_table
  ),
  "Table1_CO2e_mixed_model_results.xlsx"
)

write.csv(
  fixed_table,
  "Table1_CO2e_fixed_effects.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 7. Optional: ANOVA table
# ------------------------------------------------------------

anova_table <- as.data.frame(anova(model)) %>%
  mutate(
    Effect = rownames(.),
    across(where(is.numeric), round, 4)
  ) %>%
  select(Effect, everything())

write.csv(
  anova_table,
  "Table1_CO2e_ANOVA.csv",
  row.names = FALSE
)

print(anova_table)

