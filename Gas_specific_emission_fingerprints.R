
# Figure 2: violin + box + raw points + model-estimated means

required_pkgs <- c(
  "readxl", "dplyr", "ggplot2", "lme4", "lmerTest",
  "emmeans", "performance", "patchwork", "car", "writexl"
)

installed_now <- rownames(installed.packages())
to_install <- setdiff(required_pkgs, installed_now)
if (length(to_install) > 0) install.packages(to_install)

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(lme4)
  library(lmerTest)
  library(emmeans)
  library(performance)
  library(patchwork)
  library(car)
  library(writexl)
})

# 1) File path and import data
# -----------------------------
file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

df <- read_excel(file_path, sheet = "D2_24h_replicate")

# 2) Keep needed variables only

df <- df %>%
  dplyr::select(
    pond_id,
    pond_type,
    season,
    CH4_24h_g_ha_day,
    N2O_24h_g_ha_day,
    CO2_24h_g_ha_day
  ) %>%
  filter(
    !is.na(pond_id),
    !is.na(pond_type),
    !is.na(season),
    !is.na(CH4_24h_g_ha_day),
    !is.na(N2O_24h_g_ha_day),
    !is.na(CO2_24h_g_ha_day)
  )

# -----------------------------
# 3) Set factor order explicitly
# -----------------------------
df <- df %>%
  mutate(
    pond_type = factor(
      pond_type,
      levels = c("Control", "Polyculture", "IMTA")
    ),
    season = factor(
      season,
      levels = c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")
    ),
    pond_id = factor(pond_id)
  )

# -----------------------------
# 4) Manual season colors
#    (to match my provided figure)
# -----------------------------
season_cols <- c(
  "Pre-monsoon"  = "#5DA5DA",  # blue
  "Monsoon"      = "#FAA43A",  # orange
  "Post-monsoon" = "#60BD68",  # green
  "After-culture"= "#E57373"   # red/pink
)

# -----------------------------
# 5) Skewness function for CO2 decision
#    Use log transformation for CO2 only if skewness > 1
# -----------------------------
calc_skewness <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3) return(NA_real_)
  m <- mean(x)
  s <- sd(x)
  if (s == 0) return(0)
  sum((x - m)^3) / n / (s^3)
}

co2_skewness <- calc_skewness(df$CO2_24h_g_ha_day)
use_log_co2 <- isTRUE(co2_skewness > 1)

message("CO2 skewness = ", round(co2_skewness, 3))
if (use_log_co2) {
  message("CO2 skewness > 1, so log(1 + CO2) will be used.")
} else {
  message("CO2 skewness <= 1, so raw CO2 will be used.")
}

# -----------------------------
# 6) Create plotting/model variables
# -----------------------------
df <- df %>%
  mutate(
    CH4_plot = log1p(CH4_24h_g_ha_day),
    N2O_plot = log1p(N2O_24h_g_ha_day),
    CO2_plot = if (use_log_co2) log1p(CO2_24h_g_ha_day) else CO2_24h_g_ha_day
  )

co2_y_label <- if (use_log_co2) {
  "log(1 + CO\u2082 24 h flux)"
} else {
  "CO\u2082 24 h flux"
}

# -----------------------------
# 7) Fit mixed models
#    Models requested:
#    log(1 + CH4) ~ PondType * Season + (1 | PondID)
#    log(1 + N2O) ~ PondType * Season + (1 | PondID)
#    CO2 ~ PondType * Season + (1 | PondID)
# -----------------------------
m_ch4 <- lmer(
  CH4_plot ~ pond_type * season + (1 | pond_id),
  data = df,
  REML = TRUE
)

m_n2o <- lmer(
  N2O_plot ~ pond_type * season + (1 | pond_id),
  data = df,
  REML = TRUE
)

m_co2 <- lmer(
  CO2_plot ~ pond_type * season + (1 | pond_id),
  data = df,
  REML = TRUE
)

# -----------------------------
# 8) Estimated marginal means
#    Keep on model scale so they match panel y-axes
# -----------------------------
emm_ch4 <- as.data.frame(emmeans(m_ch4, ~ pond_type * season))
emm_n2o <- as.data.frame(emmeans(m_n2o, ~ pond_type * season))
emm_co2 <- as.data.frame(emmeans(m_co2, ~ pond_type * season))

# -----------------------------
# 9) Model summary tables
# -----------------------------
extract_fixed_table <- function(model, response_name, scale_name) {
  sm <- coef(summary(model))
  
  out <- data.frame(
    Response  = response_name,
    Scale     = scale_name,
    Effect    = rownames(sm),
    Estimate  = sm[, "Estimate"],
    SE        = sm[, "Std. Error"],
    df        = sm[, "df"],
    Statistic = sm[, "t value"],
    p_value   = sm[, "Pr(>|t|)"],
    row.names = NULL,
    check.names = FALSE
  )
  
  out
}

extract_type2_wald <- function(model, response_name) {
  # Type II Wald chi-square
  a <- suppressMessages(car::Anova(model, type = 2))
  
  out <- data.frame(
    Response = response_name,
    Effect   = rownames(a),
    Chisq    = a[, "Chisq"],
    Df       = a[, "Df"],
    p_value  = a[, "Pr(>Chisq)"],
    row.names = NULL,
    check.names = FALSE
  )
  
  out
}

extract_fit_table <- function(model, response_name) {
  vc <- as.data.frame(VarCorr(model))
  r2 <- performance::r2_nakagawa(model)
  
  random_var <- vc$vcov[vc$grp == "pond_id"][1]
  residual_var <- vc$vcov[vc$grp == "Residual"][1]
  
  data.frame(
    Response          = response_name,
    RandomEffect      = "pond_id",
    RandomVariance    = random_var,
    ResidualVariance  = residual_var,
    Marginal_R2       = r2$R2_marginal,
    Conditional_R2    = r2$R2_conditional,
    row.names = NULL
  )
}

fixed_table <- bind_rows(
  extract_fixed_table(m_ch4, "CH4_24h", "log(1 + CH4)"),
  extract_fixed_table(m_n2o, "N2O_24h", "log(1 + N2O)"),
  extract_fixed_table(m_co2, "CO2_24h", ifelse(use_log_co2, "log(1 + CO2)", "raw CO2"))
)

wald_table <- bind_rows(
  extract_type2_wald(m_ch4, "CH4_24h"),
  extract_type2_wald(m_n2o, "N2O_24h"),
  extract_type2_wald(m_co2, "CO2_24h")
)

fit_table <- bind_rows(
  extract_fit_table(m_ch4, "CH4_24h"),
  extract_fit_table(m_n2o, "N2O_24h"),
  extract_fit_table(m_co2, "CO2_24h")
)

# Export Table 2 workbook
write_xlsx(
  list(
    Table2_FixedEffects = fixed_table,
    Table2_WaldTests    = wald_table,
    Table2_ModelFit     = fit_table
  ),
  path = "Table2_Gas_specific_mixed_model_summary_full.xlsx"
)

write.csv(fixed_table, "Table2_FixedEffects.csv", row.names = FALSE)
write.csv(wald_table,  "Table2_WaldTests.csv", row.names = FALSE)
write.csv(fit_table,   "Table2_ModelFit.csv", row.names = FALSE)

# -----------------------------
# 10) Plotting function
#     This reproduces:
#     violin + box + raw points + model-estimated means ± 95% CI
# -----------------------------
make_panel_plot <- function(
    raw_data,
    y_var,
    emm_df,
    panel_title,
    y_lab
) {
  
  dodge_w  <- 1.00   # spacing among seasons
  violin_w <- 1.2   # violin size
  box_w    <- 0.7   # boxplot size
  
  ggplot(
    raw_data,
    aes(
      x = pond_type,
      y = .data[[y_var]],
      fill = season,
      colour = season
    )
  ) +
    # violin
    geom_violin(
      alpha = 0.28,
      trim = FALSE,
      width = violin_w,
      linewidth = 0.5,
      position = position_dodge(width = dodge_w)
    ) +
    
    # boxplot
    geom_boxplot(
      width = box_w,
      alpha = 0.45,
      outlier.shape = NA,
      linewidth = 0.5,
      position = position_dodge(width = dodge_w)
    ) +
    
    # raw points
    geom_point(
      size = 1.5,
      alpha = 0.65,
      color = "red",
      stroke = 0,
      position = position_jitterdodge(
        jitter.width = 0.035,
        dodge.width = dodge_w
      )
    ) +
    
    # model-estimated means: 95% CI
    geom_errorbar(
      data = emm_df,
      aes(
        x = pond_type,
        y = emmean,
        ymin = lower.CL,
        ymax = upper.CL,
        group = season
      ),
      inherit.aes = FALSE,
      width = 0.045,
      linewidth = 0.65,
      colour = "black",
      position = position_dodge(width = dodge_w)
    ) +
    
    # model-estimated mean points
    geom_point(
      data = emm_df,
      aes(
        x = pond_type,
        y = emmean,
        group = season
      ),
      inherit.aes = FALSE,
      shape = 23,          # filled diamond
      size = 2.8,
      stroke = 0.65,
      fill = "white",
      colour = "black",
      position = position_dodge(width = dodge_w)
    ) +
    
    scale_fill_manual(values = season_cols, drop = FALSE) +
    scale_colour_manual(values = season_cols, drop = FALSE) +
    
    labs(
      title = panel_title,
      x = NULL,
      y = y_lab,
      fill = "Season",
      colour = "Season"
    ) +
    
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 10, hjust = 0.5),
      axis.title.y = element_text(face = "bold", size = 10),
      axis.text.x = element_text(angle = 20, hjust = 1),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      legend.text = element_text(size = 11)
    )
}

# -----------------------------
# 11) Make the 3 panels
# -----------------------------
p_ch4 <- make_panel_plot(
  raw_data    = df,
  y_var       = "CH4_plot",
  emm_df      = emm_ch4,
  panel_title = "CH\u2084",
  y_lab       = "log(1 + CH\u2084 24 h flux)"
)

p_n2o <- make_panel_plot(
  raw_data    = df,
  y_var       = "N2O_plot",
  emm_df      = emm_n2o,
  panel_title = "N\u2082O",
  y_lab       = "log(1 + N\u2082O 24 h flux)"
)

p_co2 <- make_panel_plot(
  raw_data    = df,
  y_var       = "CO2_plot",
  emm_df      = emm_co2,
  panel_title = "CO\u2082",
  y_lab       = co2_y_label
)

# -----------------------------
# 12) Combine panels
# -----------------------------
fig2 <- (p_ch4 | p_n2o | p_co2) +
  plot_layout(guides = "collect") +
  plot_annotation(
    theme = theme(
      plot.title = element_text(
        face = "bold",
        size = 20,
        hjust = 0.5
      )
    )
  ) &
  theme(
    legend.position = "bottom"
  )

# Show plot in R
print(fig2)

# -----------------------------
# 13) Save Figure 2
# -----------------------------
ggsave(
  filename = "Figure2_Gas_specific_emission_fingerprints_violin_box_emm.tiff",
  plot = fig2,
  width = 16,
  height = 6,
  dpi = 600,
  bg = "white"
)



# -----------------------------
# 14) Optional console output
# -----------------------------
cat("\n============================\n")
cat("CO2 skewness check\n")
cat("============================\n")
cat("CO2 skewness =", round(co2_skewness, 3), "\n")
cat("CO2 model scale =", ifelse(use_log_co2, "log(1 + CO2)", "raw CO2"), "\n")

cat("\n============================\n")
cat("Overall Wald tests\n")
cat("============================\n")
print(wald_table)

cat("\n============================\n")
cat("Model fit table\n")
cat("============================\n")
print(fit_table)

cat("\nFiles saved:\n")
cat("- Figure2_Gas_specific_emission_fingerprints_violin_box_emm.png\n")
cat("- Figure2_Gas_specific_emission_fingerprints_violin_box_emm.pdf\n")
cat("- Table2_Gas_specific_mixed_model_summary_full.xlsx\n")
cat("- Table2_FixedEffects.csv\n")
cat("- Table2_WaldTests.csv\n")
cat("- Table2_ModelFit.csv\n")

