
# Figure 7: Hotspot occurrence and emission stability

packages <- c(
  "readxl", "dplyr", "tidyr", "ggplot2", "lme4",
  "emmeans", "patchwork", "scales"
)

install_if_missing <- function(pkgs) {
  missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(missing_pkgs) > 0) {
    install.packages(missing_pkgs, dependencies = TRUE)
  }
}
install_if_missing(packages)

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lme4)
library(emmeans)
library(patchwork)
library(scales)

# 1. File paths
# -----------------------------
file_path <- "D:/All/GHG/Manuscript/AnalysisReady_IMTA_GHG_Dataset v1.xlsx"

output_dir <- "D:/All/GHG/Manuscript/results/Section3.7_Figure7"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------
# 2. Read data
# -----------------------------
d2_raw <- readxl::read_excel(file_path, sheet = "D2_24h_replicate")
d3_raw <- readxl::read_excel(file_path, sheet = "D3_Pond_season")

required_d2 <- c(
  "season", "pond_type", "pond_id", "replicate_index",
  "CH4_24h_g_ha_day", "N2O_24h_g_ha_day", "CO2_24h_g_ha_day",
  "CO2e_24h_g_ha_day_workbook_GWP"
)

required_d3 <- c(
  "season", "pond_type", "pond_id",
  "CO2e_mad", "CO2e_robust_cv"
)

missing_d2 <- setdiff(required_d2, names(d2_raw))
missing_d3 <- setdiff(required_d3, names(d3_raw))

if (length(missing_d2) > 0) {
  stop("Missing columns in D2_24h_replicate: ", paste(missing_d2, collapse = ", "))
}
if (length(missing_d3) > 0) {
  stop("Missing columns in D3_Pond_season: ", paste(missing_d3, collapse = ", "))
}

pond_levels <- c("Control", "Polyculture", "IMTA")
season_levels <- c("Pre-monsoon", "Monsoon", "Post-monsoon", "After-culture")

d2 <- d2_raw %>%
  dplyr::rename(
    Season = season,
    PondType = pond_type,
    PondID = pond_id,
    Replicate = replicate_index,
    CH4_24h = CH4_24h_g_ha_day,
    N2O_24h = N2O_24h_g_ha_day,
    CO2_24h = CO2_24h_g_ha_day,
    CO2e_24h = CO2e_24h_g_ha_day_workbook_GWP
  ) %>%
  dplyr::mutate(
    PondType = factor(PondType, levels = pond_levels),
    Season = factor(Season, levels = season_levels),
    PondID = factor(PondID),
    Replicate = factor(Replicate),
    CO2e_24h = as.numeric(CO2e_24h),
    CH4_24h = as.numeric(CH4_24h),
    N2O_24h = as.numeric(N2O_24h),
    CO2_24h = as.numeric(CO2_24h)
  ) %>%
  dplyr::filter(
    !is.na(PondType),
    !is.na(Season),
    !is.na(PondID),
    is.finite(CO2e_24h)
  )

d3 <- d3_raw %>%
  dplyr::rename(
    Season = season,
    PondType = pond_type,
    PondID = pond_id,
    CO2e_MAD = CO2e_mad,
    CO2e_Robust_CV = CO2e_robust_cv
  ) %>%
  dplyr::mutate(
    PondType = factor(PondType, levels = pond_levels),
    Season = factor(Season, levels = season_levels),
    PondID = factor(PondID),
    CO2e_MAD = as.numeric(CO2e_MAD),
    CO2e_Robust_CV = as.numeric(CO2e_Robust_CV)
  ) %>%
  dplyr::filter(!is.na(PondType), !is.na(Season), !is.na(PondID))

# -----------------------------
# 3. Recalculate hotspot threshold
# -----------------------------
hotspot_thresholds <- d2 %>%
  dplyr::group_by(Season) %>%
  dplyr::summarise(
    CO2e_p90_season = stats::quantile(CO2e_24h, 0.90, na.rm = TRUE, type = 7),
    CO2e_p95_season = stats::quantile(CO2e_24h, 0.95, na.rm = TRUE, type = 7),
    n_records = dplyr::n(),
    .groups = "drop"
  )

d2 <- d2 %>%
  dplyr::left_join(hotspot_thresholds, by = "Season") %>%
  dplyr::mutate(
    Hotspot90 = as.integer(CO2e_24h > CO2e_p90_season),
    Hotspot95 = as.integer(CO2e_24h > CO2e_p95_season)
  )

cat("\nHotspot check by pond type:\n")
print(
  d2 %>%
    dplyr::group_by(PondType) %>%
    dplyr::summarise(
      Hotspots_90 = sum(Hotspot90, na.rm = TRUE),
      Total = dplyr::n(),
      Hotspot_percent = 100 * mean(Hotspot90, na.rm = TRUE),
      .groups = "drop"
    )
)

# -----------------------------
# 4. Fit hotspot model
# -----------------------------
hotspot_model <- tryCatch(
  {
    lme4::glmer(
      Hotspot90 ~ PondType * Season + (1 | PondID),
      data = d2,
      family = stats::binomial(link = "logit"),
      control = lme4::glmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 2e5)
      )
    )
  },
  error = function(e) {
    message("GLMM failed; using fixed-effect logistic model. Error: ", e$message)
    stats::glm(
      Hotspot90 ~ PondType * Season,
      data = d2,
      family = stats::binomial(link = "logit")
    )
  }
)

print(summary(hotspot_model))

# -----------------------------
# 5. Predicted probabilities for Panel A
# -----------------------------
pred_response_raw <- as.data.frame(
  emmeans::emmeans(hotspot_model, ~ PondType * Season, type = "response")
)

prob_col <- intersect(c("prob", "response"), names(pred_response_raw))[1]
lcl_col <- intersect(c("asymp.LCL", "lower.CL"), names(pred_response_raw))[1]
ucl_col <- intersect(c("asymp.UCL", "upper.CL"), names(pred_response_raw))[1]

pred_summary <- pred_response_raw %>%
  dplyr::mutate(
    PondType = factor(PondType, levels = pond_levels),
    Season = factor(Season, levels = season_levels),
    predicted_probability = .data[[prob_col]],
    lower_95 = .data[[lcl_col]],
    upper_95 = .data[[ucl_col]]
  ) %>%
  dplyr::select(PondType, Season, predicted_probability, SE, lower_95, upper_95)

# Simulated uncertainty draws for violin plot
set.seed(3707)
n_sim <- 2000

pred_link <- as.data.frame(
  emmeans::emmeans(hotspot_model, ~ PondType * Season, type = "link")
) %>%
  dplyr::mutate(
    PondType = factor(PondType, levels = pond_levels),
    Season = factor(Season, levels = season_levels),
    SE_for_draw = dplyr::case_when(
      !is.finite(SE) ~ 10,
      SE > 10 ~ 10,
      SE < 1e-8 ~ 1e-8,
      TRUE ~ SE
    )
  )

pred_draws <- pred_link[rep(seq_len(nrow(pred_link)), each = n_sim), , drop = FALSE]
pred_draws$draw_id <- rep(seq_len(n_sim), times = nrow(pred_link))
pred_draws$predicted_probability <- stats::plogis(
  stats::rnorm(
    n = nrow(pred_draws),
    mean = pred_draws$emmean,
    sd = pred_draws$SE_for_draw
  )
)

# -----------------------------
# 6. Panel B data: robust CV and MAD
# -----------------------------
panelB_data <- d3 %>%
  dplyr::transmute(
    PondType,
    PondID,
    Season,
    `Robust CV` = CO2e_Robust_CV,
    MAD = CO2e_MAD
  ) %>%
  tidyr::pivot_longer(
    cols = c(`Robust CV`, MAD),
    names_to = "Metric",
    values_to = "Metric_value"
  ) %>%
  dplyr::filter(is.finite(Metric_value)) %>%
  dplyr::mutate(
    PondType = factor(PondType, levels = pond_levels),
    Season = factor(Season, levels = season_levels),
    Metric = factor(Metric, levels = c("Robust CV", "MAD"))
  )

# -----------------------------
# 7. Figure style
# -----------------------------
pond_cols <- c(
  "Control" = "#B59A23",
  "Polyculture" = "#00A6B4",
  "IMTA" = "#C85CCB"
)

base_theme <- ggplot2::theme_bw(base_size = 12) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_line(linewidth = 0.20, color = "grey88"),
    
    # Remove grey facet boxes
    strip.background = ggplot2::element_blank(),
    strip.text = ggplot2::element_text(face = "bold", size = 12, color = "black"),
    
    axis.title.x = ggplot2::element_text(face = "plain", size = 12),
    axis.title.y = ggplot2::element_text(face = "bold", size = 12),
    axis.text = ggplot2::element_text(size = 9, color = "black"),
    legend.position = "bottom",
    plot.title = ggplot2::element_text(face = "bold", hjust = 0, size = 12),
    plot.tag = ggplot2::element_text(face = "bold", size = 12)
  )

# -----------------------------
# 8. Panel A
# -----------------------------
panelA <- ggplot2::ggplot(
  pred_draws,
  ggplot2::aes(x = PondType, y = predicted_probability, fill = PondType)
) +
  ggplot2::geom_violin(
    trim = TRUE,
    scale = "width",
    alpha = 0.62,
    linewidth = 0.25,
    color = "grey35"
  ) +
  ggplot2::geom_point(
    data = pred_summary,
    ggplot2::aes(x = PondType, y = predicted_probability),
    inherit.aes = FALSE,
    size = 2.0,
    color = "black"
  ) +
  ggplot2::geom_errorbar(
    data = pred_summary,
    ggplot2::aes(x = PondType, ymin = lower_95, ymax = upper_95),
    inherit.aes = FALSE,
    width = 0.13,
    linewidth = 0.40,
    color = "black"
  ) +
  ggplot2::facet_wrap(~ Season, nrow = 1) +
  ggplot2::scale_fill_manual(values = pond_cols, drop = FALSE) +
  ggplot2::scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.25)
  ) +
  ggplot2::labs(
    x = "Pond type",
    y = "Predicted probability of hotspot"
  ) +
  ggplot2::guides(fill = "none") +
  base_theme +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 35, hjust = 1)
  )

# -----------------------------
# 9. Panel B
# -----------------------------
panelB <- ggplot2::ggplot(
  panelB_data,
  ggplot2::aes(x = Metric_value, y = PondType, fill = PondType)
) +
  ggplot2::geom_boxplot(
    alpha = 0.65,
    width = 0.55,
    outlier.shape = NA,
    linewidth = 0.35,
    color = "grey35"
  ) +
  ggplot2::geom_jitter(
    height = 0.10,
    width = 0,
    alpha = 0.55,
    size = 1.45,
    color = "grey20"
  ) +
  ggplot2::facet_wrap(~ Metric, scales = "free_x", nrow = 1) +
  ggplot2::scale_fill_manual(values = pond_cols, drop = FALSE) +
  ggplot2::labs(
    x = "Metric value",
    y = "Pond type"
  ) +
  ggplot2::guides(fill = "none") +
  base_theme

# -----------------------------
# 10. Combine and save
# -----------------------------
figure7 <- panelA / panelB +
  patchwork::plot_layout(heights = c(1.05, 1.00)) +
  patchwork::plot_annotation(tag_levels = "A")

print(figure7)

ggplot2::ggsave(
  filename = file.path(output_dir, "Figure7_hotspot_probability_and_stability.tiff"),
  plot = figure7,
  width = 16,
  height = 9,
  dpi = 600
)

utils::write.csv(
  pred_summary,
  file.path(output_dir, "Figure7_panelA_model_predicted_probabilities.csv"),
  row.names = FALSE
)

utils::write.csv(
  panelB_data,
  file.path(output_dir, "Figure7_panelB_robustCV_MAD_plot_data.csv"),
  row.names = FALSE
)

cat("\nFigure 7 completed successfully. Files saved to:\n")
cat(output_dir, "\n")

