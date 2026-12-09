# Creates time series of z-statistics, effects and standard errors by publication year

# Source the setup file ----
source(here::here("analysis/working_paper_1/setup_wp_1.R"))

# Load required libraries ----
library(dplyr)
library(ggplot2)
library(tidyr)
library(readr)

# Source required functions ----
source(here::here("analysis/R/data_prep_counterfactual.R"))

# Define general folder path to save figures and their data
save_path <- "analysis/working_paper_1/figures/z_stat_time_series/"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

# Labels ----
ident_levels <- c("Cholesky & SVAR", "Sign restrictions", "High frequency", "Narrative", "Other")
method_levels <- c("VAR", "LP/ARDL", "FAVAR", "Other VAR", "DSGE")
var_levels <- c("z-statistic", "Effect (%)", "Standard error")
var_files <- c("z-statistic" = "z", "Effect (%)" = "effect", "Standard error" = "se")

# Colors (as in the average IRF figures) ----
col_mean   <- "navy"      # mean
col_median <- "red3"      # median
fill_band  <- "skyblue1"  # 25th-75th percentile band

# Minimum number of papers per publication year to plot ----
# (0 = all publication years; all years stay in the CSV files with their n_papers)
min_papers <- 0
subtitle_ts <- paste0(if (min_papers > 1) paste0("Publication years with at least ", min_papers, " papers") else "All publication years",
                      "; dashed black line: linear trend of the mean")

# Plot theme (as in the average IRF figures) ----
theme_ts <- theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, size = 14, color = "grey30"),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "grey30"),
    panel.grid.minor = element_blank(),
    axis.text.y  = element_text(color = "grey30"),
    axis.ticks.y = element_line(color = "grey30"),
    axis.line.y  = element_line(color = "grey30"),
    axis.title.x = element_text(color = "grey30"),
    legend.text  = element_text(color = "grey30"),
    legend.title = element_text(color = "grey30")
  )


# For output ----
out_var <- "output"

## Data prep: z-statistics as in Figures 7-8 ----
d_z_output <- data_prep_counterfactual(d_no_qc,
                                       outvar = out_var,
                                       se_option = "upper",
                                       periods = seq(1, max(d_no_qc$period.month), 1), # impact (month 0) excluded: z not informative there (SE close to 0 under zero-impact restrictions, e.g. Cholesky)
                                       wins = wins_para,
                                       only_negative = FALSE,
                                       only_positive = FALSE
                                       )

## Add stylized horizons, identification and estimation method labels ----
d_z_output <- d_z_output %>%
  mutate(horizon = case_when(
    period.month < vsr ~ horizons[1],
    (period.month >= vsr & period.month <= smr) ~ horizons[2],
    (period.month > smr & period.month <= mlr) ~ horizons[3],
    period.month > mlr ~ horizons[4]
  ),
  horizon = factor(horizon, levels = horizons[-1]), # without impact (excluded above)
  ident = factor(recode(as.character(group_ident_broad),
                        "chol" = "Cholesky & SVAR",
                        "signr" = "Sign restrictions",
                        "hf" = "High frequency",
                        "nr" = "Narrative",
                        "idother" = "Other"),
                 levels = ident_levels),
  method = factor(recode(as.character(group_est_broad),
                         "standard_var" = "VAR",
                         "lp_ardl" = "LP/ARDL",
                         "favar" = "FAVAR",
                         "other_var" = "Other VAR",
                         "dsge" = "DSGE"),
                  levels = method_levels),
  pub_year = as.numeric(pub_year)
  ) %>%
  filter(!is.na(pub_year))

## Long format: z-statistic, effect and standard error ----
d_z_output_long <- d_z_output %>%
  select(key, model_id, pub_year, ident, method, horizon, z_stat, mean.effect, SE) %>%
  pivot_longer(cols = c(z_stat, mean.effect, SE),
               names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(recode(variable,
                                  "z_stat" = "z-statistic",
                                  "mean.effect" = "Effect (%)",
                                  "SE" = "Standard error"),
                           levels = var_levels)) %>%
  filter(is.finite(value))

## Yearly summary: all identification strategies ----
ts_output <- d_z_output_long %>%
  group_by(variable, horizon, pub_year) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    p25 = quantile(value, 0.25),
    p75 = quantile(value, 0.75),
    n_estimates = n(),
    n_papers = n_distinct(key),
    .groups = "drop"
  )

# Save data
write_csv(ts_output, file.path(save_path, "z_stat_time_series_output.csv"))

## Plot: all identification strategies ----
p_out <- ggplot(ts_output %>% filter(n_papers >= min_papers), aes(x = pub_year)) +

  # 25th-75th percentile band
  geom_ribbon(aes(ymin = p25, ymax = p75), fill = fill_band, alpha = 0.5) +

  # Lines
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
  geom_line(aes(y = mean, color = "Mean"), linewidth = 0.9) +
  geom_line(aes(y = median, color = "Median"), linewidth = 0.9) +

  # Linear trend of the mean: OLS of all estimates on the publication year (yearly means weighted by their number of estimates)
  geom_smooth(aes(y = mean, weight = n_estimates), method = "lm", formula = y ~ x, se = FALSE,
              color = "black", linetype = "dashed", linewidth = 0.8) +

  facet_wrap(~ variable + horizon, ncol = 3, scales = "free", drop = FALSE) +
  scale_color_manual(values = c("Mean" = col_mean, "Median" = col_median)) +

  labs(
    title = "Output: z-statistic, effect and standard error by publication year",
    subtitle = subtitle_ts,
    x = "Publication year",
    y = NULL,
    color = NULL
  ) +
  theme_ts

p_out

# Export PDF
ggsave(
  filename = file.path(save_path, "z_stat_time_series_output.pdf"),
  plot     = p_out,
  width    = 14,
  height   = 9,
  units    = "in",
  device   = cairo_pdf
)

## Yearly summary by identification strategy ----
ts_output_ident <- d_z_output_long %>%
  filter(!is.na(ident)) %>%
  group_by(variable, ident, horizon, pub_year) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    p25 = quantile(value, 0.25),
    p75 = quantile(value, 0.75),
    n_estimates = n(),
    n_papers = n_distinct(key),
    .groups = "drop"
  )

# Save data
write_csv(ts_output_ident, file.path(save_path, "z_stat_time_series_output_by_ident.csv"))

## Plots by identification strategy: one figure per variable ----
for (v in var_levels) {

  p_out <- ggplot(ts_output_ident %>% filter(variable == v, n_papers >= min_papers), aes(x = pub_year)) +

    # 25th-75th percentile band
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = fill_band, alpha = 0.5) +

    # Lines
    geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
    geom_line(aes(y = mean, color = "Mean"), linewidth = 0.9) +
    geom_line(aes(y = median, color = "Median"), linewidth = 0.9) +

    # Linear trend of the mean: OLS of all estimates on the publication year (yearly means weighted by their number of estimates)
    geom_smooth(aes(y = mean, weight = n_estimates), method = "lm", formula = y ~ x, se = FALSE,
                color = "black", linetype = "dashed", linewidth = 0.8) +

    facet_wrap(~ ident + horizon, ncol = 3, scales = "free", drop = FALSE) +
    scale_x_continuous(breaks = scales::breaks_extended(Q = c(1, 5, 2))) + # whole publication years on the x-axis (no 2012.5, 2017.5, ...)
    scale_color_manual(values = c("Mean" = col_mean, "Median" = col_median)) +

    labs(
      title = paste0("Output: ", v, " by publication year and identification"),
      subtitle = subtitle_ts,
      x = "Publication year",
      y = NULL,
      color = NULL
    ) +
    theme_ts

  print(p_out)

  # Export PDF
  ggsave(
    filename = file.path(save_path, paste0("z_stat_time_series_output_by_ident_", var_files[[v]], ".pdf")),
    plot     = p_out,
    width    = 14,
    height   = 14,
    units    = "in",
    device   = cairo_pdf
  )
}

## Yearly summary by estimation method ----
ts_output_method <- d_z_output_long %>%
  filter(!is.na(method)) %>%
  group_by(variable, method, horizon, pub_year) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    p25 = quantile(value, 0.25),
    p75 = quantile(value, 0.75),
    n_estimates = n(),
    n_papers = n_distinct(key),
    .groups = "drop"
  )

# Save data
write_csv(ts_output_method, file.path(save_path, "z_stat_time_series_output_by_method.csv"))

## Plots by estimation method: one figure per variable ----
for (v in var_levels) {

  # Plot data: only estimation methods with at least two publication years with min_papers papers (a line needs two years)
  df_plot <- ts_output_method %>%
    filter(variable == v, n_papers >= min_papers) %>%
    group_by(method) %>%
    filter(n_distinct(pub_year) >= 2) %>%
    ungroup() %>%
    mutate(method = droplevels(method))

  p_out <- ggplot(df_plot, aes(x = pub_year)) +

    # 25th-75th percentile band
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = fill_band, alpha = 0.5) +

    # Lines
    geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
    geom_line(aes(y = mean, color = "Mean"), linewidth = 0.9) +
    geom_line(aes(y = median, color = "Median"), linewidth = 0.9) +

    # Linear trend of the mean: OLS of all estimates on the publication year (yearly means weighted by their number of estimates)
    geom_smooth(aes(y = mean, weight = n_estimates), method = "lm", formula = y ~ x, se = FALSE,
                color = "black", linetype = "dashed", linewidth = 0.8) +

    facet_wrap(~ method + horizon, ncol = 3, scales = "free", drop = FALSE) +
    scale_color_manual(values = c("Mean" = col_mean, "Median" = col_median)) +

    labs(
      title = paste0("Output: ", v, " by publication year and estimation method"),
      subtitle = subtitle_ts,
      x = "Publication year",
      y = NULL,
      color = NULL
    ) +
    theme_ts

  print(p_out)

  # Export PDF
  ggsave(
    filename = file.path(save_path, paste0("z_stat_time_series_output_by_method_", var_files[[v]], ".pdf")),
    plot     = p_out,
    width    = 14,
    height   = 2.8 * nlevels(df_plot$method) + 1,
    units    = "in",
    device   = cairo_pdf
  )
}


# For price level ----
out_var <- "inflation"

## Data prep: z-statistics as in Figures 7-8 ----
d_z_pricelevel <- data_prep_counterfactual(d_no_qc,
                                           outvar = out_var,
                                           se_option = "upper",
                                           periods = seq(1, max(d_no_qc$period.month), 1), # impact (month 0) excluded: z not informative there (SE close to 0 under zero-impact restrictions, e.g. Cholesky)
                                           wins = wins_para,
                                           only_negative = FALSE,
                                           only_positive = FALSE
                                           )

## Add stylized horizons, identification and estimation method labels ----
d_z_pricelevel <- d_z_pricelevel %>%
  mutate(horizon = case_when(
    period.month < vsr ~ horizons[1],
    (period.month >= vsr & period.month <= smr) ~ horizons[2],
    (period.month > smr & period.month <= mlr) ~ horizons[3],
    period.month > mlr ~ horizons[4]
  ),
  horizon = factor(horizon, levels = horizons[-1]), # without impact (excluded above)
  ident = factor(recode(as.character(group_ident_broad),
                        "chol" = "Cholesky & SVAR",
                        "signr" = "Sign restrictions",
                        "hf" = "High frequency",
                        "nr" = "Narrative",
                        "idother" = "Other"),
                 levels = ident_levels),
  method = factor(recode(as.character(group_est_broad),
                         "standard_var" = "VAR",
                         "lp_ardl" = "LP/ARDL",
                         "favar" = "FAVAR",
                         "other_var" = "Other VAR",
                         "dsge" = "DSGE"),
                  levels = method_levels),
  pub_year = as.numeric(pub_year)
  ) %>%
  filter(!is.na(pub_year))

## Long format: z-statistic, effect and standard error ----
d_z_pricelevel_long <- d_z_pricelevel %>%
  select(key, model_id, pub_year, ident, method, horizon, z_stat, mean.effect, SE) %>%
  pivot_longer(cols = c(z_stat, mean.effect, SE),
               names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(recode(variable,
                                  "z_stat" = "z-statistic",
                                  "mean.effect" = "Effect (%)",
                                  "SE" = "Standard error"),
                           levels = var_levels)) %>%
  filter(is.finite(value))

## Yearly summary: all identification strategies ----
ts_pricelevel <- d_z_pricelevel_long %>%
  group_by(variable, horizon, pub_year) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    p25 = quantile(value, 0.25),
    p75 = quantile(value, 0.75),
    n_estimates = n(),
    n_papers = n_distinct(key),
    .groups = "drop"
  )

# Save data
write_csv(ts_pricelevel, file.path(save_path, "z_stat_time_series_pricelevel.csv"))

## Plot: all identification strategies ----
p_out <- ggplot(ts_pricelevel %>% filter(n_papers >= min_papers), aes(x = pub_year)) +

  # 25th-75th percentile band
  geom_ribbon(aes(ymin = p25, ymax = p75), fill = fill_band, alpha = 0.5) +

  # Lines
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
  geom_line(aes(y = mean, color = "Mean"), linewidth = 0.9) +
  geom_line(aes(y = median, color = "Median"), linewidth = 0.9) +

  # Linear trend of the mean: OLS of all estimates on the publication year (yearly means weighted by their number of estimates)
  geom_smooth(aes(y = mean, weight = n_estimates), method = "lm", formula = y ~ x, se = FALSE,
              color = "black", linetype = "dashed", linewidth = 0.8) +

  facet_wrap(~ variable + horizon, ncol = 3, scales = "free", drop = FALSE) +
  scale_color_manual(values = c("Mean" = col_mean, "Median" = col_median)) +

  labs(
    title = "Price level: z-statistic, effect and standard error by publication year",
    subtitle = subtitle_ts,
    x = "Publication year",
    y = NULL,
    color = NULL
  ) +
  theme_ts

p_out

# Export PDF
ggsave(
  filename = file.path(save_path, "z_stat_time_series_pricelevel.pdf"),
  plot     = p_out,
  width    = 14,
  height   = 9,
  units    = "in",
  device   = cairo_pdf
)

## Yearly summary by identification strategy ----
ts_pricelevel_ident <- d_z_pricelevel_long %>%
  filter(!is.na(ident)) %>%
  group_by(variable, ident, horizon, pub_year) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    p25 = quantile(value, 0.25),
    p75 = quantile(value, 0.75),
    n_estimates = n(),
    n_papers = n_distinct(key),
    .groups = "drop"
  )

# Save data
write_csv(ts_pricelevel_ident, file.path(save_path, "z_stat_time_series_pricelevel_by_ident.csv"))

## Plots by identification strategy: one figure per variable ----
for (v in var_levels) {

  p_out <- ggplot(ts_pricelevel_ident %>% filter(variable == v, n_papers >= min_papers), aes(x = pub_year)) +

    # 25th-75th percentile band
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = fill_band, alpha = 0.5) +

    # Lines
    geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
    geom_line(aes(y = mean, color = "Mean"), linewidth = 0.9) +
    geom_line(aes(y = median, color = "Median"), linewidth = 0.9) +

    # Linear trend of the mean: OLS of all estimates on the publication year (yearly means weighted by their number of estimates)
    geom_smooth(aes(y = mean, weight = n_estimates), method = "lm", formula = y ~ x, se = FALSE,
                color = "black", linetype = "dashed", linewidth = 0.8) +

    facet_wrap(~ ident + horizon, ncol = 3, scales = "free", drop = FALSE) +
    scale_x_continuous(breaks = scales::breaks_extended(Q = c(1, 5, 2))) + # whole publication years on the x-axis (no 2012.5, 2017.5, ...)
    scale_color_manual(values = c("Mean" = col_mean, "Median" = col_median)) +

    labs(
      title = paste0("Price level: ", v, " by publication year and identification"),
      subtitle = subtitle_ts,
      x = "Publication year",
      y = NULL,
      color = NULL
    ) +
    theme_ts

  print(p_out)

  # Export PDF
  ggsave(
    filename = file.path(save_path, paste0("z_stat_time_series_pricelevel_by_ident_", var_files[[v]], ".pdf")),
    plot     = p_out,
    width    = 14,
    height   = 14,
    units    = "in",
    device   = cairo_pdf
  )
}

## Yearly summary by estimation method ----
ts_pricelevel_method <- d_z_pricelevel_long %>%
  filter(!is.na(method)) %>%
  group_by(variable, method, horizon, pub_year) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    p25 = quantile(value, 0.25),
    p75 = quantile(value, 0.75),
    n_estimates = n(),
    n_papers = n_distinct(key),
    .groups = "drop"
  )

# Save data
write_csv(ts_pricelevel_method, file.path(save_path, "z_stat_time_series_pricelevel_by_method.csv"))

## Plots by estimation method: one figure per variable ----
for (v in var_levels) {

  # Plot data: only estimation methods with at least two publication years with min_papers papers (a line needs two years)
  df_plot <- ts_pricelevel_method %>%
    filter(variable == v, n_papers >= min_papers) %>%
    group_by(method) %>%
    filter(n_distinct(pub_year) >= 2) %>%
    ungroup() %>%
    mutate(method = droplevels(method))

  p_out <- ggplot(df_plot, aes(x = pub_year)) +

    # 25th-75th percentile band
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = fill_band, alpha = 0.5) +

    # Lines
    geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
    geom_line(aes(y = mean, color = "Mean"), linewidth = 0.9) +
    geom_line(aes(y = median, color = "Median"), linewidth = 0.9) +

    # Linear trend of the mean: OLS of all estimates on the publication year (yearly means weighted by their number of estimates)
    geom_smooth(aes(y = mean, weight = n_estimates), method = "lm", formula = y ~ x, se = FALSE,
                color = "black", linetype = "dashed", linewidth = 0.8) +

    facet_wrap(~ method + horizon, ncol = 3, scales = "free", drop = FALSE) +
    scale_color_manual(values = c("Mean" = col_mean, "Median" = col_median)) +

    labs(
      title = paste0("Price level: ", v, " by publication year and estimation method"),
      subtitle = subtitle_ts,
      x = "Publication year",
      y = NULL,
      color = NULL
    ) +
    theme_ts

  print(p_out)

  # Export PDF
  ggsave(
    filename = file.path(save_path, paste0("z_stat_time_series_pricelevel_by_method_", var_files[[v]], ".pdf")),
    plot     = p_out,
    width    = 14,
    height   = 2.8 * nlevels(df_plot$method) + 1,
    units    = "in",
    device   = cairo_pdf
  )
}
