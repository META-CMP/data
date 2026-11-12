# Creates range of IRF correction of additional relevant studies

# Source the setup file ----
source(here::here("analysis/working_paper_1/setup_wp_1.R"))

# Load required libraries ----
library(plotly) # For interactive plots
library(JWileymisc) # For winsorizing

# Source required functions ----
source(here::here("analysis/R/plot_average_irfs.R"))
source(here::here("analysis/R/meta_analysis.R"))
source(here::here("analysis/R/apply_winsorization.R"))
source(here::here("analysis/R/kasy_MetaStudiesFunctions.R"))
source(here::here("analysis/R/kasy_RobustVariance.R"))
source(here::here("analysis/R/kasy_MetaStudiesPlots.R"))

# Robustness check 23: Add the studies of the appendix (snowballing references never screened) 

data_app_env <- new.env()
load(here::here("data/final_data_appendix_snowballing.RData"), envir = data_app_env)
data_app <- data_app_env$data %>%
  mutate(is_top_tier = ifelse(`publication title` == "Quantitative Economics", 1, top_5_or_tier)) # As in setup_wp_1.R
remove(data_app_env)

# Test that no appendix study is already in the main sample
if (any(unique(data_app$key) %in% unique(d_qc$key))) {
  stop("Appendix studies already in the main sample: ",
       paste(intersect(unique(data_app$key), unique(d_qc$key)), collapse = ", "))
}

# Append the appendix studies to the main sample.

for (v in intersect(names(d_qc), names(data_app))) {
  if (identical(class(data_app[[v]]), class(d_qc[[v]]))) next
  if (all(is.na(data_app[[v]]))) {
    data_app[[v]] <- d_qc[[v]][rep(NA_integer_, nrow(data_app))]
  } else if (is.list(d_qc[[v]]) && !is.list(data_app[[v]])) {
    data_app[[v]] <- as.list(data_app[[v]])
  } else if (is.character(d_qc[[v]]) && is.atomic(data_app[[v]])) {
    data_app[[v]] <- as.character(data_app[[v]])
  } else if (is.numeric(d_qc[[v]]) && is.numeric(data_app[[v]])) {
    next # integer and double are combined by bind_rows()
  } else if (is.numeric(d_qc[[v]]) && is.character(data_app[[v]]) &&
             !any(is.na(suppressWarnings(as.numeric(data_app[[v]][!is.na(data_app[[v]])]))))) {
    data_app[[v]] <- as.numeric(data_app[[v]])
  } else {
    stop("Column ", v, " is ", paste(class(d_qc[[v]]), collapse = "/"), " in the main sample and ",
         paste(class(data_app[[v]]), collapse = "/"), " in the appendix studies")
  }
  message("Column ", v, ": type of the main sample (", paste(class(d_qc[[v]]), collapse = "/"), ")")
}
d_qc_app <- bind_rows(d_qc %>% mutate(appendix_snowballing = 0), data_app)
d_no_qc_app <- d_qc_app %>% filter(quality_concern != 1)

# Studies, models and observations of the main sample (0) and of the appendix (1)
d_no_qc_app %>%
  group_by(appendix_snowballing) %>%
  summarise(studies = n_distinct(key),
            models = n_distinct(paste(key, model_id)),
            observations = n())

# Capping procedure for period 0 precision and se ----
# period_0_capping_se_prec.R caps d_no_qc. It is run here on d_no_qc_app, so that the caps are
# computed with the appendix studies, as if they had been in the sample from the start.
d_no_qc_main <- d_no_qc
d_no_qc <- d_no_qc_app
source(here::here("analysis/working_paper_1/period_0_capping_se_prec.R"))
d_no_qc_app <- d_no_qc
d_no_qc <- d_no_qc_main
remove(d_no_qc_main)

# Sub-folder for figures ----
subfolder <- "appendix_snowballing" # Robustness check 23
# This version:
# Methods:
## FAT-PET unweighted
## FAT-PET
## PEESE unweighted
## PEESE
## WAAP (2.8, horizon-based model selection)
## WAAP (2.8, horizon-based model selection) unweighted
## AK
# Sampling: no, full sample
# Winsorization: 0, 0.01, 0.02, 0.03, 0.04, 0.05

# Define additional functions ----

# Function to extract intercepts
extract_intercepts <- function(model, method) {
  if (method == "AK") {
    estimate <- model$tidy[1, 2]
    se <- model$tidy[1, 3]
    ci_lower <- estimate - se * qnorm(1 - (1 - conflevel) / 2)
    ci_upper <- estimate + se * qnorm(1 - (1 - conflevel) / 2)
  } else {
    ci <- confint(model, level = conflevel)
    estimate <- unname(coef(model)[1])
    ci_lower <- unname(ci[1, 1])
    ci_upper <- unname(ci[1, 2])
  }
  return(c(estimate = estimate, lower = ci_lower, upper = ci_upper))
}

# Function to combine results
combine_results <- function(results_list, method_name) {
  lapply(names(results_list), function(wins_name) {
    results <- results_list[[wins_name]][[method_name]]
    intercepts <- lapply(results, extract_intercepts, method = method_name)
    df <- do.call(rbind, intercepts)
    df <- as.data.frame(df)
    df$period <- as.numeric(rownames(df))
    df$wins_para <- wins_name
    df$method <- method_name
    return(df)
  })
}

analyze_fullsample <- function(subsample_id) {
  # Instead of sampling, just use the filtered data directly
  subsample <- filtered_data
  
  results_list <- lapply(wins_para_levels, function(wins) perform_meta_analysis(subsample, wins))
  names(results_list) <- paste0("wins_", wins_para_levels)
  
  # Combine results for all methods
  final_fatpet_uw <- do.call(rbind, combine_results(results_list, "fatpet_uw"))
  final_fatpet <- do.call(rbind, combine_results(results_list, "fatpet"))
  final_peese_uw <- do.call(rbind, combine_results(results_list, "peese_uw"))
  final_peese <- do.call(rbind, combine_results(results_list, "peese"))
  final_waap_uw <- do.call(rbind, combine_results(results_list, "waap_uw"))
  final_waap <- do.call(rbind, combine_results(results_list, "waap"))
  final_ak <- do.call(rbind, combine_results(results_list, "AK"))
  
  # Combine all method results into a single final data frame
  final_df <- rbind(final_fatpet_uw,
                    final_fatpet,
                    final_peese_uw,
                    final_peese,
                    final_waap_uw,
                    final_waap,
                    final_ak
  )
  final_df$subsample <- subsample_id
  
  return(final_df)
}


# Set range of winsorization levels for estimations
wins_para_levels <- c(0, 0.01, 0.02, 0.03, 0.04, 0.05)

# Define periods for estimation
chosen_periods <- seq(0, 60, by = 3)

# For output ----
out_var <- "output"

# Function to perform multiple meta-analyses for a given wins level for output
perform_meta_analysis <- function(data, wins, se_opt = "upper", waap_horizon = 12) {
  list(
    fatpet_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt, 
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "FAT-PET", 
      cluster_se = TRUE),
    fatpet = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = FALSE,
      prec_weighted = TRUE,
      estimation = "FAT-PET",
      cluster_se = TRUE
    ),
    peese_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt, 
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "PEESE", 
      cluster_se = TRUE),
    peese = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = FALSE,
      prec_weighted = TRUE,
      estimation = "PEESE",
      cluster_se = TRUE
    ),
    waap = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = TRUE,
      ap_horizon = waap_horizon,
      ap_prec_weighted = TRUE,
      ap_parameter = 2.8,
      prec_weighted = FALSE,
      estimation = "UWLS",
      cluster_se = TRUE
    ),
    waap_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = TRUE,
      ap_horizon = waap_horizon,
      ap_prec_weighted = FALSE,
      ap_parameter = 2.8,
      prec_weighted = FALSE,
      estimation = "UWLS",
      cluster_se = TRUE
    ),
    AK = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "AK",
      cluster_se = TRUE,
      cutoff_val = 1,
      AK_modelmu = "t",
      AK_symmetric = FALSE,
      AK_conf_level = conflevel,
      ak_plot = "both"
    )
  )
}

filtered_data <- d_no_qc_app %>%
  filter(period.month %in% c(0, chosen_periods), outcome == out_var)

# Initialize a list to store results
all_results <- list()

# Compute results using the functions from above
results <- lapply(1:1, analyze_fullsample)

# Combine results for all subsamples
all_results_df <- do.call(rbind, results)

# Corrections per period
all_results_df %>%
  group_by(period) %>%
  summarise(
    n()
  )

# Use 95% region of estimate per period. 
min_max_per_period_95 <- all_results_df %>%
  group_by(period) %>%
  summarise(
    min_estimate = quantile(estimate,0.025, na.rm = TRUE),
    max_estimate = quantile(estimate,0.975, na.rm = TRUE)
  ) %>% ungroup()

# Use 68% region of estimate per period. 
min_max_per_period_68 <- all_results_df %>%
  group_by(period) %>%
  summarise(
    min_estimate = quantile(estimate,0.16, na.rm = TRUE),
    max_estimate = quantile(estimate,0.84, na.rm = TRUE)
  ) %>% ungroup()

# Mean estimate per period. 
mean_median_per_period <- all_results_df %>%
  group_by(period) %>%
  summarise(
    mean = mean(estimate),
    median = median(estimate)
  ) %>% ungroup()

# Generate the average IRF data and plot
figure_irf_range_correction_output <- plot_average_irfs(
  filtered_data,
  period_limit = 60,
  winsor = TRUE,
  wins_par = wins_para,
  show_median = FALSE,
  corrected_irf = NULL,
  show_legend = FALSE,
  return_data = TRUE,
  show_CIs = TRUE,
  show_percentiles = FALSE
)

# Join average IRF data with correction data
min_max_per_period_95 <- min_max_per_period_95 %>%
  rename(period.month = period, correction.min_estimate_95 = min_estimate, correction.max_estimate_95 = max_estimate)
min_max_per_period_68 <- min_max_per_period_68 %>%
  rename(period.month = period, correction.min_estimate_68 = min_estimate, correction.max_estimate_68 = max_estimate)
mean_median_per_period <- mean_median_per_period %>%
  rename(period.month = period, correction.mean = mean, correction.median = median)
figure_irf_range_correction_output$data <- figure_irf_range_correction_output$data %>%
  left_join(min_max_per_period_95, by = "period.month") %>%
  left_join(min_max_per_period_68, by = "period.month") %>%
  left_join(mean_median_per_period, by = "period.month")
# Save figure data as csv
write_csv(figure_irf_range_correction_output$data, here::here(paste0("analysis/working_paper_1/figures/irf_range_correction/", subfolder, "/figure_irf_range_correction_output_robust_23.csv")))

# Export to PDF with ggplot (It does not work orca) ----

df_plot <- figure_irf_range_correction_output$data

p_out <- ggplot(df_plot, aes(x = period.month)) +
  
  # Blue confidence bands (average IRF)
  geom_ribbon(aes(ymin = avg_CI.lower_95, ymax = avg_CI.upper_95),
              fill = "deepskyblue3", alpha = 0.12) +
  geom_ribbon(aes(ymin = avg_CI.lower_68, ymax = avg_CI.upper_68),
              fill = "deepskyblue3", alpha = 0.28) +
  
  # Green publication-bias corrected ranges
  geom_ribbon(aes(ymin = correction.min_estimate_95, ymax = correction.max_estimate_95),
              fill = "darkgreen", alpha = 0.20) +
  geom_ribbon(aes(ymin = correction.min_estimate_68, ymax = correction.max_estimate_68),
              fill = "darkgreen", alpha = 0.35) +
  
  # Lines
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
  geom_line(aes(y = avg.effect), color = "deepskyblue4", linewidth = 1.1) +
  geom_line(aes(y = correction.mean), color = "darkgreen", linetype = "dashed", linewidth = 0.9) +
  
  coord_cartesian(ylim = c(-2.75, 0.75)) +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(-2.5, 0.5, by = 1), expand = c(0, 0)) +
  
  labs(title = "Output response (%)", x = "Month", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, size = 14, color="grey30"),
    panel.grid.minor = element_blank(),
    axis.text.y  = element_text(color = "grey30"),
    axis.ticks.y = element_line(color = "grey30"),
    axis.line.y  = element_line(color = "grey30"),
    axis.title.x = element_text(color = "grey30"),
    legend.text  = element_text(color = "grey30"),
    legend.title = element_text(color = "grey30")
  )

p_out

# --- Export to PDF ---
out_pdf <- here::here(
  paste0("analysis/working_paper_1/figures/irf_range_correction/", subfolder,
         "/figure_irf_range_correction_output_robust_23.pdf")
)
dir.create(dirname(out_pdf), recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = out_pdf,
  plot     = p_out,
  width    = 360/72,
  height   = (486 * 0.65)/72,
  units    = "in",
  device   = cairo_pdf
)

# For price level ----
out_var <- "inflation"

# Function to perform multiple meta-analyses for a given wins level for price level 
perform_meta_analysis <- function(data, wins, se_opt = "upper", waap_horizon = 48) {
  list(
    fatpet_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt, 
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "FAT-PET", 
      cluster_se = TRUE),
    fatpet = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = FALSE,
      prec_weighted = TRUE,
      estimation = "FAT-PET",
      cluster_se = TRUE
    ),
    peese_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt, 
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "PEESE", 
      cluster_se = TRUE),
    peese = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = FALSE,
      prec_weighted = TRUE,
      estimation = "PEESE",
      cluster_se = TRUE
    ),
    waap = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = TRUE,
      ap_horizon = waap_horizon,
      ap_prec_weighted = TRUE,
      ap_parameter = 2.8,
      prec_weighted = FALSE,
      estimation = "UWLS",
      cluster_se = TRUE
    ),
    waap_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = TRUE,
      ap_horizon = waap_horizon,
      ap_prec_weighted = FALSE,
      ap_parameter = 2.8,
      prec_weighted = FALSE,
      estimation = "UWLS",
      cluster_se = TRUE
    ),
    AK = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "AK",
      cluster_se = TRUE,
      cutoff_val = 1,
      AK_modelmu = "t",
      AK_symmetric = FALSE,
      AK_conf_level = conflevel,
      ak_plot = "both"
    )
  )
}

filtered_data <- d_no_qc_app %>%
  filter(period.month %in% c(0, chosen_periods), outcome == out_var)

# Initialize a list to store results
all_results <- list()

# Compute results using the functions from above
results <- lapply(1:1, analyze_fullsample)

# Combine results for all subsamples
all_results_df <- do.call(rbind, results)

# Corrections per period
all_results_df %>%
  group_by(period) %>%
  summarise(
    n()
  )

# Use 95% region of estimate per period. 
min_max_per_period_95 <- all_results_df %>%
  group_by(period) %>%
  summarise(
    min_estimate = quantile(estimate,0.025, na.rm = TRUE),
    max_estimate = quantile(estimate,0.975, na.rm = TRUE)
  ) %>% ungroup()

# Use 68% region of estimate per period. 
min_max_per_period_68 <- all_results_df %>%
  group_by(period) %>%
  summarise(
    min_estimate = quantile(estimate,0.16, na.rm = TRUE),
    max_estimate = quantile(estimate,0.84, na.rm = TRUE)
  ) %>% ungroup()

# Mean estimate per period. 
mean_median_per_period <- all_results_df %>%
  group_by(period) %>%
  summarise(
    mean = mean(estimate),
    median = median(estimate)
  ) %>% ungroup()

# Generate the average IRF data and plot
figure_irf_range_correction_pricelevel <- plot_average_irfs(
  filtered_data,
  period_limit = 60,
  winsor = TRUE,
  wins_par = wins_para,
  show_median = FALSE,
  corrected_irf = NULL,
  show_legend = FALSE,
  return_data = TRUE,
  show_CIs = TRUE,
  show_percentiles = FALSE
)

# Join average IRF data with correction data
min_max_per_period_95 <- min_max_per_period_95 %>%
  rename(period.month = period, correction.min_estimate_95 = min_estimate, correction.max_estimate_95 = max_estimate)
min_max_per_period_68 <- min_max_per_period_68 %>%
  rename(period.month = period, correction.min_estimate_68 = min_estimate, correction.max_estimate_68 = max_estimate)
mean_median_per_period <- mean_median_per_period %>%
  rename(period.month = period, correction.mean = mean, correction.median = median)
figure_irf_range_correction_pricelevel$data <- figure_irf_range_correction_pricelevel$data %>%
  left_join(min_max_per_period_95, by = "period.month") %>%
  left_join(min_max_per_period_68, by = "period.month") %>%
  left_join(mean_median_per_period, by = "period.month")
# Save figure data as csv
write_csv(figure_irf_range_correction_pricelevel$data, here::here(paste0("analysis/working_paper_1/figures/irf_range_correction/", subfolder, "/figure_irf_range_correction_pricelevel_robust_23.csv")))

# Export to PDF with ggplot (It does not work orca) ----

df_plot <- figure_irf_range_correction_pricelevel$data

p_out <- ggplot(df_plot, aes(x = period.month)) +
  
  # Blue confidence bands (average IRF)
  geom_ribbon(aes(ymin = avg_CI.lower_95, ymax = avg_CI.upper_95),
              fill = "deepskyblue3", alpha = 0.12) +
  geom_ribbon(aes(ymin = avg_CI.lower_68, ymax = avg_CI.upper_68),
              fill = "deepskyblue3", alpha = 0.28) +
  
  # Green publication-bias corrected ranges
  geom_ribbon(aes(ymin = correction.min_estimate_95, ymax = correction.max_estimate_95),
              fill = "darkgreen", alpha = 0.20) +
  geom_ribbon(aes(ymin = correction.min_estimate_68, ymax = correction.max_estimate_68),
              fill = "darkgreen", alpha = 0.35) +
  
  # Lines
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
  geom_line(aes(y = avg.effect), color = "deepskyblue4", linewidth = 1.1) +
  geom_line(aes(y = correction.mean), color = "darkgreen", linetype = "dashed", linewidth = 0.9) +
  
  coord_cartesian(ylim = c(-2.75, 0.75)) +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(-2.5, 0.5, by = 1), expand = c(0, 0)) +
  
  labs(title = "Price level response (%)", x = "Month", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, size = 14, color="grey30"),
    panel.grid.minor = element_blank(),
    axis.text.y  = element_text(color = "grey30"),
    axis.ticks.y = element_line(color = "grey30"),
    axis.line.y  = element_line(color = "grey30"),
    axis.title.x = element_text(color = "grey30"),
    legend.text  = element_text(color = "grey30"),
    legend.title = element_text(color = "grey30")
  )

p_out

# --- Export to PDF ---
out_pdf <- here::here(
  paste0("analysis/working_paper_1/figures/irf_range_correction/", subfolder,
         "/figure_irf_range_correction_pricelevel_robust_23.pdf")
)
dir.create(dirname(out_pdf), recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = out_pdf,
  plot     = p_out,
  width    = 360/72,
  height   = (486 * 0.65)/72,
  units    = "in",
  device   = cairo_pdf
)

# For interest rate ----
out_var <- "rate"

# Restrict range of winsorization levels for AK estimation (higher values fail due to singularity issues)
wins_para_levels_ak <- c(0, 0.01, 0.02)  # Restricted range for AK method

# Modified perform_meta_analysis function for interest rate to allow for restriction of wins levels for AK
perform_meta_analysis <- function(data, wins, se_opt = "avg", waap_horizon = 12) {
  # Check if this wins level is available for AK
  wins_ak <- ifelse(wins %in% wins_para_levels_ak, wins, NA)
  
  results <- list(
    fatpet_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt, 
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "FAT-PET", 
      cluster_se = TRUE),
    fatpet = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = FALSE,
      prec_weighted = TRUE,
      estimation = "FAT-PET",
      cluster_se = TRUE
    ),
    peese_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt, 
      periods = chosen_periods,
      wins = wins,
      prec_weighted = FALSE,
      estimation = "PEESE", 
      cluster_se = TRUE),
    peese = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = FALSE,
      prec_weighted = TRUE,
      estimation = "PEESE",
      cluster_se = TRUE
    ),
    waap = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = TRUE,
      ap_horizon = waap_horizon,
      ap_prec_weighted = TRUE,
      ap_parameter = 2.8,
      prec_weighted = FALSE,
      estimation = "UWLS",
      cluster_se = TRUE
    ),
    waap_uw = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins,
      ap = TRUE,
      ap_horizon = waap_horizon,
      ap_prec_weighted = FALSE,
      ap_parameter = 2.8,
      prec_weighted = FALSE,
      estimation = "UWLS",
      cluster_se = TRUE
    )
  )
  
  # Only add AK if wins level is available for AK
  if (!is.na(wins_ak)) {
    results$AK = meta_analysis(
      data = data,
      outvar = out_var,
      se_option = se_opt,
      periods = chosen_periods,
      wins = wins_ak,
      
      first_period_wins_mean = wins_ak,
      prec_weighted = FALSE,
      estimation = "AK",
      cluster_se = TRUE,
      cutoff_val = 1,
      AK_modelmu = "t",
      AK_symmetric = FALSE,
      AK_conf_level = conflevel,
      ak_plot = "both"
    )
  }
  
  return(results)
}

# Modified analyze_fullsample function for interest rate to allow for missing AK results
analyze_fullsample <- function(subsample_id) {
  subsample <- filtered_data
  
  # First, run all methods with their respective winsorization levels
  results_list <- lapply(wins_para_levels, function(wins) perform_meta_analysis(subsample, wins))
  names(results_list) <- paste0("wins_", wins_para_levels)
  
  # Now we need to handle the missing AK results for wins > 0.02
  # We'll use the AK results from wins = 0.02 for higher winsorization levels
  ak_results_max <- results_list[["wins_0.02"]][["AK"]]
  
  for (wins in wins_para_levels[wins_para_levels > 0.02]) {
    wins_name <- paste0("wins_", wins)
    if (is.null(results_list[[wins_name]][["AK"]])) {
      # Copy AK results from max available winsorization level
      # but we need to update the wins_para label in the results
      results_list[[wins_name]][["AK"]] <- ak_results_max
    }
  }
  
  # Combine results for all methods
  final_fatpet_uw <- do.call(rbind, combine_results(results_list, "fatpet_uw"))
  final_fatpet <- do.call(rbind, combine_results(results_list, "fatpet"))
  final_peese_uw <- do.call(rbind, combine_results(results_list, "peese_uw"))
  final_peese <- do.call(rbind, combine_results(results_list, "peese"))
  final_waap_uw <- do.call(rbind, combine_results(results_list, "waap_uw"))
  final_waap <- do.call(rbind, combine_results(results_list, "waap"))
  
  # For AK, only include results where it was actually computed
  ak_results_to_combine <- list()
  for (wins in wins_para_levels_ak) {
    wins_name <- paste0("wins_", wins)
    ak_results_to_combine[[wins_name]] <- results_list[[wins_name]]
  }
  final_ak <- do.call(rbind, combine_results(ak_results_to_combine, "AK"))
  
  # Combine all method results into a single final data frame
  final_df <- rbind(final_fatpet_uw,
                    final_fatpet,
                    final_peese_uw,
                    final_peese,
                    final_waap_uw,
                    final_waap,
                    final_ak
  )
  final_df$subsample <- subsample_id
  
  return(final_df)
}

filtered_data <- d_no_qc_app %>%
  filter(period.month %in% c(0, chosen_periods), outcome == out_var)

# Initialize a list to store results
all_results <- list()

# Compute results using the functions from above
results <- lapply(1:1, analyze_fullsample)

# Combine results for all subsamples
all_results_df <- do.call(rbind, results)

# Corrections per period
all_results_df %>%
  group_by(period) %>%
  summarise(
    n()
  )

# Use 95% region of estimate per period. 
min_max_per_period_95 <- all_results_df %>%
  group_by(period) %>%
  summarise(
    min_estimate = quantile(estimate,0.025, na.rm = TRUE),
    max_estimate = quantile(estimate,0.975, na.rm = TRUE)
  ) %>% ungroup()

# Use 68% region of estimate per period. 
min_max_per_period_68 <- all_results_df %>%
  group_by(period) %>%
  summarise(
    min_estimate = quantile(estimate,0.16, na.rm = TRUE),
    max_estimate = quantile(estimate,0.84, na.rm = TRUE)
  ) %>% ungroup()

# Mean estimate per period. 
mean_median_per_period <- all_results_df %>%
  group_by(period) %>%
  summarise(
    mean = mean(estimate),
    median = median(estimate)
  ) %>% ungroup()

# Generate the average IRF data and plot
figure_irf_range_correction_rate <- plot_average_irfs(
  filtered_data,
  period_limit = 60,
  winsor = TRUE,
  wins_par = wins_para,
  show_median = FALSE,
  corrected_irf = NULL,
  show_legend = T,
  return_data = TRUE,
  show_CIs = TRUE,
  show_percentiles = FALSE
)

# Join average IRF data with correction data
min_max_per_period_95 <- min_max_per_period_95 %>%
  rename(period.month = period, correction.min_estimate_95 = min_estimate, correction.max_estimate_95 = max_estimate)
min_max_per_period_68 <- min_max_per_period_68 %>%
  rename(period.month = period, correction.min_estimate_68 = min_estimate, correction.max_estimate_68 = max_estimate)
mean_median_per_period <- mean_median_per_period %>%
  rename(period.month = period, correction.mean = mean, correction.median = median)
figure_irf_range_correction_rate$data <- figure_irf_range_correction_rate$data %>%
  left_join(min_max_per_period_95, by = "period.month") %>%
  left_join(min_max_per_period_68, by = "period.month") %>%
  left_join(mean_median_per_period, by = "period.month")
# Save figure data as csv
write_csv(figure_irf_range_correction_rate$data, here::here(paste0("analysis/working_paper_1/figures/irf_range_correction/", subfolder, "/figure_irf_range_correction_rate_robust_23.csv")))

# Export to PDF with ggplot (It does not work orca) ----

df_plot <- figure_irf_range_correction_rate$data

p_out <- ggplot(df_plot, aes(x = period.month)) +
  
  # Blue confidence bands (average IRF)
  geom_ribbon(aes(ymin = avg_CI.lower_95, ymax = avg_CI.upper_95),
              fill = "deepskyblue3", alpha = 0.12) +
  geom_ribbon(aes(ymin = avg_CI.lower_68, ymax = avg_CI.upper_68),
              fill = "deepskyblue3", alpha = 0.28) +
  
  # Green publication-bias corrected ranges
  geom_ribbon(aes(ymin = correction.min_estimate_95, ymax = correction.max_estimate_95),
              fill = "darkgreen", alpha = 0.20) +
  geom_ribbon(aes(ymin = correction.min_estimate_68, ymax = correction.max_estimate_68),
              fill = "darkgreen", alpha = 0.35) +
  
  # Lines
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey30") +
  geom_line(aes(y = avg.effect), color = "deepskyblue4", linewidth = 1.1) +
  geom_line(aes(y = correction.mean), color = "darkgreen", linetype = "dashed", linewidth = 0.9) +
  
  coord_cartesian(ylim = c(-1, 1.5)) +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(-1, 1.5, by = 0.5), expand = c(0, 0)) +
  
  labs(title = "Interest rate response (%-points)", x = "Month", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, size = 14, color="grey30"),
    panel.grid.minor = element_blank(),
    axis.text.y  = element_text(color = "grey30"),
    axis.ticks.y = element_line(color = "grey30"),
    axis.line.y  = element_line(color = "grey30"),
    axis.title.x = element_text(color = "grey30"),
    legend.text  = element_text(color = "grey30"),
    legend.title = element_text(color = "grey30")
  )

p_out

# --- Export to PDF ---
out_pdf <- here::here(
  paste0("analysis/working_paper_1/figures/irf_range_correction/", subfolder,
         "/figure_irf_range_correction_rate_robust_23.pdf")
)
dir.create(dirname(out_pdf), recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = out_pdf,
  plot     = p_out,
  width    = 360/72,
  height   = (486 * 0.65)/72,
  units    = "in",
  device   = cairo_pdf
)

beepr::beep()

