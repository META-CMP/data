# Creates a Monte Carlo comparison of the bias-correction methods when the data come from the AK model

# Source the setup file ----
source(here::here("analysis/working_paper_1/setup_wp_1.R"))

# Load required libraries ----
library(JWileymisc) # For winsorizing

# Source required functions ----
source(here("analysis/R/meta_analysis.R"))
source(here("analysis/R/apply_winsorization.R"))
source(here("analysis/R/kasy_MetaStudiesFunctions.R"))
source(here("analysis/R/kasy_RobustVariance.R"))
source(here("analysis/R/kasy_MetaStudiesPlots.R"))

# Settings ----
months <- c(3, 12, 24, 36, 48) # Months as in the AK figures for output and price level
ak_cutoffs <- c(-1, 0, 1) # Cutoffs implied by cutoff_val = 1 and AK_symmetric = FALSE
n_sim <- 1000 # Simulated samples from the fitted AK model
n_boot <- 1000 # Study-cluster bootstrap draws for the estimates in the data
outcomes <- c(output = "output", pricelevel = "inflation")
waap_horizons <- c(output = 12, pricelevel = 36) # Horizons for the selection of adequately powered models (as in Figure 5)
method_labels <- c(mean = "Mean effect from literature", # Names and order as in Figure 5 (make_figure_average_irfs.R)
                   peese = "PEESE",
                   fatpet = "FAT-PET",
                   fatpet_ols = "OLS",
                   peese_ols = "OLS with SE\u00b2",
                   waap = "WAAP",
                   uaap = "UAAP")

# Sub-folder for figures ----
save_path <- here("analysis/working_paper_1/figures/ak_monte_carlo")
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

# Define additional functions ----

# Function to prepare the data of one month as meta_analysis() does (raw and winsorized values)
prepare_month <- function(data, out_var, horizon_month) {
  d <- data %>%
    filter(outcome %in% out_var, period.month == horizon_month) %>%
    mutate(StandardError = SE.upper, precision = precision.upper)
  apply_winsorization(d, wins = wins_para) %>%
    transmute(key,
              model_id,
              estimate_raw = mean.effect,
              se_raw = StandardError,
              precision_raw = precision,
              estimate = mean.effect_winsor,
              se = standarderror_winsor)
}

# Function to select the adequately powered models as meta_analysis() does (ap_horizon, ap_parameter = 2.8)
select_ap_models <- function(data, out_var, ap_horizon, ap_prec_weighted) {
  h <- prepare_month(data, out_var, ap_horizon)
  est_true_effect <- if (ap_prec_weighted) weighted.mean(h$estimate, w = 1 / h$se^2) else mean(h$estimate)
  h %>%
    filter(se <= abs(est_true_effect) / 2.8) %>%
    distinct(key, model_id)
}

# Function for the intercept of a (weighted) regression of the estimates on x (SE for FAT-PET, SE^2 for PEESE), as lm()
intercept <- function(y, x, w = rep(1, length(y))) {
  ok <- is.finite(y) & is.finite(x) & is.finite(w)
  y <- y[ok]
  x <- x[ok]
  w <- w[ok]
  xm <- sum(w * x) / sum(w)
  ym <- sum(w * y) / sum(w)
  b <- sum(w * (x - xm) * (y - ym)) / sum(w * (x - xm)^2)
  ym - b * xm
}

# Function for WAAP/UAAP: UWLS (t ~ precision - 1) on the selected models, winsorized within them as meta_analysis() does
uwls_selected <- function(estimate_raw, se_raw, precision_raw) {
  if (length(estimate_raw) == 0) return(NA_real_)
  t_stat <- JWileymisc::winsorizor(estimate_raw, percentile = wins_para) / JWileymisc::winsorizor(se_raw, percentile = wins_para)
  precision <- JWileymisc::winsorizor(precision_raw, percentile = wins_para)
  ok <- is.finite(t_stat) & is.finite(precision)
  sum(t_stat[ok] * precision[ok]) / sum(precision[ok]^2)
}

# Function to apply the methods of the paper to one sample of raw estimates, standard errors and precisions
apply_methods <- function(estimate_raw, se_raw, precision_raw, waap_rows, uaap_rows) {
  # Whole sample winsorized for the simple average, FAT-PET and PEESE
  estimate <- JWileymisc::winsorizor(estimate_raw, percentile = wins_para)
  se <- JWileymisc::winsorizor(se_raw, percentile = wins_para)
  w <- 1 / se^2
  c(mean = mean(estimate, na.rm = TRUE),
    fatpet = intercept(estimate, se, w),
    fatpet_ols = intercept(estimate, se),
    peese = intercept(estimate, se^2, w),
    peese_ols = intercept(estimate, se^2),
    waap = uwls_selected(estimate_raw[waap_rows], se_raw[waap_rows], precision_raw[waap_rows]),
    uaap = uwls_selected(estimate_raw[uaap_rows], se_raw[uaap_rows], precision_raw[uaap_rows]))
}

# Function to simulate published estimates from the fitted AK model, keeping the observed SEs
# Latent model (AK_modelmu = "t"): estimate = mu + sqrt(se^2 + tau^2) * t(df), independent of se,
# as in VariationVarianceLogLikelihood(). Publication probability per bin: betap (last bin = 1).
simulate_ak <- function(se, mu, tau, df, betap) {
  n <- length(se)
  s_tilde <- sqrt(se^2 + tau^2)
  # Probability of each bin before selection, for each estimate
  cdfs <- cbind(0, sapply(ak_cutoffs, function(cc) pt((cc * se - mu) / s_tilde, df)), 1)
  cellprobas <- cdfs[, -1] - cdfs[, -ncol(cdfs)]
  # Probability of each bin after selection
  w <- sweep(cellprobas, 2, betap, "*")
  w <- w / rowSums(w)
  # Draw the bin, then the estimate from the latent distribution truncated to that bin
  bin <- pmin(1 + rowSums(runif(n) > t(apply(w, 1, cumsum))), 4)
  lo <- cdfs[cbind(1:n, bin)]
  hi <- cdfs[cbind(1:n, bin + 1)]
  mu + s_tilde * qt(lo + runif(n) * (hi - lo), df)
}

# Monte Carlo ----
results <- list()
for (o in names(outcomes)) {
  out_var <- outcomes[[o]]

  ## AK estimation (same call as in make_figures_publication_probability.R) ----
  ak <- meta_analysis(d_no_qc,
                      outvar = out_var,
                      se_option = "upper",
                      periods = months,
                      wins = wins_para,
                      prec_weighted = FALSE,
                      estimation = "AK",
                      cluster_se = TRUE,
                      cutoff_val = 1, # 68 % level as cutoff
                      AK_modelmu = "t",
                      AK_symmetric = FALSE,
                      AK_conf_level = conflevel,
                      ak_plot = "pub_prob_only"
  )

  ## Adequately powered models (selected in the data, as in the paper) ----
  waap_models <- select_ap_models(d_no_qc, out_var, waap_horizons[[o]], ap_prec_weighted = TRUE)
  uaap_models <- select_ap_models(d_no_qc, out_var, waap_horizons[[o]], ap_prec_weighted = FALSE)

  ## Simulations per month ----
  for (m in months) {
    if (is.null(ak[[as.character(m)]])) next
    d <- prepare_month(d_no_qc, out_var, m)
    waap_rows <- paste(d$key, d$model_id) %in% paste(waap_models$key, waap_models$model_id)
    uaap_rows <- paste(d$key, d$model_id) %in% paste(uaap_models$key, uaap_models$model_id)
    sim_rows <- is.finite(d$estimate) & is.finite(d$se) & d$se > 0 # Estimates used by AK, simulated below
    print(paste(o, "month", m, "- estimates without a valid estimate or SE (not simulated):", sum(!sim_rows)))

    # AK estimates: mu, tau, df and the publication probabilities of the first three bins
    est <- ak[[as.character(m)]]$tidy$estimate

    # Estimates of the methods in the data
    data_estimate <- apply_methods(d$estimate_raw, d$se_raw, d$precision_raw, waap_rows, uaap_rows)

    # Study-cluster bootstrap of the estimates in the data (winsorized in each sample; the selected WAAP/UAAP models stay fixed)
    studies <- unique(d$key)
    rows_by_study <- split(seq_len(nrow(d)), d$key)
    boot <- t(replicate(n_boot, {
      rows <- unlist(rows_by_study[as.character(sample(studies, length(studies), replace = TRUE))], use.names = FALSE)
      apply_methods(d$estimate_raw[rows], d$se_raw[rows], d$precision_raw[rows], waap_rows[rows], uaap_rows[rows])
    }))

    # Estimates of the methods in samples simulated from the AK model (each estimate keeps its winsorized SE, as in AK)
    sim <- t(replicate(n_sim, {
      estimate_sim <- simulate_ak(d$se[sim_rows], mu = est[1], tau = est[2], df = est[3], betap = c(est[4:6], 1))
      apply_methods(estimate_sim, d$se_raw[sim_rows], d$precision_raw[sim_rows], waap_rows[sim_rows], uaap_rows[sim_rows])
    }))

    results[[paste(o, m)]] <- tibble(
      outcome = o,
      month = m,
      method = names(method_labels),
      method_label = unname(method_labels),
      true_mu = est[1],
      data_estimate = unname(data_estimate[names(method_labels)]),
      data_p025 = apply(boot, 2, quantile, probs = 0.025, na.rm = TRUE)[names(method_labels)],
      data_p975 = apply(boot, 2, quantile, probs = 0.975, na.rm = TRUE)[names(method_labels)],
      mc_mean = colMeans(sim, na.rm = TRUE)[names(method_labels)],
      mc_median = apply(sim, 2, median, na.rm = TRUE)[names(method_labels)],
      mc_p025 = apply(sim, 2, quantile, probs = 0.025, na.rm = TRUE)[names(method_labels)],
      mc_p975 = apply(sim, 2, quantile, probs = 0.975, na.rm = TRUE)[names(method_labels)],
      bias = mc_mean - true_mu,
      rmse = sqrt(colMeans((sim - est[1])^2, na.rm = TRUE))[names(method_labels)],
      n_estimates = sum(sim_rows),
      n_waap = sum(waap_rows & sim_rows),
      n_uaap = sum(uaap_rows & sim_rows)
    ) %>%
      mutate(mc_median_inside_data_ci = mc_median >= data_p025 & mc_median <= data_p975)
    print(paste("Done:", o, "month", m))
  }
}
results_all <- bind_rows(results)
print(results_all %>% select(outcome, month, method, true_mu, data_estimate, mc_mean, bias), n = Inf)

# Save table as csv ----
write_csv(results_all, file.path(save_path, "ak_monte_carlo.csv"))

# Plot ----
plot_data <- results_all %>%
  mutate(method_label = factor(unname(method_labels[method]), levels = rev(unname(method_labels))), # Labels from the method codes
         month_label = factor(paste("Month", month), levels = paste("Month", months)))

# Function to plot the Monte Carlo results of one outcome (one panel per month)
# No title or caption: they go in the LaTeX caption and notes
plot_monte_carlo <- function(data) {
  lab_mc <- "Simulations from the AK model (median and 95% range)"
  lab_data <- "Estimate in the data (95% CI)"
  ggplot(data, aes(y = method_label)) +
    geom_vline(aes(xintercept = true_mu, linetype = "AK estimate (true value in the simulations)"), colour = "darkgreen") +
    geom_errorbar(aes(xmin = mc_p025, xmax = mc_p975, colour = lab_mc),
                  width = 0, linewidth = 0.8, orientation = "y", position = position_nudge(y = 0.15)) +
    geom_point(aes(x = mc_median, colour = lab_mc, shape = lab_mc), size = 2, position = position_nudge(y = 0.15)) +
    geom_errorbar(aes(xmin = data_p025, xmax = data_p975, colour = lab_data),
                  width = 0, linewidth = 0.8, orientation = "y", position = position_nudge(y = -0.15)) +
    geom_point(aes(x = data_estimate, colour = lab_data, shape = lab_data), size = 2.5, stroke = 1, position = position_nudge(y = -0.15)) +
    facet_wrap(~ month_label, ncol = 3, scales = "free_x") + # Two rows: months 3, 12, 24 and 36, 48
    scale_x_continuous(breaks = scales::breaks_pretty(n = 4), # Fewer ticks per panel
                       expand = expansion(mult = 0.1)) + # Margin so that no point touches the panel border
    scale_colour_manual(values = setNames(c("blue", "red"), c(lab_mc, lab_data)), breaks = c(lab_mc, lab_data)) +
    scale_shape_manual(values = setNames(c(16, 4), c(lab_mc, lab_data)), breaks = c(lab_mc, lab_data)) +
    scale_linetype_manual(values = "dashed") +
    labs(x = "Estimated mean effect (%)", y = NULL, colour = NULL, shape = NULL, linetype = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", # One line: simulations, data, AK estimate
          panel.spacing = unit(1.5, "lines"),
          panel.grid.minor = element_blank(), # Axes as in the paper figures (grey30)
          strip.text = element_text(size = 14, colour = "grey30"),
          axis.text = element_text(colour = "grey30"),
          axis.ticks.x = element_line(colour = "grey30"),
          axis.line.x = element_line(colour = "grey30"),
          axis.title = element_text(colour = "grey30"),
          legend.text = element_text(colour = "grey30"))
}

figure_ak_monte_carlo_output <- plot_monte_carlo(plot_data %>% filter(outcome == "output"))
figure_ak_monte_carlo_output

figure_ak_monte_carlo_pricelevel <- plot_monte_carlo(plot_data %>% filter(outcome == "pricelevel"))
figure_ak_monte_carlo_pricelevel

# Export to PDF ----
ggsave(file.path(save_path, "figure_ak_monte_carlo_output.pdf"),
       figure_ak_monte_carlo_output,
       width = 12,
       height = 7,
       device = cairo_pdf)

ggsave(file.path(save_path, "figure_ak_monte_carlo_pricelevel.pdf"),
       figure_ak_monte_carlo_pricelevel,
       width = 12,
       height = 7,
       device = cairo_pdf)
