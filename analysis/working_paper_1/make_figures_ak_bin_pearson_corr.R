# Creates correlations between effect size and precision within the z-statistic bins of the AK test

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
plot_months <- months # Months shown in the figure
ak_cutoffs <- c(-1, 0, 1) # Cutoffs implied by cutoff_val = 1 and AK_symmetric = FALSE
bin_labels <- c("z < -1", "-1 <= z < 0", "0 <= z < 1", "z >= 1")
cor_method <- "pearson" # Linear correlation (Spearman: make_figures_ak_bin_spearman_corr.R)
n_boot <- 1000 # Study-cluster bootstrap draws for the observed correlations
n_sim <- 1000 # Simulated samples from the fitted AK model (independence benchmark)
min_obs <- 10 # Minimum number of estimates in a bin to compute a correlation
outcomes <- c(output = "output", pricelevel = "inflation")

# Sub-folder for figures ----
save_path <- here("analysis/working_paper_1/figures/ak_bin_correlations")
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

# Define additional functions ----

# Function to prepare the data of one month as meta_analysis() does for AK
prepare_month <- function(data, out_var, horizon_month) {
  d <- data %>%
    filter(outcome %in% out_var, period.month == horizon_month) %>%
    mutate(StandardError = SE.upper, precision = precision.upper)
  d <- apply_winsorization(d, wins = wins_para)
  d %>%
    transmute(key,
              estimate = mean.effect_winsor,
              se = standarderror_winsor,
              precision = 1 / standarderror_winsor,
              z = estimate / se,
              bin = findInterval(z, ak_cutoffs) + 1) %>% # Same bins as Tpowers_fun(): [c(k-1), c(k))
    filter(is.finite(estimate), is.finite(se), se > 0) # Drop missing values after winsorizing
}

# Function to compute the correlation between estimate and precision in each bin
bin_correlations <- function(estimate, precision, bin) {
  sapply(1:4, function(b) {
    sel <- bin == b
    if (sum(sel) < min_obs) return(NA_real_)
    suppressWarnings(cor(estimate[sel], precision[sel], method = cor_method))
  })
}

# Function for the study-cluster bootstrap of the observed correlations
boot_correlations <- function(d) {
  studies <- unique(d$key)
  rows_by_study <- split(seq_len(nrow(d)), d$key)
  t(replicate(n_boot, {
    draw <- sample(studies, length(studies), replace = TRUE)
    rows <- unlist(rows_by_study[as.character(draw)], use.names = FALSE)
    bin_correlations(d$estimate[rows], d$precision[rows], d$bin[rows])
  }))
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
  estimate <- mu + s_tilde * qt(lo + runif(n) * (hi - lo), df)
  list(estimate = estimate, bin = bin)
}

# Compute correlations ----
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

  ## Observed and benchmark correlations per month ----
  for (m in months) {
    if (is.null(ak[[as.character(m)]])) next
    d <- prepare_month(d_no_qc, out_var, m)

    # AK estimates: mu, tau, df and the publication probabilities of the first three bins
    est <- ak[[as.character(m)]]$tidy$estimate
    betap <- c(est[4:6], 1)

    # Observed correlations and study-cluster bootstrap
    cor_obs <- bin_correlations(d$estimate, d$precision, d$bin)
    boot <- boot_correlations(d)

    # Correlations implied by the AK model under independence
    sim <- t(replicate(n_sim, {
      s <- simulate_ak(d$se, mu = est[1], tau = est[2], df = est[3], betap = betap)
      ok <- is.finite(s$estimate)
      # Winsorize the simulated estimates as the data (Pearson is sensitive to the tails) and recompute the bins
      estimate_sim <- JWileymisc::winsorizor(s$estimate[ok], percentile = wins_para)
      bin_sim <- findInterval(estimate_sim / d$se[ok], ak_cutoffs) + 1
      bin_correlations(estimate_sim, 1 / d$se[ok], bin_sim)
    }))

    results[[paste(o, m)]] <- tibble(
      outcome = o,
      month = m,
      bin = 1:4,
      bin_label = bin_labels,
      n_estimates = tabulate(d$bin, nbins = 4),
      n_studies = sapply(1:4, function(b) n_distinct(d$key[d$bin == b])),
      cor_obs = cor_obs,
      cor_obs_low90 = apply(boot, 2, quantile, probs = 0.05, na.rm = TRUE),
      cor_obs_high90 = apply(boot, 2, quantile, probs = 0.95, na.rm = TRUE),
      cor_obs_low95 = apply(boot, 2, quantile, probs = 0.025, na.rm = TRUE),
      cor_obs_high95 = apply(boot, 2, quantile, probs = 0.975, na.rm = TRUE),
      cor_ak = colMeans(sim, na.rm = TRUE),
      cor_ak_low90 = apply(sim, 2, quantile, probs = 0.05, na.rm = TRUE),
      cor_ak_high90 = apply(sim, 2, quantile, probs = 0.95, na.rm = TRUE),
      cor_ak_low95 = apply(sim, 2, quantile, probs = 0.025, na.rm = TRUE),
      cor_ak_high95 = apply(sim, 2, quantile, probs = 0.975, na.rm = TRUE)
    ) %>%
      mutate(ak_inside_obs_ci90 = cor_ak >= cor_obs_low90 & cor_ak <= cor_obs_high90,
             ak_inside_obs_ci95 = cor_ak >= cor_obs_low95 & cor_ak <= cor_obs_high95)
    print(paste("Done:", o, "month", m))
  }
}
results_all <- bind_rows(results)

# Summary by horizon ----
results_summary <- results_all %>%
  filter(!is.na(cor_obs)) %>%
  mutate(horizon = case_when(month <= smr ~ "short run",
                             month <= mlr ~ "medium run",
                             TRUE ~ "long run"),
         horizon = factor(horizon, levels = c("short run", "medium run", "long run"))) %>%
  group_by(outcome, horizon, bin, bin_label) %>%
  summarise(months = n(),
            mean_n_estimates = mean(n_estimates),
            median_cor_obs = median(cor_obs),
            median_cor_ak = median(cor_ak),
            months_ak_inside_obs_ci90 = sum(ak_inside_obs_ci90, na.rm = TRUE),
            months_ak_inside_obs_ci95 = sum(ak_inside_obs_ci95, na.rm = TRUE),
            .groups = "drop")
print(results_summary, n = Inf)

# Save tables as csv ----
write_csv(results_all, file.path(save_path, "ak_bin_pearson_corr.csv"))
write_csv(results_summary, file.path(save_path, "ak_bin_pearson_corr_summary.csv"))

# Plot ----
plot_data <- results_all %>%
  filter(month %in% plot_months) %>%
  mutate(bin_label = factor(bin_label, levels = bin_labels))

# Function to plot the correlations of one outcome (one panel per bin, own y-axis per panel)
# No title or caption: they go in the LaTeX caption and notes
plot_bin_correlations <- function(data) {
  ggplot(data, aes(x = month)) +
    geom_ribbon(aes(ymin = cor_ak_low95, ymax = cor_ak_high95), fill = "grey90") +
    geom_ribbon(aes(ymin = cor_ak_low90, ymax = cor_ak_high90), fill = "grey75") +
    geom_line(aes(y = cor_ak), linetype = "dashed", colour = "black") +
    geom_errorbar(aes(ymin = cor_obs_low95, ymax = cor_obs_high95), width = 0, colour = "blue", linewidth = 0.3) +
    geom_errorbar(aes(ymin = cor_obs_low90, ymax = cor_obs_high90), width = 0, colour = "blue", linewidth = 1) +
    geom_point(aes(y = cor_obs), colour = "blue", size = 2) +
    facet_wrap(~ bin_label, ncol = 2, scales = "free_y") +
    scale_x_continuous(breaks = plot_months) +
    labs(x = "Month",
         y = "Correlation between estimate and precision") +
    theme_minimal() +
    theme(panel.spacing = unit(1.5, "lines"))
}

figure_ak_bin_pearson_corr_output <- plot_bin_correlations(plot_data %>% filter(outcome == "output"))
figure_ak_bin_pearson_corr_output

figure_ak_bin_pearson_corr_pricelevel <- plot_bin_correlations(plot_data %>% filter(outcome == "pricelevel"))
figure_ak_bin_pearson_corr_pricelevel

# Export to PDF ----
ggsave(file.path(save_path, "figure_ak_bin_pearson_corr_output.pdf"),
       figure_ak_bin_pearson_corr_output,
       width = 10,
       height = 7,
       device = cairo_pdf)

ggsave(file.path(save_path, "figure_ak_bin_pearson_corr_pricelevel.pdf"),
       figure_ak_bin_pearson_corr_pricelevel,
       width = 10,
       height = 7,
       device = cairo_pdf)