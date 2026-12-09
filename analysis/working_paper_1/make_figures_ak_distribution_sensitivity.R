# Creates the sensitivity of the AK corrected effects to the assumed distribution of the true effects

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
months <- seq(3, 60, by = 3) # Selected months for AK estimation (as in the publication probability figures)
distributions <- c("t", "normal") # Distribution of the true effects: t (baseline) and normal
wins_levels <- c(0, 0.01, 0.02, 0.03, 0.04, 0.05) # Winsorization levels, as in the range of corrections (Figure 1)
ak_cutoffs <- c(-1, 0, 1) # Cutoffs implied by cutoff_val = 1 and AK_symmetric = FALSE
outcomes <- c(output = "output", pricelevel = "inflation")

# Sub-folder for figures ----
save_path <- here("analysis/working_paper_1/figures/ak_distribution")
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

# Define additional functions ----

# Function to prepare the data of one month as meta_analysis() does (for the log-likelihood)
prepare_month <- function(data, out_var, horizon_month, wins) {
  d <- data %>%
    filter(outcome %in% out_var, period.month == horizon_month) %>%
    mutate(StandardError = SE.upper, precision = precision.upper)
  d <- apply_winsorization(d, wins = wins)
  d %>%
    transmute(estimate = mean.effect_winsor,
              se = standarderror_winsor) %>%
    filter(is.finite(estimate), is.finite(se), se > 0) # Drop missing values after winsorizing
}

# Function to compute the log-likelihood of the estimated AK model with VariationVarianceLogLikelihood()
loglik_ak <- function(out_var, month, distribution, est, wins) {
  d <- prepare_month(d_no_qc, out_var, month, wins)
  Tpowers <- Tpowers_fun(d$estimate / d$se, ak_cutoffs, FALSE)
  if (distribution == "t") {
    llh <- VariationVarianceLogLikelihood(est[1], est[2], c(est[4:6], 1), ak_cutoffs, FALSE,
                                          d$estimate, d$se, Tpowers, df = est[3])$LLH
  } else {
    llh <- VariationVarianceLogLikelihood(est[1], est[2], c(est[3:5], 1), ak_cutoffs, FALSE,
                                          d$estimate, d$se, Tpowers)$LLH
  }
  -llh # VariationVarianceLogLikelihood() returns minus the log-likelihood
}

# Function to estimate AK for one outcome, month and distribution (same call as for the publication probability figures)
estimate_ak <- function(out_var, month, distribution, wins) {
  res <- tryCatch(
    meta_analysis(d_no_qc,
                  outvar = out_var,
                  se_option = "upper",
                  periods = month,
                  wins = wins,
                  prec_weighted = FALSE,
                  estimation = "AK",
                  cluster_se = TRUE,
                  cutoff_val = 1, # 68 % level as cutoff
                  AK_modelmu = distribution,
                  AK_symmetric = FALSE,
                  AK_conf_level = conflevel,
                  ak_plot = "pub_prob_only"),
    error = function(e) NULL)
  if (is.null(res) || is.null(res[[as.character(month)]])) return(NULL)
  ti <- res[[as.character(month)]]$tidy
  shift <- if (distribution == "t") 1 else 0 # The t model has one more parameter (df) before the probabilities
  tibble(mu = ti$estimate[1],
         mu_se = ti$std.error[1],
         mu_low = ti$conf.low[1],
         mu_high = ti$conf.high[1],
         tau = ti$estimate[2],
         df = if (distribution == "t") ti$estimate[3] else NA_real_,
         pub_prob_bin1 = ti$estimate[3 + shift], # z < -1, relative to z >= 1
         pub_prob_bin2 = ti$estimate[4 + shift], # -1 <= z < 0
         pub_prob_bin3 = ti$estimate[5 + shift], # 0 <= z < 1
         loglik = loglik_ak(out_var, month, distribution, ti$estimate, wins))
}

# Estimate AK with both distributions ----
results <- list()
for (o in names(outcomes)) {
  for (distribution in distributions) {
    for (w in wins_levels) {
      for (m in months) {
        r <- estimate_ak(outcomes[[o]], m, distribution, w)
        if (is.null(r)) {
          print(paste("AK failed:", o, distribution, "winsorization", w, "month", m))
          next
        }
        results[[paste(o, distribution, w, m)]] <- r %>%
          mutate(outcome = o, distribution = distribution, wins = w, month = m, .before = 1)
      }
    }
    print(paste("Done:", o, distribution))
  }
}
results_all <- bind_rows(results)

# Compare the corrected mean of both distributions ----
comparison <- results_all %>%
  select(outcome, month, wins, distribution, mu, loglik) %>%
  pivot_wider(names_from = distribution, values_from = c(mu, loglik)) %>%
  mutate(diff_normal_minus_t = mu_normal - mu_t,
         lr_stat = 2 * (loglik_t - loglik_normal), # Likelihood ratio test of the t against the normal
         lr_pvalue = pchisq(lr_stat, df = 1, lower.tail = FALSE))
print(comparison %>%
        group_by(outcome, wins) %>%
        summarise(lr_min = min(lr_stat), lr_max = max(lr_stat), max_abs_diff = max(abs(diff_normal_minus_t)), .groups = "drop"),
      n = Inf)
print(results_all %>% filter(distribution == "t") %>% group_by(outcome, wins) %>%
        summarise(df_min = min(df), df_max = max(df), .groups = "drop"), n = Inf)

# Save tables as csv ----
write_csv(results_all, file.path(save_path, "ak_distribution_sensitivity.csv"))
write_csv(comparison, file.path(save_path, "ak_distribution_comparison.csv"))

# Plot ----
plot_data <- results_all %>%
  filter(wins == wins_para) %>% # Baseline winsorization (2%)
  mutate(outcome = factor(outcome, levels = c("output", "pricelevel"), labels = c("Output", "Price level")),
         distribution = factor(distribution, levels = c("t", "normal"),
                               labels = c("t-distribution (baseline)", "Normal distribution")))

figure_ak_distribution_sensitivity <- ggplot(plot_data, aes(x = month, y = mu, colour = distribution, fill = distribution)) +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey30") +
  geom_ribbon(aes(ymin = mu_low, ymax = mu_high), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ outcome, scales = "free_y") +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20), expand = expansion(add = 1)) + # As in the paper figures
  scale_y_continuous(breaks = scales::breaks_pretty(n = 5)) +
  scale_colour_manual(values = c("blue", "darkorange")) +
  scale_fill_manual(values = c("blue", "darkorange")) +
  labs(x = "Month", y = "AK corrected effect (%)", colour = NULL, fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom",
        panel.spacing = unit(1.5, "lines"),
        panel.grid.minor = element_blank(), # Axes as in the paper figures (grey30)
        strip.text = element_text(size = 14, colour = "grey30"),
        axis.text = element_text(colour = "grey30"),
        axis.ticks.y = element_line(colour = "grey30"),
        axis.line.y = element_line(colour = "grey30"),
        axis.title = element_text(colour = "grey30"),
        legend.text = element_text(colour = "grey30"))
figure_ak_distribution_sensitivity

# Export to PDF ----
ggsave(file.path(save_path, "figure_ak_distribution_sensitivity.pdf"),
       figure_ak_distribution_sensitivity,
       width = 10,
       height = 4.5,
       device = cairo_pdf)

# Plot across winsorization levels (mean and range, as the range of corrections in Figure 1) ----
plot_data_wins <- results_all %>%
  group_by(outcome, distribution, month) %>%
  summarise(mu_mean = mean(mu),
            mu_min = min(mu),
            mu_max = max(mu),
            n_wins = n(),
            .groups = "drop") %>%
  mutate(outcome = factor(outcome, levels = c("output", "pricelevel"), labels = c("Output", "Price level")),
         distribution = factor(distribution, levels = c("t", "normal"),
                               labels = c("t-distribution (baseline)", "Normal distribution")))
print(plot_data_wins %>% filter(n_wins < length(wins_levels)), n = Inf) # Months where AK failed at some level

figure_ak_distribution_sensitivity_wins <- ggplot(plot_data_wins, aes(x = month, colour = distribution, fill = distribution)) +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey30") +
  geom_blank(data = plot_data, aes(x = month, y = mu_low), inherit.aes = FALSE) + # Same vertical scale as the figure at 2% winsorization
  geom_blank(data = plot_data, aes(x = month, y = mu_high), inherit.aes = FALSE) +
  geom_ribbon(aes(ymin = mu_min, ymax = mu_max), alpha = 0.25, colour = NA) + # Range across winsorization levels
  geom_line(aes(y = mu_mean), linewidth = 0.8) + # Mean across winsorization levels
  facet_wrap(~ outcome, scales = "free_y") +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20), expand = expansion(add = 1)) + # As in the paper figures
  scale_y_continuous(breaks = scales::breaks_pretty(n = 5)) +
  scale_colour_manual(values = c("blue", "darkorange")) +
  scale_fill_manual(values = c("blue", "darkorange")) +
  labs(x = "Month", y = "AK corrected effect (%)", colour = NULL, fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom",
        panel.spacing = unit(1.5, "lines"),
        panel.grid.minor = element_blank(), # Axes as in the paper figures (grey30)
        strip.text = element_text(size = 14, colour = "grey30"),
        axis.text = element_text(colour = "grey30"),
        axis.ticks.y = element_line(colour = "grey30"),
        axis.line.y = element_line(colour = "grey30"),
        axis.title = element_text(colour = "grey30"),
        legend.text = element_text(colour = "grey30"))
figure_ak_distribution_sensitivity_wins

ggsave(file.path(save_path, "figure_ak_distribution_sensitivity_wins.pdf"),
       figure_ak_distribution_sensitivity_wins,
       width = 10,
       height = 4.5,
       device = cairo_pdf)
