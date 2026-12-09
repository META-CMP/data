# Creates correlations between effect size and precision within the z-statistic bins of an AK model with cutoffs at 1, 1.645 and 1.96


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
cutoff_val_1645_196 <- c(1, 1.645, 1.96) # Cutoffs at the 68, 90 and 95 percent levels
ak_cutoffs <- c(-rev(cutoff_val_1645_196), 0, cutoff_val_1645_196) # -1.96, -1.645, -1, 0, 1, 1.645, 1.96, as built by meta_analysis() with AK_symmetric = FALSE
bin_sets <- list(
  eight_bins = list(cutoffs = ak_cutoffs,
                    labels = c("z < -1.96", "-1.96 <= z < -1.645", "-1.645 <= z < -1", "-1 <= z < 0",
                               "0 <= z < 1", "1 <= z < 1.645", "1.645 <= z < 1.96", "z >= 1.96")),
  paper_bins = list(cutoffs = c(-1, 0, 1), # Bins of the paper (cutoff_val = 1)
                    labels = c("z < -1", "-1 <= z < 0", "0 <= z < 1", "z >= 1"))
)
cor_methods <- c("spearman", "pearson")
n_boot <- 1000 # Study-cluster bootstrap draws for the observed correlations
n_sim <- 1000 # Simulated samples from the fitted AK model (independence benchmark)
min_obs <- 10 # Minimum number of estimates in a bin to compute a correlation
outcomes <- c(output = "output", pricelevel = "inflation")

# Sub-folder for figures ----
save_path <- here("analysis/working_paper_1/figures/ak_bin_correlations/cutoffs_1645_196")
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
              z = estimate / se) %>%
    filter(is.finite(estimate), is.finite(se), se > 0) # Drop missing values after winsorizing
}

# Function to compute the correlation between estimate and precision in each bin
# Same bins as Tpowers_fun(): [c(k-1), c(k))
bin_correlations <- function(estimate, precision, z, cutoffs, method) {
  bin <- findInterval(z, cutoffs) + 1
  sapply(seq_len(length(cutoffs) + 1), function(b) {
    sel <- bin == b
    if (sum(sel) < min_obs) return(NA_real_)
    suppressWarnings(cor(estimate[sel], precision[sel], method = method))
  })
}

# Function to compute all correlations of one sample (both methods, both sets of bins) as one vector
all_correlations <- function(estimate, precision, z) {
  unlist(lapply(cor_methods, function(method) {
    lapply(bin_sets, function(bs) bin_correlations(estimate, precision, z, bs$cutoffs, method))
  }))
}

# Rows of the vector returned by all_correlations()
cor_index <- bind_rows(lapply(cor_methods, function(method) {
  bind_rows(lapply(names(bin_sets), function(b) {
    tibble(method = method,
           bins = b,
           bin = seq_along(bin_sets[[b]]$labels),
           bin_label = bin_sets[[b]]$labels)
  }))
}))

# Function to count estimates and studies in each bin, in the same order as all_correlations()
bin_counts <- function(d) {
  bind_rows(lapply(cor_methods, function(method) {
    bind_rows(lapply(bin_sets, function(bs) {
      bin <- findInterval(d$z, bs$cutoffs) + 1
      nb <- length(bs$cutoffs) + 1
      tibble(n_estimates = tabulate(bin, nbins = nb),
             n_studies = sapply(1:nb, function(b) n_distinct(d$key[bin == b])))
    }))
  }))
}

# Function for the study-cluster bootstrap of the observed correlations
boot_correlations <- function(d) {
  studies <- unique(d$key)
  rows_by_study <- split(seq_len(nrow(d)), d$key)
  t(replicate(n_boot, {
    draw <- sample(studies, length(studies), replace = TRUE)
    rows <- unlist(rows_by_study[as.character(draw)], use.names = FALSE)
    all_correlations(d$estimate[rows], d$precision[rows], d$z[rows])
  }))
}

# Function to simulate published estimates from the fitted AK model, keeping the observed SEs
# Latent model (AK_modelmu = "t"): estimate = mu + sqrt(se^2 + tau^2) * t(df), independent of se,
# as in VariationVarianceLogLikelihood(). Publication probability per bin: betap (last bin = 1).
simulate_ak <- function(se, mu, tau, df, betap) {
  n <- length(se)
  nb <- length(betap)
  s_tilde <- sqrt(se^2 + tau^2)
  # Probability of each bin before selection, for each estimate
  cdfs <- cbind(0, sapply(ak_cutoffs, function(cc) pt((cc * se - mu) / s_tilde, df)), 1)
  cellprobas <- cdfs[, -1] - cdfs[, -ncol(cdfs)]
  # Probability of each bin after selection
  w <- sweep(cellprobas, 2, betap, "*")
  w <- w / rowSums(w)
  # Draw the bin, then the estimate from the latent distribution truncated to that bin
  bin <- pmin(1 + rowSums(runif(n) > t(apply(w, 1, cumsum))), nb)
  lo <- cdfs[cbind(1:n, bin)]
  hi <- cdfs[cbind(1:n, bin + 1)]
  estimate <- mu + s_tilde * qt(lo + runif(n) * (hi - lo), df)
  list(estimate = estimate, bin = bin)
}

# Compute correlations ----
results <- list()
ak_estimates <- list()
for (o in names(outcomes)) {
  out_var <- outcomes[[o]]

  for (m in months) {
    ## AK estimation (call of make_figures_publication_probability.R with cutoffs at 1, 1.645 and 1.96) ----
    ak <- tryCatch(
      meta_analysis(d_no_qc,
                    outvar = out_var,
                    se_option = "upper",
                    periods = m,
                    wins = wins_para,
                    prec_weighted = FALSE,
                    estimation = "AK",
                    cluster_se = TRUE,
                    cutoff_val = cutoff_val_1645_196, # 68 %, 90 % and 95 % levels as cutoffs
                    AK_modelmu = "t",
                    AK_symmetric = FALSE,
                    AK_conf_level = conflevel,
                    ak_plot = "pub_prob_only"
      ),
      error = function(e) {
        print(paste("AK failed:", o, "month", m, "-", conditionMessage(e)))
        NULL
      }
    )
    if (is.null(ak[[as.character(m)]])) next

    # AK estimates: mu, tau, df and the publication probabilities of the first seven bins
    est <- ak[[as.character(m)]]$tidy$estimate
    if (any(!is.finite(est))) {
      print(paste("AK estimates not finite:", o, "month", m))
      next
    }
    betap <- c(est[4:10], 1)
    ak_estimates[[paste(o, m)]] <- tibble(
      outcome = o,
      month = m,
      parameter = c("mu", "tau", "df", paste("pub. prob.", bin_sets$eight_bins$labels[1:7])),
      estimate = est,
      std.error = ak[[as.character(m)]]$tidy$std.error
    )

    ## Observed and benchmark correlations ----
    d <- prepare_month(d_no_qc, out_var, m)

    # Observed correlations and study-cluster bootstrap
    cor_obs <- all_correlations(d$estimate, d$precision, d$z)
    boot <- boot_correlations(d)

    # Correlations implied by the AK model under independence
    sim <- t(replicate(n_sim, {
      s <- simulate_ak(d$se, mu = est[1], tau = est[2], df = est[3], betap = betap)
      ok <- is.finite(s$estimate)
      # Winsorize the simulated estimates as the data and recompute the bins
      estimate_sim <- JWileymisc::winsorizor(s$estimate[ok], percentile = wins_para)
      all_correlations(estimate_sim, 1 / d$se[ok], estimate_sim / d$se[ok])
    }))

    results[[paste(o, m)]] <- cor_index %>%
      bind_cols(bin_counts(d)) %>%
      mutate(
        outcome = o,
        month = m,
        cor_obs = cor_obs,
        cor_obs_low90 = apply(boot, 2, quantile, probs = 0.05, na.rm = TRUE),
        cor_obs_high90 = apply(boot, 2, quantile, probs = 0.95, na.rm = TRUE),
        cor_obs_low95 = apply(boot, 2, quantile, probs = 0.025, na.rm = TRUE),
        cor_obs_high95 = apply(boot, 2, quantile, probs = 0.975, na.rm = TRUE),
        cor_ak = colMeans(sim, na.rm = TRUE),
        cor_ak_low90 = apply(sim, 2, quantile, probs = 0.05, na.rm = TRUE),
        cor_ak_high90 = apply(sim, 2, quantile, probs = 0.95, na.rm = TRUE),
        cor_ak_low95 = apply(sim, 2, quantile, probs = 0.025, na.rm = TRUE),
        cor_ak_high95 = apply(sim, 2, quantile, probs = 0.975, na.rm = TRUE),
        ak_inside_obs_ci90 = cor_ak >= cor_obs_low90 & cor_ak <= cor_obs_high90,
        ak_inside_obs_ci95 = cor_ak >= cor_obs_low95 & cor_ak <= cor_obs_high95
      ) %>%
      relocate(outcome, month)
    print(paste("Done:", o, "month", m))
  }
}
results_all <- bind_rows(results)
ak_estimates_all <- bind_rows(ak_estimates)
print(ak_estimates_all, n = Inf)

# Summary by horizon ----
results_summary <- results_all %>%
  filter(!is.na(cor_obs)) %>%
  mutate(horizon = case_when(month <= smr ~ "short run",
                             month <= mlr ~ "medium run",
                             TRUE ~ "long run"),
         horizon = factor(horizon, levels = c("short run", "medium run", "long run"))) %>%
  group_by(outcome, method, bins, horizon, bin, bin_label) %>%
  summarise(months = n(),
            mean_n_estimates = mean(n_estimates),
            median_cor_obs = median(cor_obs),
            median_cor_ak = median(cor_ak),
            months_ak_inside_obs_ci90 = sum(ak_inside_obs_ci90, na.rm = TRUE),
            months_ak_inside_obs_ci95 = sum(ak_inside_obs_ci95, na.rm = TRUE),
            .groups = "drop")
print(results_summary, n = Inf)

# Comparison with the paper's version (AK with cutoffs at -1, 0 and 1) ----
paper_path <- here("analysis/working_paper_1/figures/ak_bin_correlations")
paper_version <- bind_rows(
  read_csv(file.path(paper_path, "ak_bin_spearman_corr.csv"), show_col_types = FALSE) %>%
    mutate(method = "spearman"),
  read_csv(file.path(paper_path, "ak_bin_pearson_corr.csv"), show_col_types = FALSE) %>%
    mutate(method = "pearson")
) %>%
  select(outcome, month, method, bin, cor_ak_paper_model = cor_ak)

comparison <- results_all %>%
  filter(bins == "paper_bins") %>%
  left_join(paper_version, by = c("outcome", "month", "method", "bin")) %>%
  transmute(outcome, method, month, bin_label, n_estimates,
            cor_obs,
            cor_ak_paper_model,
            cor_ak_cutoffs_1645_196 = cor_ak,
            gap_paper_model = cor_obs - cor_ak_paper_model,
            gap_cutoffs_1645_196 = cor_obs - cor_ak_cutoffs_1645_196)
print(comparison, n = Inf)

# Save tables as csv ----
write_csv(results_all, file.path(save_path, "ak_bin_corr_cutoffs_1645_196.csv"))
write_csv(results_summary, file.path(save_path, "ak_bin_corr_cutoffs_1645_196_summary.csv"))
write_csv(comparison, file.path(save_path, "ak_bin_corr_cutoffs_1645_196_vs_paper.csv"))
write_csv(ak_estimates_all, file.path(save_path, "ak_estimates_cutoffs_1645_196.csv"))

# Plot ----
plot_data <- results_all %>%
  filter(month %in% plot_months, bins == "eight_bins") %>%
  mutate(bin_label = factor(bin_label, levels = bin_sets$eight_bins$labels))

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
    facet_wrap(~ bin_label, ncol = 4, scales = "free_y") +
    scale_x_continuous(breaks = plot_months) +
    labs(x = "Month",
         y = "Correlation between estimate and precision") +
    theme_minimal() +
    theme(panel.spacing = unit(1.5, "lines"))
}

# Export to PDF ----
for (cm in cor_methods) {
  for (o in names(outcomes)) {
    figure_ak_bin_corr_cutoffs_1645_196 <- plot_bin_correlations(plot_data %>% filter(method == cm, outcome == o))
    print(figure_ak_bin_corr_cutoffs_1645_196)
    ggsave(file.path(save_path, paste0("figure_ak_bin_", cm, "_corr_cutoffs_1645_196_", o, ".pdf")),
           figure_ak_bin_corr_cutoffs_1645_196,
           width = 14,
           height = 7,
           device = cairo_pdf)
  }
}
