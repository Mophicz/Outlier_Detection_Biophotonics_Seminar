# MCC analysis
rm(list = ls())
source(here::here("scripts", "utils.R"))

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Calculate Z-scores
df_calc <- get_zscores(df)

plot1_configs <- list(
  list(col = "z_mean",   label = "Mean/SD",    color = METHOD_COLORS["Mean/SD"]),
  list(col = "z_median", label = "Median/MAD", color = METHOD_COLORS["Median/MAD"])
)

plot2_configs <- list(
  list(col = "z_iqr",    label = "Median/IQR",      color = METHOD_COLORS["Median/IQR"]),
  list(col = "z_trim",   label = "Trimmed Mean",    color = METHOD_COLORS["Trimmed Mean"]),
  list(col = "z_wins",   label = "Winsorized Mean", color = METHOD_COLORS["Winsorized Mean"])
)

# Calculate MCC metrics
calculate_mcc_data <- function(truth, score_raw, label) {
  score <- abs(score_raw)
  thresholds <- sort(unique(score))
  mcc_vals <- numeric(length(thresholds))
  
  for (i in seq_along(thresholds)) {
    pred <- score >= thresholds[i]
    TP <- sum(pred & truth); FP <- sum(pred & !truth); FN <- sum(!pred & truth); TN <- sum(!pred & !truth)
    denom <- as.numeric(TP + FP) * as.numeric(TP + FN) * as.numeric(TN + FP) * as.numeric(TN + FN)
    mcc_vals[i] <- if (denom > 0) (TP * TN - FP * FN) / sqrt(denom) else NA 
  }
  data.frame(threshold = thresholds, mcc = mcc_vals, Method = label) %>% drop_na()
}

# Define plot function
generate_mcc_plot <- function(config_list, output_filename) {
  method_colors <- setNames(sapply(config_list, `[[`, "color"), sapply(config_list, `[[`, "label"))
  
  all_mcc_data <- bind_rows(lapply(config_list, function(cfg) {
    calculate_mcc_data(truth = df_calc$is_outlier, score_raw = df_calc[[cfg$col]], label = cfg$label)
  }))
  
  opt_thresholds <- all_mcc_data %>% group_by(Method) %>% slice_max(mcc, n = 1, with_ties = FALSE) %>% ungroup()
  
  p <- ggplot(all_mcc_data, aes(x = threshold, y = mcc, color = Method)) +
    geom_vline(data = opt_thresholds, aes(xintercept = threshold, color = Method), linetype = "dashed", alpha = 0.6) +
    geom_path(linewidth = 1.0) +
    scale_color_manual(values = method_colors) +
    scale_x_continuous(limits = c(0, 5), expand = expansion(mult = 0.03), name = "Threshold") +
    scale_y_continuous(limits = c(-1, 1), expand = expansion(mult = 0.03), name = "MCC") +
    coord_cartesian(clip = "off") +
    theme_report_base(legend_pos = "bottom") + 
    theme(plot.margin = margin(t = 15, r = 15, b = 5, l = 5), legend.title = element_blank(), legend.key.size = unit(0.4, "cm"), legend.margin = margin(t = 0, r = 0, b = 0, l = 0))
  
  print(p)
  ggsave(file.path(output_dir, output_filename), plot = p, device = cairo_pdf, width = 3.4, height = 2.8)
}

# Generate plots
generate_mcc_plot(plot1_configs, "06_mcc_mean_median.pdf")
generate_mcc_plot(plot2_configs, "06_mcc_robust_others.pdf")