# ROC analysis
rm(list = ls())
source(here::here("scripts", "utils.R"))
library(pROC)

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Calculate Z-scores
df_calc <- get_zscores(df)

plot_configs <- list(
  list(col = "z_mean",   label = "Mean/SD",         color = METHOD_COLORS["Mean/SD"],       file = "04_roc_mean_sd.pdf"),
  list(col = "z_median", label = "Median/MAD",      color = METHOD_COLORS["Median/MAD"],    file = "04_roc_median_mad.pdf"),
  list(col = "z_iqr",    label = "Median/IQR",      color = METHOD_COLORS["Median/IQR"],    file = "04_roc_median_iqr.pdf"),
  list(col = "z_trim",   label = "Trimmed Mean",    color = METHOD_COLORS["Trimmed Mean"],  file = "04_roc_trimmed.pdf"),
  list(col = "z_wins",   label = "Winsorized Mean", color = METHOD_COLORS["Winsorized Mean"],file = "04_roc_winsorized.pdf")
)

# Define plot function
generate_single_roc <- function(response, predictor, config) {
  r <- roc(response, predictor, direction = "<", quiet = TRUE)
  plot_data <- data.frame(spec = r$specificities, sens = r$sensitivities)
  
  p <- ggplot(plot_data, aes(x = spec, y = sens)) +
    annotate("segment", x = 1, y = 0, xend = 0, yend = 1, linetype = "dashed", color = "grey60") +
    geom_path(color = config$color, linewidth = 1.2) +
    annotate("text", x = 0.3, y = 0.15, label = paste0("AUC = ", round(auc(r), 3)), size = 2.5, color = config$color, family = "sans") +
    scale_x_reverse(limits = c(1, 0), expand = expansion(mult = 0.03), name = "Specificity") +
    scale_y_continuous(limits = c(0, 1), expand = expansion(mult = 0.03), name = "Sensitivity") +
    coord_fixed(ratio = 1, clip = "off") +
    theme_report_base() + theme(plot.margin = margin(t = 15, r = 20, b = 5, l = 5))
  
  return(p)
}

# Generate plots
for (cfg in plot_configs) {
  p <- generate_single_roc(df_calc$is_outlier, df_calc[[cfg$col]], cfg)
  print(p)
  ggsave(file.path(output_dir, cfg$file), plot = p, device = cairo_pdf, width = 2.1, height = 2.1)
}

# Print statistics table
stats_table <- bind_rows(lapply(plot_configs, function(cfg) {
  r <- roc(df_calc$is_outlier, df_calc[[cfg$col]], direction = "<", quiet = TRUE)
  res <- coords(r, x = 3, input = "threshold", ret = c("specificity", "sensitivity", "accuracy"), transpose = FALSE)
  if(nrow(res) > 1) res <- res[1, ]
  data.frame(Method = cfg$label, Specificity = round(res$specificity, 4), Sensitivity = round(res$sensitivity, 4), Accuracy = round(res$accuracy, 4))
}))
print(stats_table)