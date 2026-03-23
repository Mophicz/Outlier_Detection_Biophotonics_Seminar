# PR analysis
rm(list = ls())
source(here::here("scripts", "utils.R"))
library(PRROC)

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Calculate Z-scores
df_calc <- get_zscores(df)

plot_configs <- list(
  list(col = "z_mean",   label = "Mean/SD",         color = METHOD_COLORS["Mean/SD"],       file = "05_pr_mean_sd.pdf"),
  list(col = "z_median", label = "Median/MAD",      color = METHOD_COLORS["Median/MAD"],    file = "05_pr_median_mad.pdf"),
  list(col = "z_iqr",    label = "Median/IQR",      color = METHOD_COLORS["Median/IQR"],    file = "05_pr_median_iqr.pdf"),
  list(col = "z_trim",   label = "Trimmed Mean",    color = METHOD_COLORS["Trimmed Mean"],  file = "05_pr_trimmed.pdf"),
  list(col = "z_wins",   label = "Winsorized Mean", color = METHOD_COLORS["Winsorized Mean"],file = "05_pr_winsorized.pdf")
)

# Define plot function
generate_single_pr <- function(response, predictor, config) {
  pr <- pr.curve(scores.class0 = predictor[response == TRUE], scores.class1 = predictor[response == FALSE], curve = TRUE)
  plot_data <- data.frame(recall = pr$curve[, 1], precision = pr$curve[, 2])
  
  p <- ggplot(plot_data, aes(x = recall, y = precision)) +
    geom_hline(yintercept = mean(response == TRUE), linetype = "dashed", color = "grey60") +
    geom_path(color = config$color, linewidth = 1.2) +
    annotate("text", x = 0.5, y = 0.15, label = paste0("AUPRC = ", round(pr$auc.integral, 3)), size = 2.5, color = config$color, family = "sans") +
    scale_x_continuous(limits = c(0, 1), expand = expansion(mult = 0.03), name = "Recall") +
    scale_y_continuous(limits = c(0, 1), expand = expansion(mult = 0.03), name = "Precision") +
    coord_fixed(ratio = 1, clip = "off") +
    theme_report_base() + theme(plot.margin = margin(t = 15, r = 20, b = 5, l = 5))
  
  return(p)
}

# Generate plots
for (cfg in plot_configs) {
  p <- generate_single_pr(df_calc$is_outlier, df_calc[[cfg$col]], cfg)
  print(p)
  ggsave(file.path(output_dir, cfg$file), plot = p, device = cairo_pdf, width = 2.1, height = 2.1)
}