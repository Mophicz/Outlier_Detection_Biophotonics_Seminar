# Confusion matrix analysis
rm(list = ls())
source(here::here("scripts", "utils.R"))

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Calculate predictions
threshold <- 3
df_calc <- get_zscores(df) %>%
  mutate(
    pred_mean   = abs(z_mean) > threshold,
    pred_median = abs(z_median) > threshold,
    pred_iqr    = abs(z_iqr) > threshold,
    pred_trim   = abs(z_trim) > threshold,
    pred_wins   = abs(z_wins) > threshold
  )

plot_configs <- list(
  list(col = "pred_mean",   color = METHOD_COLORS["Mean/SD"],         file = "03_conf_mean_sd.pdf"),
  list(col = "pred_median", color = METHOD_COLORS["Median/MAD"],      file = "03_conf_median_mad.pdf"),
  list(col = "pred_iqr",    color = METHOD_COLORS["Median/IQR"],      file = "03_conf_median_iqr.pdf"),
  list(col = "pred_trim",   color = METHOD_COLORS["Trimmed Mean"],    file = "03_conf_trimmed.pdf"),
  list(col = "pred_wins",   color = METHOD_COLORS["Winsorized Mean"], file = "03_conf_winsorized.pdf")
)

# Define plot function
generate_conf_matrix <- function(data, truth_col, pred_col, config) {
  lbls <- c("Normal", "Outlier")
  truth_fct <- factor(as.logical(data[[truth_col]]), levels = c(FALSE, TRUE), labels = lbls)
  pred_fct  <- factor(as.logical(data[[pred_col]]), levels = c(FALSE, TRUE), labels = lbls)
  
  cm_data <- data.frame(Truth = truth_fct, Prediction = pred_fct) %>%
    group_by(Truth, Prediction) %>% summarise(Count = n(), .groups = "drop") %>%
    right_join(expand.grid(Truth = lbls, Prediction = lbls), by = c("Truth", "Prediction")) %>%
    replace_na(list(Count = 0)) %>%
    mutate(
      Label = case_when(Truth == "Outlier" & Prediction == "Outlier" ~ "TP", Truth == "Normal" & Prediction == "Outlier" ~ "FP", Truth == "Normal" & Prediction == "Normal" ~ "TN", Truth == "Outlier" & Prediction == "Normal" ~ "FN"),
      DispText = paste0(Label, "\n", Count),
      TextCol = ifelse(Count < max(Count) * 0.4, "black", "white")
    )
  
  p <- ggplot(cm_data, aes(x = Truth, y = Prediction, fill = Count)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = DispText, color = TextCol), size = 2.8, fontface = "bold", family = "sans") +
    scale_fill_gradient(low = "grey95", high = config$color) + scale_color_identity() + 
    labs(x = "Ground Truth", y = "Predicted Class") +
    scale_x_discrete(expand = c(0, 0)) + scale_y_discrete(expand = c(0, 0)) +
    coord_fixed(ratio = 1, clip = "off") + 
    theme_report_base() + theme(panel.border = element_blank(), panel.grid = element_blank())
  
  return(p)
}

# Generate matrices
for (cfg in plot_configs) {
  p <- generate_conf_matrix(df_calc, "is_outlier", cfg$col, cfg)
  print(p)
  ggsave(file.path(output_dir, cfg$file), plot = p, device = cairo_pdf, width = 2, height = 2)
}