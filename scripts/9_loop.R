# Iterative outlier cleaning
rm(list = ls())
source(here::here("scripts", "utils.R"))
library(mblm)

# Setup
output_dir <- setup_environment()
max_iters <- 12
threshold <- 2
data_filename <- "df_sim_4.txt" 
base_name_clean <- sub("_iter_[0-9]+$", "", tools::file_path_sans_ext(data_filename))
df_original <- read_table(here("data", data_filename))

# Define theme
theme_loop <- theme_report_base(legend_pos = "bottom") + 
  theme(plot.title = element_text(size = 10, face = "bold", hjust = 0.5), plot.margin = margin(t = 15, r = 15, b = 15, l = 15))

# Define loop function
run_cleaning_loop <- function(df, method, max_iters, threshold, base_name) {
  metrics <- data.frame(iteration = integer(), removed_true_outliers = integer(), removed_valid_data = integer(), remaining_outliers = integer())
  line_color <- ifelse(method == "OLS", "firebrick", "dodgerblue4")
  cum_tp <- 0; cum_fp <- 0; total_real_outliers <- sum(df$is_outlier == TRUE)
  
  for (i in 1:max_iters) {
    message(sprintf("--- %s: Iteration %d ---", method, i))
    
    if (method == "OLS") {
      mod <- lm(signal_out ~ conc, data = df)
      std_resids <- rstandard(mod)
    } else {
      mod <- mblm(signal_out ~ conc, data = df)
      res <- residuals(mod)
      std_resids <- res / mad(res) 
    }
    
    p_fit <- ggplot(df, aes(x = conc, y = signal_out)) + geom_point(color = "grey40", size = 1.5, alpha = 0.7) + geom_abline(intercept = coef(mod)[1], slope = coef(mod)[2], color = line_color, linewidth = 1) + labs(title = sprintf("%s Outlier Removal (Iter %d) - Fit", method, i), x = "Concentration", y = "Signal Intensity") + theme_loop
    p_res <- ggplot(df, aes(x = conc, y = std_resids)) + annotate("rect", xmin = -Inf, xmax = Inf, ymin = -threshold, ymax = threshold, fill = line_color, alpha = 0.1) + geom_hline(yintercept = c(-threshold, threshold), color = line_color, linewidth = 0.5) + geom_hline(yintercept = 0, color = "black", linewidth = 0.5) + geom_point(color = "grey40", size = 1.5, alpha = 0.7) + annotate("text", x = Inf, y = threshold, label = paste0("+", threshold), hjust = 1.2, vjust = -0.5, color = line_color, family = "sans", size = 3, fontface = "bold") + annotate("text", x = Inf, y = -threshold, label = paste0("-", threshold), hjust = 1.2, vjust = 1.5, color = line_color, family = "sans", size = 3, fontface = "bold") + expand_limits(y = c(-threshold - 1.5, threshold + 1.5)) + labs(title = sprintf("%s Outlier Removal (Iter %d) - Std. Residuals", method, i), x = "Concentration", y = "Std. Residuals") + theme_loop
    
    print(p_fit)
    print(p_res)
    
    is_calculated_outlier <- abs(std_resids) > threshold
    if(sum(is_calculated_outlier) == 0) { 
      message("Convergence reached.\n")
      break 
    }
    
    removed_data <- df[is_calculated_outlier, ]
    tp <- sum(removed_data$is_outlier == TRUE); fp <- sum(removed_data$is_outlier == FALSE); fn <- sum(df$is_outlier == TRUE) - tp
    
    cum_tp <- cum_tp + tp; cum_fp <- cum_fp + fp
    metrics <- rbind(metrics, data.frame(iteration = i, removed_true_outliers = tp, removed_valid_data = fp, remaining_outliers = fn))
    
    df <- df[!is_calculated_outlier, ]
    write_delim(df, here("data", paste0(base_name, "_", method, "_iter_", i, ".txt")))
  }
  metrics$Method <- method
  return(metrics)
}

# Run analysis
all_metrics <- bind_rows(
  run_cleaning_loop(df_original, "OLS", max_iters, threshold, base_name_clean),
  run_cleaning_loop(df_original, "Theil-Sen", max_iters, threshold, base_name_clean)
)

# Combine metrics
metrics_long <- all_metrics %>%
  pivot_longer(cols = c(removed_true_outliers, removed_valid_data), names_to = "Category", values_to = "Count") %>%
  mutate(Category = recode(Category, "removed_true_outliers" = "True Outlier", "removed_valid_data" = "Valid Data"), Method = factor(Method, levels = c("OLS", "Theil-Sen")))

# Generate summary plot
p_summary <- ggplot(metrics_long, aes(x = factor(iteration), y = Count, fill = Category)) +
  geom_col(color = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("True Outlier" = "forestgreen", "Valid Data" = "firebrick")) +
  facet_wrap(~ Method, ncol = 2) + labs(x = "Iteration", y = "Points Removed") + coord_cartesian(clip = "off") +
  theme_report_base(legend_pos = "bottom") + 
  theme(
    legend.title = element_blank(), 
    plot.margin = margin(t = 15, r = 15, b = 30, l = 15),
    legend.key.size = unit(0.3, "cm") # Shrunk the legend symbols for small PDF
  )

print(p_summary)
ggsave(file.path(output_dir, "09_iterative_cleaning_summary.pdf"), plot = p_summary, device = cairo_pdf, width = 3.4, height = 2.8)