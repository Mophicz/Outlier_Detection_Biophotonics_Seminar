# OLS vs Theil-Sen
rm(list = ls())
source(here::here("scripts", "utils.R"))
library(mblm)

output_dir <- setup_environment()

# Load Training Data (contaminated) and Test Data (clean validation)
train_df <- read_table(here::here("data", "df_sim_4.txt"))
test_df  <- read_table(here::here("data", "df_sim_clean_4.txt"))

# Fit models on the contaminated training data
ols_model <- lm(signal_out ~ conc, data = train_df)
ts_model  <- mblm(signal_out ~ conc, data = train_df)

# Prediction & Reference Comparison
test_df <- test_df %>%
  mutate(
    pred_ols = predict(ols_model, newdata = .),
    pred_ts  = predict(ts_model, newdata = .)
  )

# Calculate Test RMSE against the clean reference
rmse_ols <- sqrt(mean((test_df$pred_ols - test_df$signal_out)^2))
rmse_ts  <- sqrt(mean((test_df$pred_ts - test_df$signal_out)^2))

# Setup aesthetics for visualization
line_data <- data.frame(
  Method    = c("OLS", "Theil-Sen"),
  intercept = c(coef(ols_model)[1], coef(ts_model)[1]),
  slope     = c(coef(ols_model)[2], coef(ts_model)[2]),
  color     = c("firebrick", "dodgerblue4"),
  linetype  = c("solid", "solid"),
  linewidth = c(1, 1)
)

legend_order <- c("OLS", "Theil-Sen")

# Generate plot of Test Set Observations
p_val <- ggplot(test_df, aes(x = conc, y = signal_out)) +
  geom_point(color = "grey40", size = 1.5, alpha = 0.7) +
  geom_abline(
    data = line_data, 
    aes(intercept = intercept, slope = slope, color = Method, linetype = Method, linewidth = Method), 
    key_glyph = "path"
  ) + 
  scale_color_manual(values = setNames(line_data$color, line_data$Method), breaks = legend_order) +
  scale_linetype_manual(values = setNames(line_data$linetype, line_data$Method), breaks = legend_order) +
  scale_linewidth_manual(values = setNames(line_data$linewidth, line_data$Method), breaks = legend_order) +
  labs(x = "Concentration", y = "Signal Intensity") +
  coord_cartesian(ylim = c(0, 4000), clip = "off") +
  theme_report_base(legend_pos = "bottom") +
  theme(
    plot.margin = margin(t = 15, r = 15, b = 5, l = 5), 
    legend.title = element_blank(), 
    legend.key.height = unit(0.3, "cm"), 
    legend.key.width = unit(0.4, "cm"), 
    legend.spacing.x = unit(0.1, "cm"), 
    legend.box.spacing = unit(0.1, "cm"), 
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0)
  )

print(p_val)

# Output summary table
cat("\n--- RMSE Validation Summary ---\n")
print(data.frame(Model = c("OLS", "Theil-Sen"), Test_RMSE = c(rmse_ols, rmse_ts)))
cat("-------------------------------\n")

save_path <- file.path(output_dir, "08_linreg_comparison.pdf")
ggsave(save_path, plot = p_val, device = cairo_pdf, width = 3.4, height = 2.8)