# Linear regression diagnostics
rm(list = ls())
source(here::here("scripts", "utils.R"))

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Fit models
lin_reg <- lm(signal_out ~ conc, data = df)

n_obs <- nobs(lin_reg)
mean_lev <- length(coefficients(lin_reg)) / n_obs
thresh_lev <- 2 * mean_lev
thresh_cooks <- 4 / n_obs

df_plot <- df %>%
  mutate(
    fitted_vals = fitted(lin_reg), resids = residuals(lin_reg),
    std_resids = rstandard(lin_reg), stu_resids = rstudent(lin_reg),
    leverage = hatvalues(lin_reg), cooksd = cooks.distance(lin_reg)
  )

# Setup aesthetics
theme_diag <- theme_report_base() + theme(plot.margin = margin(t = 15, r = 15, b = 15, l = 15))
pt_color <- "grey40"; pt_size <- 1.5; pt_alpha <- 0.7; line_color <- "firebrick"
full_w <- 3.4; half_w <- 2.3; h_full <- 2.8; h_half <- 1.9

# Define helper function
save_and_show <- function(p, file_name, w, h) {
  print(p)
  ggsave(file.path(output_dir, file_name), plot = p, device = cairo_pdf, width = w, height = h)
}

# Generate fit plot
p_reg <- ggplot(df_plot, aes(x = conc, y = signal_out)) + geom_point(color = pt_color, size = pt_size, alpha = pt_alpha) + geom_abline(intercept = coef(lin_reg)[1], slope = coef(lin_reg)[2], color = "black", linewidth = 0.5) + labs(x = "Concentration", y = "Signal Intensity") + coord_cartesian(clip = "off") + theme_diag
save_and_show(p_reg, "07_linreg_fit.pdf", full_w, h_full)

# Generate residuals plot
p_resid <- ggplot(df_plot, aes(x = conc, y = resids)) + geom_hline(yintercept = 0, color = "black", linewidth = 0.5) + geom_point(color = pt_color, size = pt_size, alpha = pt_alpha) + labs(x = "Concentration", y = "Residuals") + coord_cartesian(clip = "off") + theme_diag
save_and_show(p_resid, "07_linreg_residuals.pdf", half_w, h_half)

# Generate standardized & studentized plots
plot_res <- function(y_col, y_label) {
  ggplot(df_plot, aes(x = conc, y = .data[[y_col]])) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = -3, ymax = 3, fill = line_color, alpha = 0.1) +
    geom_hline(yintercept = c(-3, 3), color = line_color, linewidth = 0.5) +
    geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +
    geom_point(color = pt_color, size = pt_size, alpha = pt_alpha) +
    annotate("text", x = Inf, y = 3, label = "+3", hjust = 1.2, vjust = -0.5, color = line_color, family = "sans", size = 3, fontface = "bold") +
    annotate("text", x = Inf, y = -3, label = "-3", hjust = 1.2, vjust = 1.5, color = line_color, family = "sans", size = 3, fontface = "bold") +
    expand_limits(y = c(-4.5, 4)) + labs(x = "Concentration", y = y_label) + coord_cartesian(clip = "off") + theme_diag
}
save_and_show(plot_res("std_resids", "Standardized Res."), "07_linreg_std_resids.pdf", half_w, h_half)
save_and_show(plot_res("stu_resids", "Studentized Res."), "07_linreg_stu_resids.pdf", half_w, h_half)

# Generate leverage plot
p_lev <- ggplot(df_plot, aes(x = conc, y = leverage)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = thresh_lev, fill = line_color, alpha = 0.1) +
  geom_hline(yintercept = c(mean_lev, thresh_lev), color = c("black", line_color), linewidth = 0.5) +
  geom_point(color = pt_color, size = pt_size, alpha = pt_alpha) +
  annotate("text", x = Inf, y = mean_lev, label = "bar(h)", parse = TRUE, hjust = 1.5, vjust = -0.5, color = "black", family = "sans", size = 3) +
  annotate("text", x = Inf, y = thresh_lev, label = "2*bar(h)", parse = TRUE, hjust = 1.3, vjust = -0.5, color = line_color, family = "sans", size = 3) +
  expand_limits(y = c(0, 0.1), x = c(0, 1050)) + labs(x = "Concentration", y = "Leverage") + coord_cartesian(clip = "off") + theme_diag
save_and_show(p_lev, "07_linreg_leverage.pdf", full_w, h_full)

# Generate Cook's distance plot
p_cooks <- ggplot(df_plot, aes(x = seq_along(cooksd), y = cooksd)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = thresh_cooks, fill = line_color, alpha = 0.1) +
  geom_hline(yintercept = thresh_cooks, color = line_color, linewidth = 0.5) +
  geom_segment(aes(xend = seq_along(cooksd), yend = 0), linewidth = 1, color = pt_color) +
  annotate("text", x = Inf, y = thresh_cooks, label = "4/n", parse = TRUE, hjust = 1.2, vjust = -0.5, color = line_color, family = "sans", size = 3) +
  labs(x = "Observation Index", y = "Cook's Distance") + coord_cartesian(clip = "off") + theme_diag
save_and_show(p_cooks, "07_linreg_cooks.pdf", full_w, h_full)

# Generate Williams plot
p_will <- ggplot(df_plot, aes(x = leverage, y = stu_resids)) +
  annotate("rect", xmin = -Inf, xmax = thresh_cooks, ymin = -3, ymax = 3, fill = line_color, alpha = 0.1) +
  geom_hline(yintercept = c(-3, 0, 3), color = c(line_color, "black", line_color), linewidth = 0.5) +
  geom_vline(xintercept = thresh_cooks, color = line_color, linewidth = 0.5) +
  geom_point(color = pt_color, size = pt_size, alpha = pt_alpha) +
  annotate("text", x = Inf, y = 3, label = "+3", hjust = 4, vjust = -0.5, color = line_color, family = "sans", size = 3, fontface = "bold") +
  annotate("text", x = Inf, y = -3, label = "-3", hjust = 5, vjust = 1.5, color = line_color, family = "sans", size = 3, fontface = "bold") +
  annotate("text", x = thresh_cooks, y = Inf, label = "2*bar(h)", parse = TRUE, hjust = 1.5, vjust = 1.5, color = line_color, family = "sans", size = 3) +
  expand_limits(y = c(-4, 4)) + labs(x = "Leverage", y = "Studentized Residuals") + coord_cartesian(clip = "off") + theme_diag
save_and_show(p_will, "07_linreg_williams.pdf", full_w, h_full)