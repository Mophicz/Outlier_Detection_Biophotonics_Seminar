# Statistical comparison plots
rm(list = ls())
source(here::here("scripts", "utils.R"))

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Filter data
current_conc <- unique(df$conc)[1]
df_subset <- df %>% filter(conc == current_conc)

plot_data <- data.frame(
  X_Dummy = 0, Signal = df_subset$signal_out,
  IsOutlier = factor(df_subset$is_outlier, levels = c(FALSE, TRUE)) 
)

# Calculate limits
signal <- plot_data$Signal
trim_prop <- 0.1
q_limits <- quantile(signal, probs = c(trim_prop, 1 - trim_prop), na.rm = TRUE)
trim_dat <- signal[signal >= q_limits[1] & signal <= q_limits[2]]
wins_dat <- pmax(pmin(signal, q_limits[2]), q_limits[1])

# Define stats
all_stats <- list(
  list(center = mean(signal, na.rm=TRUE), spread = sd(signal, na.rm=TRUE), color = METHOD_COLORS["Mean/SD"], label_sym = "SD", file = "01_mean_sd.pdf"),
  list(center = median(signal, na.rm=TRUE), spread = mad(signal, na.rm=TRUE), color = METHOD_COLORS["Median/MAD"], label_sym = "MAD", file = "01_median_mad.pdf"),
  list(center = median(signal, na.rm=TRUE), spread = IQR(signal, na.rm=TRUE)/1.349, color = METHOD_COLORS["Median/IQR"], label_sym = "IQR", file = "01_median_iqr.pdf"),
  list(center = mean(signal, trim=trim_prop, na.rm=TRUE), spread = sd(trim_dat, na.rm=TRUE), color = METHOD_COLORS["Trimmed Mean"], label_sym = "SD", file = "01_trimmed_mean.pdf"),
  list(center = mean(wins_dat, na.rm=TRUE), spread = sd(wins_dat, na.rm=TRUE), color = METHOD_COLORS["Winsorized Mean"], label_sym = "SD", file = "01_winsorized_mean.pdf")
)

all_y_mins <- sapply(all_stats, function(s) s$center - s$spread)
all_y_maxs <- sapply(all_stats, function(s) s$center + s$spread)
global_y_limits <- c(min(c(signal, all_y_mins), na.rm=TRUE), max(c(signal, all_y_maxs), na.rm=TRUE))

# Define plot function
generate_plot <- function(data, stats_obj, y_limits) {
  y_min <- stats_obj$center - stats_obj$spread
  y_max <- stats_obj$center + stats_obj$spread
  
  p <- ggplot(data, aes(x = X_Dummy, y = Signal)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = y_min, ymax = y_max, fill = stats_obj$color, alpha = 0.1) +
    geom_hline(yintercept = stats_obj$center, color = stats_obj$color, linewidth = 1) +
    geom_point(aes(color = IsOutlier), alpha = 0.5, size = 1, position = position_jitter(width = 0.1, height = 0, seed = 42)) +
    annotate("text", x = 0.35, y = y_max, label = paste("'+1' ~", stats_obj$label_sym), parse = TRUE, family = "Arial", vjust = -0.6, color = stats_obj$color, size = 2.8, fontface = "bold") +
    annotate("text", x = 0.35, y = y_min, label = paste("'-1' ~", stats_obj$label_sym), parse = TRUE, family = "Arial", vjust = 1.6, color = stats_obj$color, size = 2.8, fontface = "bold") +
    scale_color_manual(values = c("FALSE" = "grey40", "TRUE" = "red")) +
    scale_x_continuous(limits = c(-0.5, 0.5)) +
    scale_y_continuous(limits = y_limits, expand = expansion(mult = 0.15)) +
    labs(y = "Signal Intensity") + coord_cartesian(clip = "off") +
    theme_report_base() +
    theme(axis.title.x = element_blank(), axis.text.x = element_blank(), axis.ticks.x = element_blank(), panel.grid.major.x = element_blank())
  
  return(p)
}

# Generate plots
for (curr_metric in all_stats) {
  p <- generate_plot(plot_data, curr_metric, global_y_limits)
  print(p)
  ggsave(file.path(output_dir, curr_metric$file), plot = p, device = cairo_pdf, width = 1.8, height = 2)
}