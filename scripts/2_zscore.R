# Z-score strip plots
rm(list = ls())
source(here::here("scripts", "utils.R"))

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Calculate Z-scores
df_calc <- get_zscores(df)

all_configs <- list(
  list(column = "z_mean",   color = METHOD_COLORS["Mean/SD"],         file = "02_zscore_mean_sd.pdf"),
  list(column = "z_median", color = METHOD_COLORS["Median/MAD"],      file = "02_zscore_median_mad.pdf"),
  list(column = "z_iqr",    color = METHOD_COLORS["Median/IQR"],      file = "02_zscore_median_iqr.pdf"),
  list(column = "z_trim",   color = METHOD_COLORS["Trimmed Mean"],    file = "02_zscore_trimmed.pdf"),
  list(column = "z_wins",   color = METHOD_COLORS["Winsorized Mean"], file = "02_zscore_winsorized.pdf")
)

# Define plot function
generate_vertical_plot <- function(data, config) {
  ggplot(data, aes(x = 0, y = abs(.data[[config$column]]), color = as.character(is_outlier))) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0.1, ymax = 3, fill = config$color, alpha = 0.1) +
    geom_hline(yintercept = 3, color = config$color, linewidth = 1) +
    geom_jitter(size = 1, alpha = 0.5, width = 0.1, height = 0) +
    annotate("text", 0.35, 3, label = "3", vjust = -0.5, color = config$color, family = "sans", size = 2.8, fontface = "bold") +
    scale_color_manual(values = c("FALSE" = "grey40", "TRUE" = "red")) +
    scale_y_log10(
      limits = c(0.1, NA), oob = scales::squish, 
      breaks = 10^(-1:3), minor_breaks = rep(1:9, 5) * 10^rep(-1:3, each = 9),
      labels = as.character, expand = expansion(c(0, 0.1))
    ) +
    scale_x_continuous(limits = c(-0.5, 0.5)) +
    labs(y = "|Z-Score|") + 
    coord_cartesian(clip = "off") + 
    theme_report_base() +
    theme(
      axis.title.x = element_blank(), axis.text.x = element_blank(),
      axis.ticks.x = element_blank(), panel.grid.major.x = element_blank(),
      panel.grid.minor.y = element_line(color = "grey90", linewidth = 0.25)
    )
}

# Generate plots
for (curr_config in all_configs) {
  p <- generate_vertical_plot(df_calc, curr_config)
  print(p)
  ggsave(file.path(output_dir, curr_config$file), plot = p, device = cairo_pdf, width = 1.8, height = 2)
}