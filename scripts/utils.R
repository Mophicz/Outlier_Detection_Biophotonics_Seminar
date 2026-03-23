# Utilities

# Load libraries
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(here)
  library(readr)
  library(tidyr)
})

# Setup environment
setup_environment <- function() {
  output_dir <- "figures"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  return(output_dir)
}

# Define plot colors
METHOD_COLORS <- c(
  "Mean/SD"         = "firebrick",
  "Median/MAD"      = "dodgerblue4",
  "Median/IQR"      = "black",
  "Trimmed Mean"    = "darkorchid4",
  "Winsorized Mean" = "orange"
)

# Define base theme
theme_report_base <- function(base_size = 10, legend_pos = "none") {
  theme_minimal(base_family = "sans", base_size = base_size) +
    theme(
      axis.title = element_text(size = base_size),
      axis.text = element_text(size = base_size - 2), 
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(0.15, "cm"),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
      panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5),
      panel.grid.major.x = element_line(color = "grey85", linewidth = 0.5), 
      panel.grid.minor = element_blank(),
      legend.position = legend_pos,
      legend.title = element_text(size = base_size),
      legend.text = element_text(size = base_size - 2)
    )
}

# Calculate trim parameters
calc_trim_params <- function(x, trim = 0.1) {
  t_mean <- mean(x, trim = trim, na.rm = TRUE)
  q_limits <- quantile(x, probs = c(trim, 1 - trim), na.rm = TRUE)
  trim_dat <- x[x >= q_limits[1] & x <= q_limits[2]]
  t_sd <- sd(trim_dat, na.rm = TRUE)
  return(list(mean = t_mean, sd = t_sd))
}

# Calculate winsorized parameters
calc_wins_params <- function(x, trim = 0.1) {
  q_limits <- quantile(x, probs = c(trim, 1 - trim), na.rm = TRUE)
  wins_dat <- pmax(pmin(x, q_limits[2]), q_limits[1])
  return(list(mean = mean(wins_dat), sd = sd(wins_dat)))
}

# Calculate Z-scores
get_zscores <- function(df, trim_prop = 0.1) {
  df %>%
    group_by(conc) %>%
    mutate(
      z_mean   = (signal_out - mean(signal_out, na.rm = TRUE)) / sd(signal_out, na.rm = TRUE),
      z_median = (signal_out - median(signal_out, na.rm = TRUE)) / mad(signal_out, na.rm = TRUE),
      z_iqr    = (signal_out - median(signal_out, na.rm = TRUE)) / (IQR(signal_out, na.rm = TRUE) / 1.349),
      
      trim_stats = list(calc_trim_params(signal_out, trim = trim_prop)),
      z_trim     = (signal_out - trim_stats[[1]]$mean) / trim_stats[[1]]$sd,
      
      wins_stats = list(calc_wins_params(signal_out, trim = trim_prop)),
      z_wins     = (signal_out - wins_stats[[1]]$mean) / wins_stats[[1]]$sd
    ) %>% 
    ungroup() %>%
    select(-trim_stats, -wins_stats)
}