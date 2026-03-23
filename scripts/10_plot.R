rm(list = ls())
source(here::here("scripts", "utils.R"))
library(dplyr)
library(readr)
library(ggplot2)

output_dir <- setup_environment()

df_bench <- read_csv(here::here("data", "runtime_data.csv"))

df_summary <- df_bench %>%
  group_by(expr, n) %>%
  summarise(median_time_ms = median(time) / 1e6, .groups = "drop")

p_bench <- ggplot(df_summary, aes(x = n, y = median_time_ms, color = expr)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = seq(0, 2000, by = 500)) + 
  scale_y_continuous() + 
  scale_color_manual(values = c("OLS" = "firebrick", "TheilSen" = "dodgerblue4")) +
  labs(x = "Number of Observations (N)", y = "Median Execution Time (ms)", color = "Method") +
  theme_report_base(legend_pos = "bottom") +
  theme(legend.title = element_blank(), plot.margin = margin(t = 15, r = 15, b = 15, l = 15))

print(p_bench)

save_path <- file.path(output_dir, "10_runtime_analysis.pdf")
ggsave(save_path, plot = p_bench, device = cairo_pdf, width = 6, height = 3.4)