# Dataset plot
rm(list = ls())
source(here::here("scripts", "utils.R"))

output_dir <- setup_environment()
df <- read_table(here("data", "df_sim_4.txt"))

# Sort legend
df$type <- factor(df$type, levels = c("normal", "3xSD", "10xSD", "random"))

cols_map <- c("normal" = "grey", "3xSD" = "yellow", "10xSD" = "orange", "random" = "red")

# Generate plot
p <- ggplot(df, aes(x = conc_jitter, y = signal_out, color = type)) +
  geom_point(size = 2, alpha = 0.5) +
  scale_color_manual(values = cols_map) +
  scale_x_continuous(breaks = c(10, 250, 500, 750, 1000)) + 
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(x = "Concentration", y = "Signal Intensity", color = "Data Type") +
  coord_cartesian(clip = "off") +
  theme_report_base(legend_pos = "right")

print(p)

# Export
save_path <- file.path(output_dir, "00_dataset.pdf")
ggsave(save_path, plot = p, device = cairo_pdf, width = 3.4, height = 2.5)