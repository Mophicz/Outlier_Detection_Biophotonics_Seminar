rm(list = ls())
source(here::here("scripts", "utils.R"))
library(microbenchmark)
library(mblm)

df_base <- read_table(here::here("data", "df_sim_4.txt"))

multipliers <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20) 
results <- list()

for (k in multipliers) {
  df_scaled <- do.call(rbind, replicate(k, df_base, simplify = FALSE))
  
  df_scaled$conc <- jitter(df_scaled$conc, amount = 1e-3)
  df_scaled$signal_out <- jitter(df_scaled$signal_out, amount = 1e-3)
  
  current_n <- nrow(df_scaled)
  message(sprintf("Benchmarking N = %d...", current_n))
  
  mb <- microbenchmark(
    OLS = lm(signal_out ~ conc, data = df_scaled),
    TheilSen = mblm(signal_out ~ conc, data = df_scaled),
    times = 10 
  )
  
  mb_df <- as.data.frame(mb)
  mb_df$n <- current_n
  results[[as.character(k)]] <- mb_df
}

df_bench <- bind_rows(results)

write_csv(df_bench, here::here("data", "runtime_data.csv"))