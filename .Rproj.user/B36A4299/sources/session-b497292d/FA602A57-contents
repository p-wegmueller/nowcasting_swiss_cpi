rm(list=ls()) # clear workspace
path <- here::here()

source(paste0(path, "/_0_init.R"))

# a) Set-Up Vintages  ----------------------------------------------------------

RT_DT <- RT_DT %>% 
  mutate(series_name = if_else(series_name == "consumer price index cpi", 
                               "cpi", 
                               "cpi_core"))

DT <- DT %>% 
  mutate(series_name = if_else(series_name == "consumer price index cpi", "cpi", series_name)) %>% 
  mutate(series_name = if_else(series_name == "core consumer prices", "cpi_core", series_name))

# b) Establish OoS settings ----------------------------------------------------

models <- c("standard", "regression")
# targets <- c("cpi", "cpi_core")

targets <- "cpi"

# c) Set-Up OoS exercise  ------------------------------------------------------
# Telling the time machine where to evaluate

dates = seq(as.Date("2005-01-01"),
            to = as.Date(end.eval),
            by = "day") %>%
  as_tibble() %>%
  mutate(year = year(value),
         month = month(value),
         day = day(value)) %>%
  group_by(year, month) %>%
  filter(day %in% c(8, 22)) %>%
  pull(value)

# c) Set-Up OoS exercise  ------------------------------------------------------

LIB <- LIB %>% mutate(series_name = if_else(series_name == "core cpi", "cpi_core", series_name))
 
# test <- run_forecast_rt(
#   as_of_date = "2023-02-22",
#   tgt_id = targets[1],
#   dt = DT %>% filter(!series_name %in% target_ids$series_name),
#   rt_dt = RT_DT %>% mutate(pub_lag = 5),
#   lib = LIB,
#   type = models[1],
#   tgt_lags = 1,
#   rHS_lags = 1,
#   vars = NULL,
#   diff_lags = 12,
#   full_data = TRUE,
#   detrend = FALSE, 
#   regress = TRUE,
#   full_output = FALSE,
#   set_start_time = TRUE,
#   start_date = "1980-01-01"
# )



# oos_grid.df <- expand.grid(
#   mod = models,
#   tar = targets[1],
#   dat = dates[401:450]
#)

# d) Run OoS exercise ----------------------------------------------------------

# Define grid dimensions

dim1 <- length(models)
dim2 <- length(targets)
dim3 <- length(dates)

# Define chunk size for parallelization
chunk_size <- 20  # Adjust as needed

iterations <- dim1 * dim2 * dim3
pb <- txtProgressBar(max = iterations, style = 3)
progress <- function(n) setTxtProgressBar(pb, n)
opts <- list(progress = progress)

# ---- Selected Variables ----

# Iterate over chunks of arg3
for (chunk_start in seq(1, dim3, by = chunk_size)) {
  chunk_end <- min(chunk_start + chunk_size - 1, dim3)
  
  # Evaluate the function in parallel using foreach
  results <- foreach(arg1 = 1:dim1, 
                     .combine = 'rbind') %:%
    foreach(arg2 = 1:dim2, 
            .combine = 'rbind') %do% {
      foreach(arg3 = chunk_start:chunk_end, 
              .combine = 'rbind',
              .packages = c('tidyverse',
                            'data.table',
                            'RegTree',
                            'dateutils'),
              .options.snow = opts) %dopar% {
                # Wrap the execution of your_function within tryCatch
                tryCatch({
                  #estimate model
                  m.out <- run_forecast_rt(type = models[arg1],
                                           tgt_id = targets[arg2],
                                           as_of_date = dates[arg3],
                                           dt = DT %>% filter(!series_name %in% target_ids$series_name),
                                           rt_dt = RT_DT %>% mutate(pub_lag = 5) %>% filter(series_name == targets[arg2]),
                                           lib = LIB,
                                           tgt_lags = 1,
                                           rHS_lags = 1,
                                           vars = NULL,
                                           diff_lags = 12,
                                           full_data = TRUE,
                                           detrend = FALSE, 
                                           regress = TRUE,
                                           full_output = FALSE,
                                           set_start_time = TRUE,
                                           start_date = "1980-01-01"
                  )$dt %>% 
                    as_tibble()
                  
                  # Store the result in the results list
                  m.out
                }, error = function(e) {
                  # If an error occurs, write NA and continue to the next iteration
                  m.out <- tibble(series_name = targets[arg2],
                                  type = models[arg1],
                                  as_of = dates[arg3],
                                  ref_date = NA,
                                  fit = NA,
                                  upper_bound = NA,
                                  lower_bound = NA,
                                  level_fit = NA,
                                  upper_bound_level = NA,
                                  lower_bound_level = NA,
                                  value = NA,
                                  level_value = NA)
                  m.out
                })
              }
    }
  
  # Save the results for this chunk of arg3
  save(results, file = paste0(path, "/_results/_rf/results_chunk_", chunk_start, "_to_", chunk_end, ".Rdata"))
}

# Stop the cluster
stopCluster(cl)