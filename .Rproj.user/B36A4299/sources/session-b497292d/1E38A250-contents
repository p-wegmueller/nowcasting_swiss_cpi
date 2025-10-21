# ---- Out of sample evaluation ------------------------------------------------
rm(list=ls()) # clear workspace

path <- here::here()

source(paste0(path, "/_0_init.R"))

long_models <- tribble(
  ~lmodel , ~model,
  "Random Forest"  , "rf",
  "Random Forest, random node"  , "rfrn",
  "AR(2)-Benchmark", "a1")

# I )--- MAIN RESULTS ----------------------------------------------------------

smpl_dates.short <- seq(as.Date("2005-01-01"),
                        to = as.Date(end.eval),
                        by = "day") %>%
  as_tibble() %>%
  mutate(year = year(value),
         month = month(value),
         day = day(value)) %>%
  group_by(year, month) %>%
  filter(day %in% c(8, 22)) %>%
  pull(value)

# 0) Load target data ----------------------------------------------------------

load(paste0(path, "/_results/targets_truevals.Rdata"))

# Prepare true values

true_vals_rt <- result %>% 
  rename(series_name = id) %>% 
  group_by(series_name, pub_date) %>% 
  filter(ref_date == max(ref_date)) %>% 
  ungroup()  %>% 
  select(target = series_name, ref_date, pub_date, value) %>% 
  mutate(ref_date = floor_date(ref_date, "month")) %>% 
  mutate(value = value*100)

true_vals_final <- result %>% 
  rename(series_name = id) %>% 
  group_by(series_name) %>% 
  filter(pub_date == max(pub_date)) %>% 
  ungroup() %>% 
  select(target = series_name, ref_date, pub_date, value) %>% 
  mutate(ref_date = floor_date(ref_date, "month")) %>% 
  mutate(value = value*100)

# 1) Load random forest --------------------------------------------------------

load(paste0(path, "/_results/rf_main.Rdata"))
random_forest_nc <- random_forest_nc.raw %>% 
  rename(value = fit) 

# 2) Load univariate benchmarks ------------------------------------------------

load(paste0(path, "/_results/_prep_benchmarks.Rdata"))
benchmarks <- benchmarks.yoy %>% 
  select(type = model, target = id, ref_date, pub_date, value) %>% 
  semi_join(random_forest_nc, by = c("ref_date", "pub_date")) %>% 
  mutate(value = value*100)

# Check that pub_dates are identical

length(unique(random_forest_nc$pub_date))
length(unique(benchmarks$pub_date))

# Find dates in random_forest_nc$pub_date that are not in benchmarks$pub_date
missing_dates <- as.Date(setdiff(unique(random_forest_nc$pub_date), unique(benchmarks$pub_date)))

# Print the result
missing_dates

# 4) Compute errors ------------------------------------------------------------
##  a) Errors ------------------------------------------------------------------

t_errors_rf <- random_forest_nc %>% 
  group_by(type, target, ref_date) %>% 
  arrange(pub_date) %>% 
  ungroup() %>% 
  left_join(true_vals_rt, by = c("target", "ref_date")) %>% 
  mutate(error = value.y - value.x) %>% 
  group_by(type, target, ref_date) %>% 
  mutate(horizon = n() - row_number() + 1) %>% 
  ungroup() %>% 
  select(type, target, pub_date = pub_date.x, ref_date, error, value = value.x, horizon) %>% 
  filter(!is.na(error)) %>% 
  filter(horizon < 5)

t_errors_bench <- benchmarks %>% 
  filter(type == "a1") %>%
  mutate(type = "benchmark") %>%
  group_by(type, target, ref_date) %>% 
  arrange(pub_date) %>% 
  ungroup() %>% 
  left_join(true_vals_rt, by = c("target", "ref_date")) %>% 
  mutate(error = value.y - value.x) %>% 
  select(type, target, pub_date = pub_date.x, ref_date, error, value = value.x) %>% 
  left_join(t_errors_rf %>% 
              filter(type == "standard") %>% 
              select(target, pub_date, ref_date, horizon), by = c("target", "pub_date", "ref_date")) %>% 
  filter(!is.na(horizon))

t_errors <- bind_rows(t_errors_bench, 
                      t_errors_rf)

## --------- RMSE TABLE --------------------------------------------------------

smpl_span <- smpl_dates.short

t_rmse <- t_errors %>% 
  # filter(ref_date %in% smpl_span) %>% 
  group_by(type, target, horizon) %>% 
  summarize(rmse = sqrt(mean(error^2, na.rm = TRUE))) %>% 
  ungroup() 
# %>% 
#   pivot_wider(names_from = "target", values_from = "rmse") 

t_rmse.bench <- t_rmse %>% 
  filter(type == "benchmark") %>% 
  mutate(smple = 1)

t_relrmse <- t_rmse %>% 
  filter(type != "benchmark") %>% 
  left_join(t_rmse.bench, by = c("target", "horizon")) %>% 
  mutate(rrmse = rmse.x/rmse.y) %>% 
  select(target, type = type.x, horizon, rrmse) %>% 
  mutate(smple = 1)

for(ii in 1:2){
  if(ii == 1){smpl_span <- floor_date(cpi.pcy_above2, "m")
  } else if (ii == 2){smpl_span <- floor_date(rec_dates, "m")
  } 
  
  smples <- c("high_inf", "reces")
  
  t_rmse <- t_errors %>% 
    filter(ref_date %in% smpl_span) %>% 
    group_by(target, type, horizon) %>% 
    summarize(rmse = sqrt(mean(error^2, na.rm = TRUE))) %>% 
    ungroup() 
  # %>% 
  #   pivot_wider(names_from = "target", values_from = "rmse") 
  
  tab1 <- t_rmse %>% filter(type == "benchmark") %>% 
    mutate(smple = ii+1)
  
  # t_rmse.bench <- left_join(t_rmse.bench, tab1, by = c("target", "type", "horizon"))
  t_rmse.bench <- bind_rows(t_rmse.bench, tab1)
  
  tab2 <- t_rmse %>% 
    filter(type != "benchmark") %>% 
    left_join(tab1, by = c("target", "horizon")) %>% 
    mutate(rrmse = rmse.x/rmse.y) %>% 
    select(target, type = type.x, horizon, rrmse) %>% 
    mutate(smple = ii+1)
  
  
  # t_relrmse <- left_join(t_relrmse, tab2, by = c("target", "type", "horizon"))
  t_relrmse <- bind_rows(t_relrmse, tab2)
  
}

t1 <- t_rmse.bench %>% pivot_wider(names_from = c("smple", "horizon"), values_from = c("rmse"))
t2 <- t_relrmse %>% pivot_wider(names_from = c("smple", "horizon"), values_from = c("rrmse"))

# Load libraries
library(knitr)
library(kableExtra)

table_rmse <- bind_rows(t1, t2) %>% 
  arrange(target) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) 

table_rmse %>%
  kable(format = "html", booktabs = TRUE, 
        col.names = c("Target", "Type", "1", "2",  
                      "1", "2" , 
                      "1", "2" ),
        caption = "Comparison of Methods for Target Variables") %>%
  add_header_above(c(" " = 2, "2019:M1 - 2025:M9" = 2, 
                     "CPI yoy > 2%" = 2, "Recession" = 2)) %>%
  kable_styling(latex_options = c("hold_position", "scale_down")) %>%
  column_spec(1, bold = TRUE) %>%
  collapse_rows(columns = 1, valign = "top")

# Figure -------------------------------------------------------------------
t_rollmean <- t_errors %>% 
  group_by(type, target, horizon) %>% 
  mutate(abs_error = abs(error)) %>% 
  mutate(roll_mean = zoo::rollmean(abs_error, 12, fill = NA)) %>% 
  ungroup()

library(RColorBrewer)

ggplot() + 
  # Add the rolling mean lines
  geom_line(
    data = t_rollmean %>% filter(horizon == 1), 
    aes(x = ref_date, y = roll_mean, color = type)
  ) 
