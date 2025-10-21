# Out of sample evaluation -----------------------------------------------------
# Construct target series
rm(list=ls()) # clear workspace

path <- here::here()

source(paste0(path, "/_0_init.R"))

tgt_id <- pull(target_ids[,1])

eval.months <- seq(from = as.Date("2019-01-01"), 
                   to = as.Date(end.eval) + months(1), 
                   by = "1 month")

result <- RT_DT %>% 
  filter(series_name %in% c("consumer price index cpi",
                            "core consumer prices")
  ) %>% 
  mutate(series_name = if_else(series_name == "consumer price index cpi", "cpi", series_name)) %>% 
  mutate(series_name = if_else(series_name == "core consumer prices", "cpi_core", series_name)) %>% 
  mutate(ref_date = floor_date(as.Date(ref_date), "month")) %>% 
  select(id = series_name, pub_date, ref_date, value) %>% 
  filter(pub_date >= "2000-01-01") %>% 
  group_by(id, pub_date) %>% 
  mutate(value = log(value) - log(lag(value, 12))) %>% 
  ungroup()

save(result, file = paste0(path, "/_results/targets_truevals.Rdata"))
