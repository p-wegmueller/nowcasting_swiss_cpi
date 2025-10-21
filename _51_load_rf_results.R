main_dir <- here::here()

## ALL excl. PCE core ----

# Set the directory where your R scripts are located
# Here CPE core was not correct
folder_path <- paste0(main_dir, "/_rf/")

# List all files in the folder
file_list <- list.files(folder_path,
                        pattern = "\\.Rdata$",
                        full.names = TRUE)

results.rf <- NULL

for(ii in 1:length(file_list)){
  load(file_list[ii])
  results.rf <- bind_rows(results.rf, results)
}

## Prepare results -----

random_forest_nc.raw <- results.rf %>%
  select(type, target = series_name, pub_date = as_of, ref_date, fit) %>% 
  mutate(fit = fit*100) %>% 
  mutate(ref_date = floor_date(ref_date, "month")) %>% 
  group_by(type, target, pub_date) %>% 
  filter(ref_date == max(ref_date)) %>% 
  ungroup() 

save(random_forest_nc.raw, file = paste0(path, "/_results/rf_main.Rdata"))
