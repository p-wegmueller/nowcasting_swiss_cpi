rm(list=ls()) # clear workspace
path <- here::here()

source(paste0(path, "/_0_init.R"))

# a) Set-Up Vintages  ----------------------------------------------------------

history_yoy <- RT_DT %>% 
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
  ungroup() %>% 
  check_history()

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

# d) OoS-Loop ------------------------------------------------------------------

results_yoy <- timemachine(
  cpi.a1 = {
    m <- forecast(arima(cpi %>% ts_span(start = "-15 years"), order = c(2, 0, 0)), h = 12)
    m$mean
  },  
  cpi.rw = {
    h = 12
    e <- tsp(cpi)[2]
    f <- tsp(cpi)[3]
    ts(cpi[length(cpi)], start = e + 1/f, end = e + h/f, f = f)
  },  
  # cpi_core.a1 = {
  #   m <- forecast(arima(cpi_core%>% ts_span(start = "-15 years"), order = c(2, 0, 0)), h = 12)
  #   m$mean
  # },  
  # cpi_core.rw = {
  #   h = 12
  #   e <- tsp(cpi_core)[2]
  #   f <- tsp(cpi_core)[3]
  #   ts(cpi_core[length(cpi_core)], start = e + 1/f, end = e + h/f, f = f)
  # },
  history = history_yoy,
  dates = dates
)

# e) Store results -------------------------------------------------------------

out <- list(yoy = results_yoy)
save(out, file = paste0(path, "/_results/benchmarks_rt.Rdata"))
    


