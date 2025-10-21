rm(list=ls()) # clear workspace

path <- here::here()

source(paste0(path, "/_0_init.R"))

# 1) In-sample results ---------------------------------------------------------

RT_DT <- RT_DT %>% 
  mutate(series_name = if_else(series_name == "consumer price index cpi", 
                               "cpi", 
                               "core cpi"))

DT <- DT %>% 
  mutate(series_name = if_else(series_name == "consumer price index cpi", "cpi", series_name)) %>% 
  mutate(series_name = if_else(series_name == "core consumer prices", "core cpi", series_name))

## Descriptives ----------------------------------------------------------------

# merge data sets
final_rt <- RT_DT %>% 
  group_by(series_name) %>% 
  filter(pub_date == max(pub_date)) %>% 
  ungroup()

dta <- bind_rows(DT, final_rt)

# CPI regressors overall
dta %>% 
  filter(pub_lag < 3) %>% 
  left_join(LIB, by = "series_name") %>% 
  select(series_name, frequency) %>% 
  distinct(series_name, .keep_all = TRUE)  %>%
  count()

# CPI regressors by Type and Frequency
dta %>% 
  filter(pub_lag < 3) %>% 
  left_join(LIB, by = "series_name") %>% 
  select(series_name, frequency) %>% 
  distinct(series_name, .keep_all = TRUE)  %>% 
  group_by(frequency) %>% 
  count()

## Figure with out-of-bag estimation -------------------------------------------

# find pub_lag
pub_lag_target <- dta %>% 
  filter(series_name == pull(target_ids[1,1])) %>% 
  summarize(median(pub_lag, na.rm = T)) %>% 
  pull()

# find indictors
selected <- dta %>%
  filter(pub_lag < pub_lag_target) %>%
  distinct(series_name) %>%
  pull()

out_rf <- run_forecast_rt(as_of_date = "2022-02-08",
                          tgt_id = pull(target_ids[2,1]), 
                          rt_dt = RT_DT %>% mutate(pub_lag = 5) %>% filter(!series_name %in% target_ids[1,1]),
                          dt = DT %>% filter(!series_name %in% target_ids$series_name),
                          lib = LIB, 
                          type = "regression",
                          tgt_lags = 2,
                          rHS_lags = 2,
                          vars = NULL,
                          diff_lags = 12, 
                          full_data = TRUE,
                          detrend = FALSE, 
                          regress = TRUE,
                          hsteps = 1, 
                          full_output = TRUE, 
                          set_start_time = TRUE,
                          start_date = "1980-01-01")

fig <- out_rf$dt[,.(ref_date, value, fit)] %>% 
  filter(ref_date >= start.first,
         ref_date <= end.eval) %>%
  ts_tbl() %>% 
  ts_long() %>% 
  mutate(id = if_else(id == "value", "true value", "fitted value")) %>% 
  mutate(value = value*100) %>% 
  ggplot() + 
  theme_bw() + 
  # Add high inflation shading with mapped fill aesthetic
  geom_rect(data = high_inf_periods %>% filter(start >= start.first) %>% mutate(fill = "High Inflation"), 
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = fill), 
            inherit.aes = FALSE, alpha = 0.1) +
  # Add recession shading with mapped fill aesthetic
  geom_rect(data = rec_periods %>% mutate(fill = "Recession"), 
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = fill), 
            inherit.aes = FALSE, alpha = 0.5) + 
  geom_line(aes(y = value,
                x = ref_date, 
                linetype = id)) +
  geom_hline(yintercept=0 , colour="#999999", size = .5, alpha = 0.5) +
  # theme_tufte(base_size = 12, base_family = "serif", ticks = TRUE) +
  scale_color_manual(values = c("#999999","#000000")) +
  labs(x = "Time",
       y = "Year-over-year change, in %")+
  theme(axis.text = element_text(size=10))+
  scale_y_continuous(
    expand = expand_scale(0.005),
    limits = c(-2, 4),
    breaks = seq(-2, 4, by = 0.4)) + 
  scale_x_date(date_breaks = "2 years",
               date_labels = "%Y", 
               limits = c(as.Date(paste0(year(start.first), "-01-01")), NA)) +
  # Add dummy fill scale for legend
  scale_fill_manual(
    name = NULL,
    values = c("High Inflation" = "orange", "Recession" = "grey"),
    labels = c("CPI inflation above 2.0 %", "Recession")
  ) +
  guides(
    color = guide_legend(order = 1),
    fill = guide_legend(order = 2)
  ) + 
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 10),
    legend.title = element_blank())
fig
ggsave(paste0(path,"/_results/","swiss_cpi_insample_fit.png"), 
       width = 8, height = 4.5, dpi = 300, units = "in", device = "png")

# which feature contributions matter most?
top <- sort(out_rf$raw$all_splits, decreasing = TRUE)[1:10]
names(top)

features <- out_rf$raw$oob_feature_contribution[,names(top)]
time_stamp <- out_rf$dt[ ,ref_date]

names <- tribble(
  ~id,  ~lnames,
  "cpi 1", "CPI 1 month lag",
  "BrentUSD 0", "Brent Oil Price",
  "KOFwhSaExp 1", "KOF Wholesale Purchase Price Exp. Chg. 3 M",
  "SECOpriceExp 1", "Consumer Sentiment Future Prices",
  "SECOpricePast 1", "Consumer Sentiment Past Prices"
)

fig <- bind_cols(time_stamp, features) %>% 
  rename(`time` = "...1") %>% 
  ts_tbl() %>% 
  ts_long() %>%
  filter(time >= start.first, 
         time <= end.eval) %>% 
  left_join(names, by = "id") %>% 
  filter(!is.na(lnames)) %>% 
  ggplot() +
  theme_bw() + 
  # Add high inflation shading with mapped fill aesthetic
  geom_rect(data = high_inf_periods %>% filter(start >= start.first) %>% mutate(fill = "High Inflation"), 
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = fill), 
            inherit.aes = FALSE, alpha = 0.1) +
  # Add recession shading with mapped fill aesthetic
  geom_rect(data = rec_periods %>% mutate(fill = "Recession"), 
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = fill), 
            inherit.aes = FALSE, alpha = 0.5) +
  geom_line(aes(y = value,
                x = time, 
                linetype = lnames)) +
  geom_hline(yintercept=0 , colour="#999999", size = .5, alpha = 0.5) +
  # theme_tufte(base_size = 12, base_family = "serif", ticks = TRUE) +
  # scale_color_manual(values = c("#999999","#000000")) +
  scale_color_brewer(palette = "Dark2") +
  labs(x = "Time",
       y = "Month-over-month change, in %")+
  theme(axis.text = element_text(size=10))+
  scale_y_continuous(
    expand = expand_scale(0.005),
    limits = c(-1.25, 0.75),
    breaks = seq(-1.25, 0.75, by = 0.25)) + 
  scale_x_date(date_breaks = "2 years",
               date_labels = "%Y", 
               limits = c(as.Date(paste0(year(start.first), "-01-01")), NA)) +
  # Add dummy fill scale for legend
  scale_fill_manual(
    name = NULL,
    values = c("High Inflation" = "orange", "Recession" = "grey"),
    labels = c("CPI inflation above 2.0 %", "Recession")
  ) +
  guides(color = guide_legend(order = 1, nrow = 3, byrow = TRUE),
         linetype = guide_legend(order = 2, nrow = 3, byrow = TRUE), 
         fill = guide_legend(order = 3), nrow = 3, byrow = TRUE) +
  theme(legend.text=element_text(size=10),
        legend.position = "bottom",
        legend.title = element_blank())
fig
ggsave(paste0(path,"/_results/","cpi_feature_contribution.png"), 
       width = 8, height = 4.5, dpi = 300, units = "in", device = "png")
