rm(list=ls()) # clear workspace

#CRAN
library(data.table)
library(jsonlite)
library(httr)
library(tidyverse)
library(readxl)
library(lubridate)
library(ggthemes)
library(forecast)

# EXPERIMENTAL -- USE WITH CARE
library(dateutils) # remotes::install_github("p-wegmueller/dateutils")
library(RegTree) # remotes::install_github("p-wegmueller/RegTree")
library(timemachine) # remotes::install_github("christophsax/timemachine")

# FOR PARALLELIZATION
library(future.apply)
plan(multisession)
library(parallel)
library(foreach)
library(doParallel)
library(doSNOW)

n_cores <- detectCores()
cl <- makeCluster(n_cores - 1)
registerDoSNOW(cl)

# Settings ---------------------------------------------------------------------

path <- here::here()

start.first <- "2002-01-01"
end.eval <- "2025-09-01" 

# Variables --------------------------------------------------------------------

target_ids <- tribble(
  ~series_name, ~id, ~number, ~old_sn,
  "cpi", "cpi", 1, "consumer price index cpi",
  "core cpi",     "cpi_core", 2, "core consumer prices"
  )

# Data --------------------------------------------------------------------

load(paste0(path, "/_results/final_dataset.Rdata"))
load(paste0(path, "/_results/final_lib.Rdata"))
load(paste0(path, "/_results/real_time_targets.Rdata"))

cpi.pcy_above2 <- RT_DT %>% 
  filter(series_name == pull(target_ids[1,4])) %>% 
  filter(pub_date == max(pub_date)) %>% 
  select(time = ref_date, value) %>% 
  mutate(time = floor_date(time, unit = "months")) %>% 
  ts_pcy() %>%  
  mutate(high_inf = if_else(value > 2, 1, 0)) %>% 
  filter(high_inf == 1) %>% 
  filter(time >= start.first, 
         time <= "2025-12-01") %>% 
  pull(time)

# Group consecutive high_inf == 1 periods
high_inf_periods <- RT_DT %>% 
  filter(series_name == pull(target_ids[1,4])) %>% 
  filter(pub_date == max(pub_date)) %>% 
  select(time = ref_date, value) %>% 
  mutate(time = floor_date(time, unit = "months")) %>% 
  ts_pcy() %>%  
  filter(!is.na(value)) %>% 
  mutate(high_inf = if_else(value > 2, 1, 0)) %>%
  mutate(group = cumsum(if_else(high_inf == 1, lag(high_inf, default = 0) != high_inf, FALSE))) %>% 
  filter(high_inf == 1) %>% 
  group_by(group) %>%
  summarise(
    start = min(time),
    end = max(time)
  ) %>%
  select(-group)

# rec_dates <- macrobond("chlead1000", class = "tbl") %>% 
#   filter(time >= start.first, 
#          time <= "2025-12-01") %>% 
#   filter(value == 1) %>%
#   pull(time)
# 
# rec_periods <- macrobond("chlead1000", class = "tbl") %>%
#   filter(time >= start.first,
#          time <= "2025-12-01") %>%
#   filter(!is.na(value)) %>%
#   mutate(group = cumsum(if_else(value == 1, lag(value, default = 0) != value, FALSE))) %>%
#   filter(value == 1) %>%
#   group_by(group) %>%
#   summarise(
#     start = min(time),
#     end = max(time)
#   ) %>%
#   select(-group)

rec_dates <- structure(c(11688, 12053, 12143, 12234, 14245, 14335, 18353, 
                         18444), class = "Date")
rec_periods <- structure(list(start = structure(c(11688, 12053, 14245, 18353
), class = "Date"), end = structure(c(11688, 12234, 14335, 18444
), class = "Date")), row.names = c(NA, -4L), class = c("tbl_df", 
                                                       "tbl", "data.frame"))

smpl_dates.full <- seq(as.Date(start.first), as.Date(end.eval), by = "1 month")

# Functions --------------------------------------------------------------------

run_forecast_rt <- function(as_of_date = NULL,
                            tgt_id, 
                            rt_dt,
                            dt,
                            lib, 
                            type = "regression",
                            tgt_lags = 1,
                            rHS_lags = 1,
                            vars = vars,
                            diff_lags = 12,
                            full_data = FALSE,
                            detrend = FALSE, 
                            regress = TRUE,
                            hsteps = 1, 
                            full_output = FALSE, 
                            set_start_time = TRUE,
                            start_date = "1995-01-01"){
  
  # Extract correct vintage from real time data
  
  dt.vintage <- rt_dt %>% 
    filter(pub_date <= as_of_date) %>% 
    group_by(series_name) %>% 
    filter(pub_date == max(pub_date)) %>% 
    distinct(ref_date, .keep_all = TRUE) %>% 
    ungroup() %>% 
    mutate(ref_date = lubridate::ceiling_date(ref_date, "month") - lubridate::days(1)) %>% 
    select(series_name, ref_date, value, pub_date, pub_lag)
  
  if(isTRUE(full_data)){
    dt <- bind_rows(dt, dt.vintage) %>% as.data.table()  
  } else {
    dt <- dt %>% filter(series_name %in% vars) %>% bind_rows(dt.vintage) %>% as.data.table() 
  }

  if(isTRUE(set_start_time)){
    dt <- dt %>% filter(ref_date >= start_date)
  }
  
  # Define mixed-frequency data matirx
  dat.MF <- process_MF(LHS = dt[series_name == tgt_id],
                       RHS = dt[series_name != tgt_id],
                       LHS_lags = tgt_lags,
                       RHS_lags = rHS_lags,
                       as_of = as_of_date,
                       frq = "month") # aggregate
  
  X <- process(dat.MF,
               lib = LIB,
               detrend = FALSE,
               pub_date_name = NULL, 
               diff_lags = diff_lags) 
  
  W <- dcast(X, 
             ref_date ~ series_name, 
             value.var = "value") # wide data
  
  tgt0 <- paste(tgt_id, "0")
  setcolorder(W, c("ref_date", tgt0)) # this should be the case anyhow
  
  y <- W[[tgt0]] 
  dates <- W$ref_date
  setcolorder(W, c("ref_date", tgt0))
  W <- as.matrix(  W[ , -c(1,2), with = FALSE])
  
  idx <- abs(W) > 5 | is.na(W)
  W[idx] <- 5*sign(W[idx]) # W is scaled, so this drops outliers
  
  # estimate model for h-step ahead; pretty slow
  out <- reg_forest(y, W, 
                    steps = hsteps, 
                    draws = 1000, 
                    type = type, 
                    weight_by_mse = FALSE, 
                    geom_par = 0.5, 
                    weight_pow = 2)
  
  last_obs <- nrow(out$in_sample_fit)
  raw_res <- data.table(ref_date = dates[seq(last_obs)], fit = c(out$in_sample_fit), 
                        true = c(out$true_vals))
  df <- merge(data.table(ref_date = dates), X[series_name == 
                                                tgt0], by = "ref_date", all.x = TRUE)
  df[, `:=`(value, Diff(level_value, lag = diff_lags))]
  fit <- out$out_of_sample
  upper_bound <- fit + sqrt(out$mse)
  lower_bound <- fit - sqrt(out$mse)
  if (detrend) {
    fit <- df$standardize_scale[seq(last_obs)] * fit + df$standardize_center[seq(last_obs)] + 
      df$low_frequency_trend[seq(last_obs)]
    upper_bound <- df$standardize_scale[seq(last_obs)] * 
      upper_bound + df$standardize_center[seq(last_obs)] + 
      df$low_frequency_trend[seq(last_obs)]
    lower_bound <- df$standardize_scale[seq(last_obs)] * 
      lower_bound + df$standardize_center[seq(last_obs)] + 
      df$low_frequency_trend[seq(last_obs)]
  } else {
    fit <- df$standardize_scale[seq(last_obs)] * fit + df$standardize_center[seq(last_obs)]
    upper_bound <- df$standardize_scale[seq(last_obs)] * 
      upper_bound + df$standardize_center[seq(last_obs)]
    lower_bound <- df$standardize_scale[seq(last_obs)] * 
      lower_bound + df$standardize_center[seq(last_obs)]
  }
  
  feature_contribution <- mean(df$standardize_scale, na.rm = TRUE) * 
    out$oob_feature_contribution
  feature_contribution <- data.table(ref_date = dates[seq(last_obs)], 
                                     feature_contribution)
  if (data.table(lib)[series_name == tgt_id]$take_diffs == 1) {
    fit_level <- shift(df$level_value, 1)[seq(last_obs)] + 
      fit
    upper_bound_level <- shift(df$level_value, 1)[seq(last_obs)] + 
      upper_bound
    lower_bound_level <- shift(df$level_value, 1)[seq(last_obs)] + 
      lower_bound
  } else {
    fit_level <- fit
    upper_bound_level <- upper_bound
    lower_bound_level <- lower_bound
  }
  if (data.table(lib)[series_name == tgt_id]$take_logs == 1) {
    fit_level <- exp(fit_level)
    upper_bound_level <- exp(upper_bound_level)
    lower_bound_level <- exp(lower_bound_level)
    df[, `:=`(level_value, exp(level_value))]
  }
  
  res <- data.table("series_name" = tgt_id,
                    "type" = type,
                    "as_of" = as_of_date, 
                    "ref_date" = dates[seq(last_obs)], 
                    "fit" = c(fit), 
                    "upper_bound" = upper_bound, 
                    "lower_bound" = lower_bound, 
                    "level_fit" = c(fit_level), 
                    "upper_bound_level" = upper_bound_level,
                    "lower_bound_level" = lower_bound_level,
                    "value" = df$value[seq(last_obs)], 
                    "level_value" = df$level_value[seq(last_obs)], 
                    "mse" = out$mse)
  
  if (isTRUE(full_output)){
    out <- list("dt" = res, 
                "feature_contribution" = feature_contribution, 
                "raw_results" = raw_res, 
                "raw" = out, 
                "X" = X)} else {
                  out <- list("dt" = res)}
  return(out)
}

#' Return feature contributions
#'
#' @param mod Random Forest model
#' @param lhs_name Series name
#' @param n_periods number of periods to go back
get_top_fc <- function(mod,
                       lhs_name = "lhs_value",
                       n_periods = 24) {
  fc <- as.matrix(mod$feature_contribution[,-1, with = FALSE])
  top_fc <-
    names(sort(fc[nrow(mod$feature_contribution),], decreasing = TRUE)[1:5])
  fc <-
    melt(
      tail(mod$feature_contribution[, c("ref_date", top_fc), with = FALSE], n_periods),
      id.vars = "ref_date",
      variable.name = "feature_contribution"
    )
  fc[, series_name := lhs_name]
  return(fc)
}

#' Return feature contributions for the latest date
#'
#' @param mod Random Forest model
#' @param lhs_name Series name of whatever we're predicting
get_fc <- function(mod, lhs_name = "lhs_value") {
  fc <- tail(mod$feature_contribution[,-1, with = FALSE], 1)
  out <-
    data.table(
      "ref_date" = tail(mod$feature_contribution$ref_date, 1),
      "value" = as.numeric(fc),
      "feature_contribution" = names(fc)
    )
  out[, series_name := lhs_name]
  return(out)
}

# Diebold Mariano Test
dm.test <- function (e1, e2, h = 1, power = 2) {
  d <- c(abs(e1))^power - c(abs(e2))^power
  d.cov <- acf(d, na.action = na.omit, lag.max = h - 1,
               type = "covariance", plot = FALSE)$acf[, , 1]
  d.var <- sum(c(d.cov[1], 2 * d.cov[-1]))/length(d)
  dv <- d.var#max(1e-8,d.var)
  if(dv > 0)
    STATISTIC <- mean(d, na.rm = TRUE) / sqrt(dv)
  else if(h==1)
    stop("Variance of DM statistic is zero")
  else
  {
    warning("Variance is negative, using horizon h=1")
    return(dm.test(e1,e2,alternative,h=1,power))
  }
  n <- length(d)
  k <- ((n + 1 - 2*h + (h/n) * (h-1))/n)^(1/2)
  STATISTIC <- STATISTIC * k
  names(STATISTIC) <- "DM"
}

gw.test <- function(x,
                    y,
                    p,
                    T,
                    tau,
                    method=c("HAC","NeweyWest","Andrews","LumleyHeagerty"), 
                    alternative=c("two.sided","less","greater")){
  
  if (is.matrix(x) && ncol(x) > 2) 
    stop("multivariate time series not allowed")
  if (is.matrix(y) && ncol(y) > 2) 
    stop("multivariate time series not allowed")
  if (is.matrix(p) && ncol(p) > 2) 
    stop("multivariate time series not allowed")
  
  # x: predicciones modelo 1
  # y: predicciones modelo 2
  # p: observaciones
  # T: sample total size
  # tau: horizonte de prediccion
  # method: if tau=1, method=NA. if tau>1, methods
  # alternative: "two.sided","less","greater"
  
  if(NCOL(x) > 1) stop("x is not a vector or univariate time series")     
  if(tau < 1) stop("Predictive Horizon must to be a positive integer")     
  if(length(x) != length(y)) stop("size of x and y difier")
  
  alternative <- match.arg(alternative)     
  DNAME <- deparse(substitute(x)) 
  
  l1=abs(x-p)
  l2=abs(y-p)
  dif=l1-l2
  q=length(dif)
  m=T-q	
  n=T-tau-m+1	
  delta=mean(dif)
  mod <- lm(dif~0+rep(1,q))
  
  if(tau==1){
    re=summary(mod)
    STATISTIC = re$coefficients[1,3]
    if (alternative == "two.sided") PVAL <- 2 * pnorm(-abs(STATISTIC))
    else if (alternative == "less") PVAL <- round(pnorm(STATISTIC),4)
    else if (alternative == "greater") PVAL <- round(pnorm(STATISTIC, lower.tail = FALSE),4)     
    names(STATISTIC) <- "Normal Standad"
    METHOD <- "Standard Statistic Simple Regression Estimator" 
  }
  
  if(tau>1){
    
    if(method=="HAC"){ 
      METHOD <- "HAC Covariance matrix Estimation"
      ds=sqrt(vcovHAC(mod)[1,1])
    }
    if(method=="NeweyWest"){ 
      METHOD <- "Newey-West HAC Covariance matrix Estimation"
      ds=sqrt(NeweyWest(mod,tau)[1,1])
    }
    if(method=="LumleyHeagerty"){ 
      METHOD <- "Lumley HAC Covariance matrix Estimation"
      ds=sqrt(weave(mod)[1,1])
    }
    if(method=="Andrews"){ 
      METHOD <- "kernel-based HAC Covariance matrix Estimator"
      ds=sqrt(kernHAC(mod)[1,1])
    }
    #STATISTIC = sqrt(n)*delta/ds
    STATISTIC = delta/ds
    if (alternative == "two.sided") PVAL <- 2 * pnorm(-abs(STATISTIC))     
    else if (alternative == "less") PVAL <- pnorm(STATISTIC)
    else if (alternative == "greater") PVAL <- pnorm(STATISTIC, lower.tail = FALSE)     
    names(STATISTIC) <- "Normal Standar"
  }
  structure(list(statistic = STATISTIC, alternative = alternative,p.value = PVAL, method = METHOD, data.name = DNAME))
}


process <- function (dt, lib, detrend = TRUE, center = TRUE, scale = TRUE, diff_lags = 1,
                     as_of = NULL, date_name = "ref_date", id_name = "series_name", 
                     value_name = "value", pub_date_name = NULL, ignore_numeric_names = TRUE, 
                     silent = FALSE) 
{
  lib <- data.table(lib)
  dt <- data.table(dt)
  setnames(dt, date_name, "ref_date")
  setnames(dt, id_name, "series_name")
  setnames(dt, value_name, "value")
  if (!is.null(pub_date_name)) {
    setnames(dt, pub_date_name, "pub_date")
    if (!is.null(as_of)) {
      as_of <- as.Date(as_of)
      dt <- dt[pub_date <= as_of]
    }
  }
  if (!"take_logs" %in% names(lib)) 
    stop("'take_logs' is not a column in 'lib'")
  if (!"take_diffs" %in% names(lib)) 
    stop("'take_diffs' is not a column in 'lib'")
  if (!"needs_SA" %in% names(lib)) {
    lib[, `:=`(needs_SA, FALSE)]
    if (!silent) {
      warning("'needs_SA' is not a column in 'lib', defaulting to 'FALSE' for all series")
    }
  }
  if (!silent) {
    if (ignore_numeric_names) {
      miss_names <- unique(extract_character(dt$series_name))
      miss_idx <- which(!miss_names %in% extract_character(lib$series_name))
      if (length(miss_idx) > 0) {
        warning(cat(miss_names[miss_idx], "not found in 'lib', no adjustements will be made"))
      }
    }
    else {
      miss_names <- unique(dt$series_name)
      miss_idx <- which(!miss_names %in% lib$series_name)
      if (length(miss_idx) > 0) {
        warning(cat(miss_names[miss_idx], "not found in 'lib', no adjustements will be made"))
      }
    }
  }
  if (any(as.logical(lib$take_logs))) {
    if ("country" %in% names(lib) && "country" %in% names(dt)) {
      if (ignore_numeric_names) {
        dt[extract_character(series_name) %in% extract_character(lib[as.logical(take_logs)]$series_name) & 
             extract_character(country) %in% extract_character(lib[as.logical(take_logs)]$country), 
           `:=`(value, log(value))]
      }
      else {
        dt[series_name %in% lib[as.logical(take_logs)]$series_name & 
             country %in% lib[as.logical(take_logs)]$country, 
           `:=`(value, log(value))]
      }
    }
    else {
      if (ignore_numeric_names) {
        dt[extract_character(series_name) %in% extract_character(lib[as.logical(take_logs)]$series_name), 
           `:=`(value, log(value))]
      }
      else {
        dt[series_name %in% lib[as.logical(take_logs)]$series_name, 
           `:=`(value, log(value))]
      }
    }
  }
  if (any(as.logical(lib$needs_SA))) {
    dt[, `:=`(seasonal_factor, 0)]
    if ("country" %in% names(lib) && "country" %in% names(dt)) {
      if (ignore_numeric_names) {
        dt[extract_character(series_name) %in% extract_character(lib[as.logical(needs_SA)]$series_name) & 
             extract_character(country) %in% extract_character(lib[as.logical(needs_SA)]$country), 
           `:=`(seasonal_factor, try_seas_factor(value, 
                                                 ref_date)), by = c("country", "series_name")]
      }
      else {
        dt[series_name %in% lib[as.logical(needs_SA)]$series_name & 
             country %in% lib[as.logical(needs_SA)]$country, 
           `:=`(seasonal_factor, try_seas_factor(value, 
                                                 ref_date)), by = c("country", "series_name")]
      }
    }
    else {
      if (ignore_numeric_names) {
        dt[extract_character(series_name) %in% extract_character(lib[as.logical(needs_SA)]$series_name), 
           `:=`(seasonal_factor, try_seas_factor(value, 
                                                 ref_date)), by = "series_name"]
      }
      else {
        dt[series_name %in% lib[as.logical(needs_SA)]$series_name, 
           `:=`(seasonal_factor, try_seas_factor(value, 
                                                 ref_date)), by = "series_name"]
      }
    }
    dt[is.na(seasonal_factor), `:=`(seasonal_factor, 0)]
    dt[, `:=`(value, value - seasonal_factor)]
  }
  dt[, `:=`(level_value, value)]
  if (any(as.logical(lib$take_diffs))) {
    if ("country" %in% names(lib) && "country" %in% names(dt)) {
      if (ignore_numeric_names) {
        dt[extract_character(series_name) %in% extract_character(lib[as.logical(take_diffs)]$series_name) & 
             extract_character(country) %in% extract_character(lib[as.logical(take_diffs)]$country), 
           `:=`(value, Diff(value, lag = diff_lags)), by = c("country", 
                                            "series_name")]
      }
      else {
        dt[series_name %in% lib[as.logical(take_diffs)]$series_name & 
             country %in% lib[as.logical(take_diffs)]$country, 
           `:=`(value, Diff(value, lag = diff_lags)), by = c("country", 
                                            "series_name")]
      }
    }
    else {
      if (ignore_numeric_names) {
        dt[extract_character(series_name) %in% extract_character(lib[as.logical(take_diffs)]$series_name), 
           `:=`(value, Diff(value, lag = diff_lags)), by = "series_name"]
      }
      else {
        dt[series_name %in% lib[as.logical(take_diffs)]$series_name, 
           `:=`(value, Diff(value, lag = diff_lags)), by = "series_name"]
      }
    }
  }
  if (detrend) {
    if ("detrend" %in% names(lib)) {
      dt[, `:=`(low_frequency_trend, 0)]
      if ("country" %in% names(lib) && "country" %in% names(dt)) {
        if (ignore_numeric_names) {
          dt[extract_character(series_name) %in% extract_character(lib[as.logical(detrend)]$series_name) & 
               extract_character(country) %in% extract_character(lib[as.logical(detrend)]$country), 
             `:=`(low_frequency_trend, try_trend(value)), 
             by = c("country", "series_name")]
        }
        else {
          dt[series_name %in% lib[as.logical(detrend)]$series_name & 
               country %in% lib[as.logical(detrend)]$country, 
             `:=`(low_frequency_trend, try_trend(value)), 
             by = c("country", "series_name")]
        }
      }
      else {
        if (ignore_numeric_names) {
          dt[extract_character(series_name) %in% extract_character(lib[as.logical(detrend)]$series_name), 
             `:=`(low_frequency_trend, try_trend(value)), 
             by = "series_name"]
        }
        else {
          dt[series_name %in% lib[as.logical(detrend)]$series_name, 
             `:=`(low_frequency_trend, try_trend(value)), 
             by = "series_name"]
        }
      }
    }
    else {
      if ("country" %in% names(dt)) {
        dt[, `:=`(low_frequency_trend, try_trend(value)), 
           by = c("country", "series_name")]
      }
      else {
        dt[, `:=`(low_frequency_trend, try_trend(value)), 
           by = "series_name"]
      }
    }
    dt[is.na(low_frequency_trend), `:=`(low_frequency_trend, 
                                        0)]
    dt[, `:=`(value, value - low_frequency_trend)]
  }
  if (center) {
    dt[, `:=`(standardize_center, 0)]
    if ("center" %in% names(lib)) {
      if ("country" %in% names(lib) && "country" %in% names(dt)) {
        if (ignore_numeric_names) {
          dt[extract_character(series_name) %in% extract_character(lib[as.logical(center)]$series_name) & 
               extract_character(country) %in% extract_character(lib[as.logical(center)]$country), 
             `:=`(standardize_center, mean_na(value)), 
             by = c("country", "series_name")]
        }
        else {
          dt[series_name %in% lib[as.logical(center)]$series_name & 
               country %in% lib[as.logical(center)]$country, 
             `:=`(standardize_center, mean_na(value)), 
             by = c("country", "series_name")]
        }
      }
      else {
        if (ignore_numeric_names) {
          dt[extract_character(series_name) %in% extract_character(lib[as.logical(center)]$series_name), 
             `:=`(standardize_center, mean_na(value)), 
             by = "series_name"]
        }
        else {
          dt[series_name %in% lib[as.logical(center)]$series_name, 
             `:=`(standardize_center, mean_na(value)), 
             by = "series_name"]
        }
      }
    }
    else {
      if ("country" %in% names(dt)) {
        dt[, `:=`(standardize_center, mean_na(value)), 
           by = c("country", "series_name")]
      }
      else {
        dt[, `:=`(standardize_center, mean_na(value)), 
           by = "series_name"]
      }
    }
    dt[is.na(standardize_center), `:=`(standardize_center, 
                                       0)]
    dt[, `:=`(value, value - standardize_center)]
  }
  if (scale) {
    dt[, `:=`(standardize_scale, 1)]
    if ("scale" %in% names(lib)) {
      if ("country" %in% names(lib) && "country" %in% names(dt)) {
        if (ignore_numeric_names) {
          dt[extract_character(series_name) %in% extract_character(lib[as.logical(scale)]$series_name) & 
               extract_character(country) %in% extract_character(lib[as.logical(scale)]$country), 
             `:=`(standardize_scale, sd_na(value)), by = c("country", 
                                                           "series_name")]
        }
        else {
          dt[series_name %in% lib[as.logical(scale)]$series_name & 
               country %in% lib[as.logical(scale)]$country, 
             `:=`(standardize_scale, sd_na(value)), by = c("country", 
                                                           "series_name")]
        }
      }
      else {
        if (ignore_numeric_names) {
          dt[extract_character(series_name) %in% extract_character(lib[as.logical(scale)]$series_name), 
             `:=`(standardize_scale, sd_na(value)), by = "series_name"]
        }
        else {
          dt[series_name %in% lib[as.logical(scale)]$series_name, 
             `:=`(standardize_scale, sd_na(value)), by = "series_name"]
        }
      }
    }
    else {
      if ("country" %in% names(dt)) {
        dt[, `:=`(standardize_scale, sd_na(value)), by = c("country", 
                                                           "series_name")]
      }
      else {
        dt[, `:=`(standardize_scale, sd_na(value)), by = "series_name"]
      }
    }
    dt[is.na(standardize_scale), `:=`(standardize_scale, 
                                      1)]
    dt[, `:=`(value, value/standardize_scale)]
  }
  return(dt)
}
