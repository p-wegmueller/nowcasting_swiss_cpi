rm(list=ls()) # clear workspace

path <- here::here()

source(paste0(path, "/_0_init.R"))

# 1) Load univariate benchmarks ------------------------------------------------

load(paste0(path, "/_results/benchmarks_rt.Rdata"))

benchmarks.yoy <- out$yoy %>% 
  separate(expr, into = c("id", "model"), sep = "\\.") 

save(benchmarks.yoy, file = paste0(path, "/_results/_prep_benchmarks.Rdata"))
