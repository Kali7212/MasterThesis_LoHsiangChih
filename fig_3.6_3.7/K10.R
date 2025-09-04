### id_sp agg thres



rm(list=ls())
#setwd("~/GitHub/Cannibalism-Model/ea_hm_K")

### Load library
library("deSolve")
library("tidyverse")
library("pracma")
# library(viridis)
# library(plotly)
# library(patchwork)

#### Call parameters
source("Parameter sets.R")

#### Call ODE functions
source("Func_prep_0224.R")


### time series
tt <- 1000000
times <- seq(0, tt, by = 1)
t_end <- length(times)
t_st <- round(length(times)*0.6,0)

#### Create a function to find mean, max, min of results
# 
# Cycle_pop <- function(x) {
#   Mean <- apply(x[t_st:t_end, 2:ncol(x)], 2, mean)
#   Max <- apply(x[t_st:t_end, 2:ncol(x)], 2, max)
#   Min <- apply(x[t_st:t_end, 2:ncol(x)], 2, min)
#   pop_results <- list(Mean = Mean, Max = Max, Min = Min)
#   return(pop_results)
# }

#### Create data using functional programming
# 
# start_time <- Sys.time()
# 
# Data <-
#   expand_grid(
#     !!!P_pop,
#     K = 10,
#     #ac = round(seq(0, 0.003, length = 201),8),
#     ec = round(seq(0.9, 1.1, length = 101),8),
#   ) %>%
#   mutate(#aF1F2 = ac, aM1F2 = ac*igp, aM2F2 = ac*igp,
#     eF1 = 0.75, eM1 = ec, eM2 = ec,
#     iF1 = 0.75, iM1 = ec, iM2 = ec,
#   ) %>%
#   mutate(Par = pmap(., c)) %>% 
#   expand_grid(F1 = 0, F2 = 0, AF = 0.1, M1 = 0, M2 = 0, AM = 0.1, R = 0.2) %>%
#   mutate(Ini = pmap(select(., F1, F2, AF, M1, M2, AM, R), ~ c(...))) %>% 
#   mutate(Ext_Thres_low = map2(Par, Ini, Pop_func_ext_thres_l),
#          Ext_Thres_high = map2(Par, Ini, Pop_func_ext_thres_h),
#          Out_Thres = map2(Par, Ini, Pop_func_out_thres)
#          ) %>%
#   select(K, ec, Ext_Thres_high, Ext_Thres_low, Out_Thres) %>%
#   pivot_longer(c(Ext_Thres_high, Ext_Thres_low, Out_Thres),
#                names_to='Thres_type',
#                values_to='Thres_value')
# 
# end_time <- Sys.time()
# end_time - start_time
# 
# saveRDS(Data, "0519_K10")



start_time <- Sys.time()

Data <-
  expand_grid(
    !!!P_pop,
    K = 10,
    #ac = round(seq(0, 0.003, length = 201),8),
    ec = round(seq(0.9, 1.1, length = 101),8),
  ) %>%
  mutate(#aF1F2 = ac, aM1F2 = ac*igp, aM2F2 = ac*igp,
    eF1 = 0.75, eM1 = ec, eM2 = ec,
    iF1 = 0.75, iM1 = ec, iM2 = ec,
  ) %>%
  mutate(Par = pmap(., c)) %>% 
  expand_grid(F1 = 0, F2 = 0, AF = 0.1, M1 = 0, M2 = 0, AM = 0.1, R = 0.2) %>%
  mutate(Ini = pmap(select(., F1, F2, AF, M1, M2, AM, R), ~ c(...))) %>% 
  mutate(Ext_Thres_low_long = map2(Par, Ini, Pop_func_ext_thres_l)
  ) %>%
  select(K, ec, Ext_Thres_low_long) %>%
  pivot_longer(Ext_Thres_low_long,
               names_to='Thres_type',
               values_to='Thres_value')

end_time <- Sys.time()
end_time - start_time

saveRDS(Data, "0522_K10_low_long")