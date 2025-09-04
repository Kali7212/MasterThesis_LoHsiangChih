### local

#sp diff thres

rm(list=ls())
#setwd("~/Desktop/Hsiang_Chih/2025_0501_agg_thres")

### Load library
library("deSolve")
library("tidyverse")
library("pracma")
#library(viridis)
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

start_time <- Sys.time()

Data <-
  expand_grid(
    !!!P_pop,
    K = 30,
    #ac = round(seq(0, 0.003, length = 201),8),
    ec = round(seq(0.7, 1.3, length = 2),8),
  ) %>%
  mutate(#aF1F2 = ac, aM1F2 = ac*igp, aM2F2 = ac*igp,
    eF1 = 0.7, eM1 = ec, eM2 = ec,
    iF1 = 0.7, iM1 = ec, iM2 = ec,
  ) %>%
  mutate(Par = pmap(., c)) %>% 
  expand_grid(F1 = 0, F2 = 0, AF = 0.1, M1 = 0, M2 = 0, AM = 0.1, R = 0.2) %>%
  mutate(Ini = pmap(select(., F1, F2, AF, M1, M2, AM, R), ~ c(...))) %>% 
  mutate(Ext_Thres = map2(Par, Ini, Pop_func_ext_thres),
         Out_Thres = map2(Par, Ini, Pop_func_out_thres)
         ) %>%
  select(K, ec, Ext_Thres, Out_Thres) %>%
  pivot_longer(c(Ext_Thres, Out_Thres),
               names_to='Thres_type',
               values_to='Thres_value')

end_time <- Sys.time()
end_time - start_time

saveRDS(Data, "filename")


#### plot

# Data %>%
#   ggplot(aes(x = ec, y = as.numeric(Thres_value), color = as.character(K))) +
#   geom_point()
# 
# Data %>%
#   as.data.frame() %>%
#   pivot_wider(names_from = Thres_type, values_from = Thres_value) %>%
#   ggplot(aes(x = ec, color = as.character(K))) +
#   geom_line(aes(y = as.numeric(Ext_Thres))) +
#   geom_line(aes(y = as.numeric(Out_Thres)))
