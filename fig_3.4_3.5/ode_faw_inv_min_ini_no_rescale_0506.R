#### Find minimum initial for FAW to invade a MStbr equilibrium point

rm(list=ls())
#setwd("~/GitHub/Cannibalism-Model/0406_invasion_numeric")

#### Load library
library("deSolve")
library("tidyverse")
library("pracma")
# library(viridis)
# library(plotly)
# library(patchwork)

#### Call parameters
source("Parameter sets.R")

#### Call ODE functions
#source("Func_prep_half.R")
source("Func_prep_1127.R")
#source("Func_prep_rescale.R")

####Call bisection function
source("min_ini_invade.R")

### time series

time_by <- 1
tt <- 10000
times <- seq(0, tt, by = time_by)
t_end <- length(times)
t_st <- round(length(times)*0.1,0)


#### Call Cycle detection function
#source("Cycle_detection.R")

#### Call Cycle length function
#source("Cycle_length.R")

#### Call initial pop function
source("initial_pop_FAW_invade.R")

#### Call invade determine function
#source("invade_ability.R")

#### Create data using functional programming

start_time <- Sys.time()

Data <-
  expand_grid(
    !!!P_pop,
    K = 30,
    ac = 0,
    ec = 0.7,
    eigp = 1,
    #aj1 = 0.01, ## Skip repeated par
    #aj2 = 1,
    igp = 1
  ) %>%
  mutate(aF1F2 = ac, aM1F2 = ac, aM2F2 = ac,
         eF1 = ec, eM1 = eigp, eM2 = eigp,
         iF1 = ec, iM1 = eigp, iM2 = eigp) %>%
  mutate(Par = pmap(., c)) %>% 
  mutate(Ini = list(c(F1 = 0, F2 = 0, AF = 0, M1 = 0, M2 = 0, AM = 0.1, R = K))) %>% 
  mutate(Time_series_M_mono = map2(Par, Ini, Pop_func)) %>%
  mutate(End_point_M_mono = map(Time_series_M_mono, ~ .x[nrow(.x),])) %>%
  mutate(M_mono = map(End_point_M_mono, ~ .x[1, 10])) %>%
  select(-Time_series_M_mono, -ac, -ec, -eigp) %>%
  crossing(ac = c(0.005), 
           ec = 0.7,
           eigp = c(0.9)) %>%
  mutate(aF1F2 = ac, aM1F2 = ac*igp, aM2F2 = ac*igp,
         eF1 = ec, eM1 = eigp, eM2 = eigp,
         iF1 = ec, iM1 = eigp, iM2 = eigp) %>%
  mutate(Par = pmap(across(1:(which(colnames(.) == "Par") - 1)), c)) %>% ### parameters for aggression
  mutate(Min_ini = map2(Par, End_point_M_mono, Invade_thres)) %>%
  mutate(Prop_min_ini = map2_dbl(Min_ini, M_mono, ~ .x / .y))

end_time <- Sys.time()
end_time - start_time

saveRDS(Data, "min_ini_invade_0621")