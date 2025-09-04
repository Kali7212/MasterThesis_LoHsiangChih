#### Load library
rm(list=ls())

library("deSolve")
library("tidyverse")
library("pracma")
library(viridis)
library(plotly)
#setwd("~/GitHub/Cannibalism-Model/0606_refined_parms")


#### Call parameters
source("Parameter sets.R")

#### Call ODE functions
source("Func_prep_1127.R")


### time series
tt <- 100000
times <- seq(0, tt, by = 0.5)
t_end <- length(times)
t_st <- round(length(times)*0.6,0)


#### Create a function to find mean, max, min of results

Cycle_pop <- function(x) {
  Mean <- apply(x[t_st:t_end, 2:ncol(x)], 2, mean)
  Max <- apply(x[t_st:t_end, 2:ncol(x)], 2, max)
  Min <- apply(x[t_st:t_end, 2:ncol(x)], 2, min)
  Cycle <- ifelse((apply(x[t_st:t_end, 2:ncol(x)], 2, sd)) > 0.1 * Mean, 1, 0)
  pop_results <- list(Mean = Mean, Max = Max, Min = Min, Cycle = Cycle)
  return(pop_results)
}

#### Create data using functional programming

start_time <- Sys.time()

Data <-
  expand_grid(
    !!!P_pop,
    #ac = 0.001,
    #ec = 0.9,
    ac = round(seq(0, 0.005, length = 6),8), ## Skip repeated par
    ec = round(seq(0.7, 1.3, length = 7),8),
    #ic = round(seq(0.5, 1.5, by = 0.5),8)
  ) %>%
  mutate(aF1F2 = ac, aM1F2 = ac, aM2F2 = ac,
         eF1 = 0.7, eM1 = ec, eM2 = ec,
         iF1 = 0.7, iM1 = ec, iM2 = ec) %>%
  mutate(Par = pmap(., c)) %>% 
  mutate(F1 = 0, F2 = 0, AF = 0.01, M1 = 0, M2 = 0, AM = 0.01, R = K) %>%
  mutate(Ini = pmap(select(., F1, F2, AF, M1, M2, AM, R), ~ c(...))) %>% 
  mutate(Tsr = map2(Par, Ini, Pop_func)) %>%
  select(ac, ec, Tsr)

saveRDS(Data, "time_series")

Data_light <- Data %>%
  mutate(Pop = map(Tsr, Cycle_pop)) %>%
  select(-Tsr) %>%
  unnest_longer(Pop, indices_to = "Cycle_id") %>%
  unnest_longer(Pop, indices_to = "State") 

saveRDS(Data_light, "heatmap")

end_time <- Sys.time()
end_time - start_time


# Heatmap
Data_light %>%
  filter(Cycle_id == "Cycle", State == "R") %>%
  ggplot(aes(ec, ac, fill = Pop)) +
  geom_tile() +
  scale_fill_viridis() +
  theme_minimal() +
  theme(
    panel.background = element_blank(),
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_text(size = 20),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 20)
  )

# Data_0606 <- Data %>%
#   filter(State == "F_total")
