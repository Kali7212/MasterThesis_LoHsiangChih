#### Half model cannot invade when eIGP < 1

rm(list=ls())
#setwd("~/GitHub/Cannibalism-Model/0406_invasion_numeric")

#### Load library
library("deSolve")
library("tidyverse")
library("pracma")
library(viridis)
library(plotly)
library(patchwork)
library(devEMF)

#### Call ODE functions
#source("Func_prep_half.R")
source("Func_prep_1127.R")
#source("Func_prep_rescale.R")

P_pop <- c(rR = 0.05,
           aF1 = 0.0001, aF2 = 0.003, aM1 = 0.0001, aM2 = 0.003,
           mF1 = 200, mF2 = 5, mM1 = 200, mM2 = 5,
           dF1 = 0.1, dF2 = 0.05, dAF = 0.1, dM1 = 0.1, dM2 = 0.05, dAM = 0.1)


### time series

time_by <- 1
tt <- 5000
times <- seq(0, tt, by = time_by)
t_end <- length(times)
t_st <- round(length(times)*0.6,0)

#### Call initial pop function
#source("initial_pop_FAW_invade.R")


#### Create data using functional programming

Data <-
  expand_grid(
    !!!P_pop,
    r = c(0.05, 0.1),
    K = c(30, 60),
    ac = c(0, 0.005),
    ec = 0.8,
    igp = 1
  ) %>%
  mutate(aF1F2 = ac, aM1F2 = ac*igp, aM2F2 = ac*igp,
         eF1 = 0.75, eM1 = ec, eM2 = ec,
         iF1 = 0.75, iM1 = ec, iM2 = ec,
         rF = r, rM = r,
  ) %>%
  mutate(Par = pmap(., c)) %>% 
  expand_grid(F1 = 0, F2 = 0, AF = 0.1, M1 = 0, M2 = 0, AM = 0.1, R = 0.2) %>%
  mutate(Ini = pmap(select(., F1, F2, AF, M1, M2, AM, R), ~ c(...))) %>% 
  mutate(Pop = map2(Par, Ini, Pop_func)) %>%
  select(ac, r, K, Pop) %>%
  unnest(cols = c(Pop)) %>%
  pivot_longer(F1:M_total,
               names_to = "variable", 
               values_to = "value")


Plot <- Data %>%
  filter(ac == 0.005,
         time %in% 4000:5000,
         r == 0.1,
         K == 30,
         variable %in% c("R", "F_total")) %>%
  ggplot(aes(x = time,  y = value,
             color = variable)) +
  geom_line(linewidth = 2) +
  scale_color_manual(values = c("F_total" = "#FB7E00", 
                                "M_total" = "#9FC089",
                                "R" = "#79B4B0")) +
  #scale_alpha_manual(values = c("Inv" = 1, "Ext" = 0.4)) +
  ylim(0, 95) +
  theme_classic() +
  theme(axis.text = element_text(size = 20),
        legend.position = "none",
        axis.title.x=element_blank(),
        axis.title.y=element_blank()
  )

emf("cycle.emf", width=8, height=4)
plot(Plot)
dev.off()
