#### Half model cannot invade when eIGP < 1

rm(list=ls())
setwd("~/GitHub/Cannibalism-Model/0406_invasion_numeric")

#### Load library
library("deSolve")
library("tidyverse")
library("pracma")
library(viridis)
library(plotly)
library(patchwork)
library(devEMF)

#### Call parameters
source("Parameter sets.R")

#### Call ODE functions
source("Func_prep_half.R")
source("Func_prep_1127.R")
source("Func_prep_rescale.R")


### time series

time_by <- 1
tt <- 5000
times <- seq(0, tt, by = time_by)
t_end <- length(times)
t_st <- round(length(times)*0.6,0)

#### Call initial pop function
source("initial_pop_FAW_invade.R")


#### Create data using functional programming

start_time <- Sys.time()

Data <-
  expand_grid(
    !!!P_pop,
    K = 30,
    ac = 0, 
    ec = 1,
    #aj1 = 0.01, ## Skip repeated par
    #aj2 = 1,
    #igp = 1
  ) %>%
  mutate(aF1F2 = ac, aM1F2 = ac, aM2F2 = ac,
         eF1 = ec, eM1 = ec, eM2 = ec,
         iF1 = ec, iM1 = ec, iM2 = ec
         #aF1 = aj1, aM1 = aj1*aj2, aF2 = aj1, aM2 = aj1*aj2
  ) %>%
  mutate(Par = pmap(., c)) %>% 
  mutate(Ini = list(c(F1 = 0, F2 = 0, AF = 0, M1 = 0, M2 = 0, AM = 0.1, R = K))) %>% 
  mutate(Time_series_M_mono = map2(Par, Ini, Pop_func)) %>%
  mutate(End_point_M_mono = map(Time_series_M_mono, ~ .x[nrow(.x),])) %>%
  mutate(M_mono = map_dbl(End_point_M_mono, ~ .x[1, 10])) %>%
  select(-Time_series_M_mono, -ac, -ec) %>%
  crossing(ac = 0.005, 
           ec = 0.7,
           eigp = c(0.8, 1.2)) %>%
  mutate(aF1F2 = ac, aM1F2 = ac, aM2F2 = ac,
         eF1 = ec, eM1 = eigp, eM2 = eigp,
         iF1 = ec, iM1 = eigp, iM2 = eigp,
         #aF1 = aj1, aM1 = aj1*aj2, aF2 = aj1, aM2 = aj1*aj2
  ) %>%
  mutate(Par = pmap(across(1:(which(colnames(.) == "Par") - 1)), c)) %>% ### parameters
  crossing(Ini_prop = c(0.01, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1)) %>%
  mutate(Ini_f = Ini_prop * M_mono) %>%
  mutate(Ini = map2(End_point_M_mono, Ini_f, Ini_func)) %>%
  mutate(Full_model = map2(Par, Ini, Pop_func)) %>%
  mutate(Half_model = map2(Par, Ini, Half_Pop_func)) %>%
  select(M_mono : ncol(.)) %>%
  pivot_longer(cols = c(Full_model, Half_model), names_to = "Model_type", values_to = "Time_series")%>%
  mutate(eff_igp = ifelse(map(eigp, ~ .x > 1), "b", "h")) %>%
  mutate(Model_type = paste(Model_type, eff_igp, sep = "_")) %>%
  select(-eff_igp, -eigp) %>%
  pivot_wider(
    names_from = Model_type,
    values_from = Time_series
  ) %>%
  mutate(Ini_group = ifelse(map(Full_model_h, ~ .x[nrow(.x), 9]) > 10^-8, "High", "Low")) %>%
  pivot_longer(Full_model_h:Half_model_b, names_to = "Model_type", values_to = "Time_series")

end_time <- Sys.time()
end_time - start_time


Data_long <- Data %>%
  mutate(Time_series = map(Time_series, as_tibble)) %>%
  unnest(Time_series) %>%
  mutate(Ini_f = rep(Data$Ini_f, each = length(times))) %>%
  pivot_longer(cols = F1:M_total, 
               names_to = "variable", 
               values_to = "value")


Draw <- function(){
  
  Model_eigp <- c("Full_model_b", "Full_model_h", "Half_model_b", "Half_model_h")
  Initial <- c("Low", "High")
  
  for (i in Model_eigp) {
    for (j in Initial) {
      
      Plot <- Data_long %>%
        filter(Model_type == i, time < 2000,
               Ini_group == j,
               variable == "F_total" | variable == "M_total" | variable == "R") %>%
        ggplot(aes(x = time,  y = value,
                   color = as.factor(variable),
                   alpha = 0.8,
                   group = interaction(Ini_f, variable))) +
        geom_line(linewidth = 2) +
        scale_color_manual(values = c("F_total" = "#FB7E00", 
                                      "M_total" = "#9FC089",
                                      "R" = "#79B4B0")) +
        #scale_alpha_manual(values = c("Inv" = 1, "Ext" = 0.4)) +
        ylim(0, 41) +
        theme_classic() +
        theme(axis.text = element_text(size = 20),
              legend.position = "none",
              axis.title.x=element_blank(),
              axis.title.y=element_blank()
        )
      
      file_name <- paste(i, j, sep = "_")
      
      emf(file_name, width=8, height=4)
      plot(Plot)
      dev.off()
    }
  }
}

Draw()

Plot <- Data_long %>%
  filter(Model_type == "Full_model_b", time < 2000,
         Ini_group == "High",
         variable == "F_total" | variable == "M_total" | variable == "R") %>%
  ggplot(aes(x = time,  y = value,
             color = as.factor(variable),
             alpha = 0.8,
             group = interaction(Ini_f, variable))) +
  geom_line(linewidth = 3) +
  scale_color_manual(values = c("F_total" = "#FB7E00", 
                                "M_total" = "#9FC089",
                                "R" = "#79B4B0")) +
  #scale_alpha_manual(values = c("Inv" = 1, "Ext" = 0.4)) +
  ylim(0, 41) +
  theme_classic() +
  theme(axis.text = element_text(size = 20),
        legend.position = "none",
        axis.title.x=element_blank(),
        axis.title.y=element_blank()
        )

emf("plot.emf", width=8, height=4)
plot(Plot)
dev.off()

Data_long %>%
  filter(Model_type == "Full_model", variable == "F_total", eigp == 0.95, time > 10) %>%
  ggplot(aes(x = time, y = value, 
             group = as.factor(Ini_f))) +
  geom_line(linewidth = 1, color = "#FB7E00") +
  #ylim(0, 15) +
  theme_classic() +
  theme(axis.text = element_text(size = 12),
        axis.title.x=element_blank(),
        axis.title.y=element_blank())

# low_full <- Data %>%
#   filter(Ini_f < 1) %>%
#   ggplot(aes(x = eigp, y = 1, fill = factor(Invade_F))) +
#   geom_tile(color = "black") +
#   scale_fill_manual(values = c("0" = "#440154", "1" = "#FDE725")) +
#   scale_x_continuous(breaks = c(0.9, 1, 1.1)) +
#   theme_void() +
#   theme(
#     legend.position = "none", 
#     axis.text.x = element_text(),
#     axis.ticks.x = element_line(),
#     axis.title.y = element_blank(),
#     axis.text.y = element_blank(),
#     axis.ticks.y = element_blank()
#   )
# 
# 
# (low_full | high_full) /
#   (low_half | high_half)


