#### Simulation of population model: functional programming

#### Load library
library(deSolve)
library(tidyverse)

### Model specification: Population_model

source("Population Model Equations.R")

  
### Function Building: find threshold aggression

Pop_func_ext_thres <- function(parameters, initial){
  agg <- 10^-1
  j0 <- -0.1
  j <- j0
  state <- initial
  
  while (j^2 > 10^-12) {
    
    ### Parameters: aggression adjusted through loop
    Parms <- c(parameters, aF1F2 = agg, aM1F2 = agg, aM2F2 = agg)
    
    ### Model application
    pop_size <- 
      ode(func = Population_model, times = times, y = state, parms = Parms)
    
    ### AF extinction check
    ifelse(pop_size[nrow(pop_size),4] < 10^-8, ext <- 0, ext <- 1)
    if(j == j0){ext0 <- 1}
    if(ext == ext0){j <- j * 0.5}
    else if(ext != ext0){j <- j * -0.5}
    agg <- agg + j
    print(c("ext" = ext, "agg" = agg))
    ext0 <- ext
  }
  

  return(agg)
}


### Function Building: find threshold aggression
# 
# Pop_func_ext_thres_l <- function(parameters, initial){
#   agg <- 0
#   j <- 0.0001
#   first_ext <- 0
#   state <- initial
#   Times_low <- seq(0, 10000000, by = 1)
#   
#   while (j^2 > 10^-12) {
#     
#     ### Parameters: aggression adjusted through loop
#     Parms <- c(parameters, aF1F2 = agg, aM1F2 = agg, aM2F2 = agg)
#     
#     ### Model application
#     pop_size <- 
#       ode(func = Population_model, times = Times_low, y = state, parms = Parms)
#     
#     ### AF extinction check
#     ifelse(pop_size[nrow(pop_size),4] < 10^-8, ext <- 0, ext <- 1)
#     
#     if(agg == 0 & ext == 0){
#       agg <- NA_real_
#       print(c("ext" = ext, "agg" = agg))
#       break
#     }
#     
#     if(ext == 0){first_ext <- 1}
#     if(first_ext == 0){
#       j <- j
#     } else if(ext == ext0){
#       j <-  j * 0.5
#     } else if(ext != ext0){
#       j <-  j * -0.5
#     }
#     
#     agg <- agg + j
#     print(c("ext" = ext, "agg" = agg))
#     
#     if(pop_size[nrow(pop_size),7] < 10^-8){
#       agg <- NA_real_
#       break
#     }
#     
#     ext0 <- ext
#   }
#   
#   return(agg)
# }



Pop_func_out_thres <- function(parameters, initial){
  agg <- 10^-1
  j0 <- -0.1
  j <- j0
  state <- initial
  
  while (j^2 > 10^-10) {
    
    ### Parameters: aggression adjusted through loop
    Parms <- c(parameters, aF1F2 = agg, aM1F2 = agg, aM2F2 = agg)
    
    ### Model application
    pop_size <- 
      ode(func = Population_model, times = times, y = state, parms = Parms)
    
    ### AF extinction check
    ifelse(pop_size[nrow(pop_size),7] < 10^-8, ext <- 0, ext <- 1)
    if(j == j0){ext0 <- 0}
    if(ext == ext0){j <- j * 0.5}
    else if(ext != ext0){j <- j * -0.5}
    agg <- agg + j
    print(c("ext" = ext, "agg" = agg))
    ext0 <- ext
  }
  
  
  # data <- 
  #   pop_size %>% 
  #   as.data.frame() %>%
  #   mutate(F_total = F1+F2+AF,
  #          M_total = M1+M2+AM)
  
  #return(data)
  return(agg)
}


#state_t = c(F1 = 0, F2 = 0, AF = 0.1, M1 = 0, M2 = 0, AM = 0.1, R = 0.2)
# pop_size <- ode(func = Population_model, times = times, y = state_t, parms = P_test)
# 
#p_t <- ode(func = Population_model, times = times, y = state_t, parms = P_test)
# p_e <- ode(func = Population_model, times = times, y = state_t, parms = P_test_ae)
# p_o <- ode(func = Population_model, times = times, y = state_t, parms = P_test_ao)
# 
#p_t[nrow(p_t),]
# p_o[nrow(p_o),]
# p_e[nrow(p_e),]
