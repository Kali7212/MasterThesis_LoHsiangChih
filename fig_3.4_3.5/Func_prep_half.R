#### Load library
library(deSolve)
library(tidyverse)

### Model specification: Population_model

source("Half Model Equations.R")

### Function Building

Half_Pop_func <- function(parameters, initial){
  state <- initial
  Parms <- parameters
  
  ### Model application
  pop_size <- 
    ode(func = Const_MStbr_R_model, times = times, y = state, parms = Parms)
  
  data <- 
    pop_size %>% 
    as.data.frame() %>%
    mutate(F_total = F1+F2+AF,
           M_total = M1+M2+AM)
  
  return(data)
  
}
