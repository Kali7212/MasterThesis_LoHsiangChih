#### Simulation of population model: functional programming

#### Load library
library(deSolve)
library(tidyverse)

### Model specification: Population_model

source("Population Model Equations.R")

  
### Function Building

Pop_func <- function(parameters, initial){
  state <- initial
  Parms <- parameters
  
  ### Model application
  pop_size <- 
    ode(func = Population_model, times = times, y = state, parms = Parms)
  
  data <- 
    pop_size %>% 
    as.data.frame() %>%
    mutate(F_total = F1+F2+AF,
           M_total = M1+M2+AM)
  
  return(data)
  
}


  