#### Load library
library(deSolve)
library(tidyverse)

### Model specification: Population_model
source("Population Model Equations.R")
source("Half Model Equations.R")

### Function Building

make_eventfun_rescale <- function(n) {
  function(times, state, parms){
    with(as.list(c(state, parms)), {
      F_total <- F1+F2+AF
      F1 <- F1 * n * 3 / F_total
      F2 <- F2 * n * 3 / F_total
      AF <- AF * n * 3 / F_total
      M1 <- M1
      M2 <- M2
      AM <- AM
      R <- R
      return(c(F1, F2, AF, M1, M2, AM, R))
    })
  }
}



rescale_half <- function(parameters, initial, period, ini_f){
  
  Parms <- parameters
  state <- initial
  Period <- period
  rescale <- c(1:100) * Period
  Times <- seq(0, 100 * Period, by = 1)
  n <- ini_f
  
  eventfun_rescale <- make_eventfun_rescale(n)
  
  ### Model application
  pop_size <- 
    ode(func = Const_MStbr_R_model, times = Times, y = state, parms = Parms,
        events = list(func = eventfun_rescale, time = rescale))
  
  data <- 
    pop_size %>% 
    as.data.frame() %>%
    mutate(F_total = F1+F2+AF,
           M_total = M1+M2+AM)
  
  return(data)
  
}
