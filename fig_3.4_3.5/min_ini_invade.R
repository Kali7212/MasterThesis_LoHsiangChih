#### Bisection method for minimum initial population to invade 

library("tidyverse")
source("initial_pop_FAW_invade.R")
source("Func_prep_1127.R")

### 0506 version for long time series

Invade_thres <- function(parameters, stage_struc){

  ### ode parms
  Par <- parameters
  M <- sum(Ini_func(stage_struc, 0)[4:6])

  ### bisection parms
  j0 <- 1
  j <- j0
  ini <- j0
  first_invade <- 0
  out0 <- 0


  ### bisection loop
  while (j^2 > 10^-12) {

    ### ode state
    state <- Ini_func(stage_struc, ini)

    ### ode
    pop_size <- Pop_func(Par, state)

    f_end <- mean(pop_size[nrow(pop_size),9])
    m_end <- mean(pop_size[nrow(pop_size),10])

    ### FAW grow / decline check
    if(f_end < 10^-8){
      out <- 0
      print("Extinct")
    }else if(m_end < 10^-8){
      out <- 1
      print("Outcompete")
    }else{
      out <- 1
      print("Coexist")
    }

    print(out)

    if(out == 1){
      first_invade <- 1
    }
    if(first_invade == 0){
      j <- ini
    } else if(out == out0){
      j <-  j * 0.5
    } else if(out != out0){
      j <-  j * - 0.5
    }

    ini <- ini + j
    print(c("ini" = ini))

    if(ini > M * 3){
      ini <- NA_real_
      break
    }

    out0 <- out
  }

  return(ini)

}

#### 0505 version 


# Invade_thres <- function(parameters, stage_struc){
# 
#   ### ode parms
#   Par <- parameters
#   M <- sum(Ini_func(stage_struc, 0)[4:6])
# 
#   ### bisection parms
#   j0 <- 1
#   j <- j0
#   ini <- j0
#   first_invade <- 0
#   out0 <- 0
# 
# 
#   ### bisection loop
#   while (j^2 > 10^-12) {
# 
#     ### ode state
#     state <- Ini_func(stage_struc, ini)
# 
#     ### ode
#     pop_size <- Pop_func(Par, state)
# 
#     f_end <- mean(pop_size[(nrow(pop_size)-100):nrow(pop_size),9])
#     f_mid <- mean(pop_size[(nrow(pop_size)-200):(nrow(pop_size)-101),9])
#     m_end <- mean(pop_size[(nrow(pop_size)-100):nrow(pop_size),10])
#     m_mid <- mean(pop_size[(nrow(pop_size)-200):(nrow(pop_size)-101),10])
# 
#     ### FAW grow / decline check
#     if(f_end < 10^-8){
#       out <- 0
#       print("Extinct")
#     }else if(m_end < 10^-8){
#       out <- 1
#       print("Outcompete")
#     }else if(f_end < f_mid){
#       out <- 0
#       print("Decreasing")
#     }else if(f_end > f_mid){
#       out <- 1
#       print("Increasing")
#     }else if(f_end == f_mid & m_end == m_mid){
#       out <- 1
#       print("Coexist")
#     }
# 
#     print(out)
# 
#     if(out == 1){
#       first_invade <- 1
#       }
#     if(first_invade == 0){
#       j <- ini
#     } else if(out == out0){
#       j <-  j * 0.5
#     } else if(out != out0){
#         j <-  j * - 0.5
#         }
# 
#     ini <- ini + j
#     print(ini)
# 
#     if(ini > M * 4){
#       ini <- NA_real_
#       break
#     }
# 
#     out0 <- out
#   }
# 
#   return(ini)
# 
# }

