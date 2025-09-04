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
# 
# Pop_func <- function(parameters, initial) {
#   state <- initial
#   Parms <- parameters
#   
#   # 初始時間間隔
#   times <- seq(0, 1000000, by = 10)
#   
#   # === 1️⃣ 嘗試第一次運算 ===
#   pop_size <- tryCatch({
#     ode(func = function(t, y, parms) {
#       dydt <- Population_model(t, y, parms)
#       
#       # 檢查是否有 NaN 或 Inf
#       if (any(is.nan(dydt)) || any(is.infinite(dydt))) {
#         cat("NaN or Inf detected at time:", t, "\n")
#         cat("State variables:\n")
#         print(y)
#         cat("Derivatives:\n")
#         print(dydt)
#         stop("Non-finite value detected during integration")
#       }
#       
#       # 確認 dydt 是一個 numeric vector
#       if (!is.numeric(unlist(dydt))) {
#         stop("Population_model did not return a numeric vector.")
#       }
#       
#       return(dydt)
#     }, times = times, y = state, parms = Parms)
#   }, error = function(e) {
#     cat("=== ERROR DETECTED IN Pop_func() ===\n")
#     print("Parameters:")
#     print(Parms)
#     print("Initial State:")
#     print(state)
#     print("Error Message:")
#     print(e$message)
#     
#     # === 🛠️ 重新嘗試縮小時間間隔 ===
#     cat("Retrying with finer time steps...\n")
#     times <- seq(0, 1000000, by = 1)
#     
#     # 第二次嘗試
#     pop_size <- tryCatch({
#       ode(func = Population_model, times = times, y = state, parms = Parms)
#     }, error = function(e2) {
#       cat("Second attempt also failed.\n")
#       
#       # 記錄錯誤
#       if (!exists("ode_errors")) {
#         assign("ode_errors", list(), envir = .GlobalEnv)
#       }
#       ode_errors[[length(ode_errors) + 1]] <<- list(
#         parameters = Parms,
#         initial_state = state,
#         message = e2$message
#       )
#       
#       # 回傳一個空的 data.frame 避免後續錯誤
#       return(data.frame(time = NA, F1 = NA, F2 = NA, AF = NA, M1 = NA, M2 = NA, AM = NA))
#     })
#   })
#   
#   # === 2️⃣ 檢查結果是否有 NaN 或 Inf ===
#   if (!all(is.na(pop_size))) {
#     # 檢查是否是 list（有些情況下 lsoda 失敗後會是 list）
#     if (is.list(pop_size)) {
#       stop("pop_size returned a list instead of a data.frame")
#     }
#     
#     if (any(is.nan(pop_size)) || any(is.infinite(pop_size))) {
#       cat("NaN or Inf detected in ODE solution.\n")
#       
#       if (!exists("ode_errors")) {
#         assign("ode_errors", list(), envir = .GlobalEnv)
#       }
#       ode_errors[[length(ode_errors) + 1]] <<- list(
#         parameters = Parms,
#         initial_state = state,
#         message = "NaN or Inf in results"
#       )
#       return(data.frame(time = NA, F1 = NA, F2 = NA, AF = NA, M1 = NA, M2 = NA, AM = NA))
#     }
#     
#     data <- 
#       pop_size %>%
#       as.data.frame() %>%
#       mutate(F_total = F1 + F2 + AF,
#              M_total = M1 + M2 + AM)
#   } else {
#     data <- pop_size
#   }
#   
#   return(data)
# }
