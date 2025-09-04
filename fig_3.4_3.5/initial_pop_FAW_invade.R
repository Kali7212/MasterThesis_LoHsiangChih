#### Create a function to extract the final point

Ini_func <- function(x, ini_f){
  y <- x[nrow(x), 2:8] %>%
    unlist() 
  
  if(sum(y[1:3]) == 0){
    y <- y + c(ini_f / 3, ini_f / 3, ini_f / 3, 0, 0, 0, 0)
  }
  
  else if(sum(y[1:3]) > 0){
    F_total <- x[nrow(x), 9]
    F1 <- y[1] * ini_f / F_total
    F2 <- y[2] * ini_f / F_total
    AF <- y[3] * ini_f / F_total
    y <- c(F1, F2, AF, y[4:7])
  }
  
  else{
    y <- "numeric error"
  }
  
  return(y)
}