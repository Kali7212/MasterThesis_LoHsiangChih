### Invade ability (only True/False, no IGR value)

Invasion_test <- function(x){
  dif <- x[nrow(x),9] - x[1,9]
  result <- ifelse(dif > 0, "Invade", "Extinct")
  return(result)
}
