### Create a function to determine cycle length

Cycle_len <- function(x, minpeakdistance = 3, threshold = 10^-2) {

  peaks <- findpeaks(x[t_st:t_end, 8], nups = 1, ndowns = 1, minpeakdistance = minpeakdistance)
  peak_positions <- sort(peaks[, 2])  # Extract peak indices
  cycle_lengths <- diff(peak_positions)  # Compute cycle lengths
  mean_c_len <- round(mean(cycle_lengths) * time_by, 0)
  return(mean_c_len)
}