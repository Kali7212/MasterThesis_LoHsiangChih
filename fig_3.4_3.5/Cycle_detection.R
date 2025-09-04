### Create a function to detect cycle

Cycle_pop <- function(x, minpeakdistance = 3, threshold = 10^-2) {
  
  Sd <- sd(x[t_st:t_end, 8])
  if (Sd < 10^-6) {
    return("Stable Equilibrium")
  }
  
  peaks <- findpeaks(x[t_st:t_end, 8], nups = 1, ndowns = 1, minpeakdistance = minpeakdistance)
  
  peak_positions <- sort(peaks[, 2])  # Extract peak indices
  cycle_lengths <- diff(peak_positions)  # Compute cycle lengths
  
  if (length(cycle_lengths) < 2) {
    return("Unknown Periodicity")
  }
  
  # Compute coefficient of variation (CV) to measure regularity
  cv <- sd(cycle_lengths) / mean(cycle_lengths)
  
  if (cv < threshold) {
    return("Limit Cycle")
  } else {
    return("Irregular Peaks")
  }
}