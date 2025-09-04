#### Population Model



Population_model <- function(times, state, parms) {
  with(as.list(c(state, parms)), {
    mF2_igp <- mF2 * (eF1 * aF1F2 * F1 + eM1 * aM1F2 * M1 + eM2 * aM2F2 * M2 + aF2 * R) / (aF1F2 * F1 + aM1F2 * M1 + aM2F2 * M2 + aF2 * R)
    dF2_igp <- dF2 * (aF1F2 * F1 + aM1F2 * M1 + aM2F2 * M2 + aF2 * R) / (iF1 * aF1F2 * F1 + iM1 * aM1F2 * M1 + iM2 * aM2F2 * M2 + aF2 * R)
    
    dF1_dt = rF * R * AF - mF1 * aF1 * F1 * R - aF1F2 * F1 * F2 - dF1 * F1
    dF2_dt = mF1 * aF1 * F1 * R - mF2_igp * aF2 * F2 * R - dF2_igp * F2
    dAF_dt = mF2_igp * aF2 * F2 * R - dAF * AF
    dM1_dt = rM * R * AM - mM1 * aM1 * M1 * R - aM1F2 * F2 * M1 - dM1 * M1
    dM2_dt = mM1 * aM1 * M1 * R - mM2 * aM2 * M2 * R - aM2F2 * F2 * M2 - dM2 * M2
    dAM_dt = mM2 * aM2 * R * M2 - dAM * AM
    dR_dt = rR * R * (1 - (R / K)) - aF1 * F1 * R - aF2 * F2 * R - aM1 * M1 * R - aM2 * M2 * R
    return(list(c(dF1_dt, dF2_dt, dAF_dt, dM1_dt, dM2_dt, dAM_dt, dR_dt)))
  })
}