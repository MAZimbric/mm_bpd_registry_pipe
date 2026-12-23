library(tidyverse)
library(lubridate)

pma <- function(weeks, dob, gest_weeks, gest_days){
  pma_day <- dob + days((weeks - gest_weeks - 1)*7) + days(7 - gest_days)
  return(pma_day)
}

## want to take in DOB and gestational age and spit out the 5 study timepoints
## as dates: 7 DOL, 28 DOL, 36 weeks PMA, 44 weeks PMA, 50 weeks PMA

calculate_timepoint_dates <- function(dob, gest_weeks, gest_days){
  dol_7 <- dob + days(7)
  dol_28 <- dob + days(28)
  dol_56 <- dob + days(56)
  timepoint_weeks <- c(36, 44, 50)
  
  new_pma_dates <- pma(timepoint_weeks, dob, gest_weeks, gest_days)
  new_dates <- c(dol_7, dol_28, new_pma_dates, dol_56)
  names(new_dates) <- c("dol_7", "dol_28", "pma36", "pma44", "pma50", "dol_56")
  return(new_dates)
}

bubble_around_date <- function(date, bubble = 7){
  new_dates <- c(date - bubble, date + bubble)
  return(new_dates)
}
