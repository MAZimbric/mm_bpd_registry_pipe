library(tidyverse)
library(lubridate)
source("H:/medical_record_processing/src/load_dd_sheets.R")

file.names = list("mrns" = "H:/bpd_registry/data/PHI/bpd_subject_identification/2026_11_16/stork/PatientInfo.csv",
                  "stork" = "H:/bpd_registry/data/PHI/bpd_subject_identification/2026_11_16/stork/stork.csv")


### load and process stork data
raw_stork <- load_dd_sheets(file_paths = file.names[["stork"]], mrn_file_path = file.names[["mrns"]]) 

stork <- raw_stork %>%
  ##clean out the "unknown" values in the birth weights
  mutate(birth_weight = 
           case_when(str_detect(BIRTH_WEIGHT, "[:alpha:]") ~ NA,
                        .default = round(as.numeric(BIRTH_WEIGHT), 0))) %>%
  mutate(delivery_method = 
           case_when(str_detect(DELIVERY_TYPE, "^V") ~ "vaginal",
                     str_detect(DELIVERY_TYPE, "^C") ~ "caesarean",
                     .default = "other")
         ) %>%
  select(MRN, ga_total = GESTATIONAL_AGE, birth_weight, delivery_method)

 write_csv(stork, file = "H:/bpd_registry/data/PHI/first_half_2026_new/processed_stork.csv", na = "")
 