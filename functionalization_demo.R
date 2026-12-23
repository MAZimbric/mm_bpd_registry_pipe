
demo_visits <- function(start_date){
library(tidyverse)
source("H:/medical_record_processing/src/load_dd_sheets.R")

##**INSERT PROCESS TO CREATE EMPTY DIRECTORY STRUCTURE for saving DD files
range_start <- lubridate::parse_date_time(start_date, orders = c("ymd", "mdy"))

## PLACEHOLDER DATA FOR DIRECTORY STRUCTURE
workdir <- "H:/bpd_registry/data/PHI/bpd_subject_identification"
make_date <- "2026_11_16"

## loads sheet and links MRN to rows
## also including any other fields in PatientInfo
properties_raw <- load_dd_sheets(file_paths = file.path(workdir, make_date, "visits", "EncounterProperties.csv"), mrn_file_path = file.path(workdir, make_date, "visits", "PatientInfo.csv"))

### previously assigned registry ids
registryids <- read_csv(file = "H:/bpd_registry/data/PHI/new_ids.csv")
### previously screened patients
screened_out <- read_csv(file = "H:/bpd_registry/data/PHI/screened_exclusions.csv") %>% 
  ## if outpatient == TRUE, doesn't qualify for the outpatient registry
  filter(outpatient)

## get "good" appointments
appts <- properties_raw %>%
  ## process dates
  mutate(date = mdy_hm(AdmitDate), DOB = mdy_hm(DOB)) %>%
  ## filter only visits with top-level clinician (not pharmacy/RT/PT etc)
  ## NB: role names may change! 
  filter(VisitProviderRole %in% c("Physician", "Resident", "Clinician")) %>%
  ## filter only visits that haven't *not happened* yet
  ## NB: these are case/format sensitive, included spelling variant in case but may change
  filter(!AppointmentStatusName %in% c("Cancelled", "Canceled", "No Show")) %>%
  ## due to issues with database updates, sometimes appointments outside of the date range are included
  filter(date >= range_start)

### TAKE APPOINTMENT LIST and IDENTIFY POTENTIAL SUBJECTS
potential_subjects <- appts %>%
  ## remove previously identified subjects and previously screened subjects
  filter(!MRN %in% registryids$MRN) %>%
  filter(!MRN %in% screened_out$MRN) %>%
  ## OPTIONAL: filter by age at appointment
  ## calculate age at the appointment
  mutate(age = interval(DOB, date)/years()) %>%
  filter(age < 2) %>%
  ## select potential screening variables
  select(MRN, DOB, date, age, provider = VisitProviderName, visit_type = AppointmentVisitTypeName, location = EffectiveDepartmentName) %>%
  ## identify the first appointment per patient
  group_by(MRN) %>%
  slice_min(date) %>%
  arrange(date)

## GET A LIST OF MRNS for DD COHORT
screening_MRN <- potential_subjects %>%
  select(MRN)

openxlsx::write.xlsx(screening_MRN, file.path(workdir, make_date, "cohort_gen_demo.xlsx"))
}


demo_visits_interactive <- function(start_date = readline(prompt = "Enter search start date")){
  library(tidyverse)
  source("H:/medical_record_processing/src/load_dd_sheets.R")
  
  ##**INSERT PROCESS TO CREATE EMPTY DIRECTORY STRUCTURE for saving DD files
  range_start <- lubridate::parse_date_time(start_date, orders = c("ymd", "mdy"))
  
  ## PLACEHOLDER DATA FOR DIRECTORY STRUCTURE
  workdir <- "H:/bpd_registry/data/PHI/bpd_subject_identification"
  make_date <- "2026_11_16"
  
  ## loads sheet and links MRN to rows
  ## also including any other fields in PatientInfo
  properties_raw <- load_dd_sheets(file_paths = file.path(workdir, make_date, "visits", "EncounterProperties.csv"), mrn_file_path = file.path(workdir, make_date, "visits", "PatientInfo.csv"))
  
  ### previously assigned registry ids
  registryids <- read_csv(file = "H:/bpd_registry/data/PHI/new_ids.csv")
  ### previously screened patients
  screened_out <- read_csv(file = "H:/bpd_registry/data/PHI/screened_exclusions.csv") %>% 
    ## if outpatient == TRUE, doesn't qualify for the outpatient registry
    filter(outpatient)
  
  ## get "good" appointments
  appts <- properties_raw %>%
    ## process dates
    mutate(date = mdy_hm(AdmitDate), DOB = mdy_hm(DOB)) %>%
    ## filter only visits with top-level clinician (not pharmacy/RT/PT etc)
    ## NB: role names may change! 
    filter(VisitProviderRole %in% c("Physician", "Resident", "Clinician")) %>%
    ## filter only visits that haven't *not happened* yet
    ## NB: these are case/format sensitive, included spelling variant in case but may change
    filter(!AppointmentStatusName %in% c("Cancelled", "Canceled", "No Show")) %>%
    ## due to issues with database updates, sometimes appointments outside of the date range are included
    filter(date >= range_start)
  
  ### TAKE APPOINTMENT LIST and IDENTIFY POTENTIAL SUBJECTS
  potential_subjects <- appts %>%
    ## remove previously identified subjects and previously screened subjects
    filter(!MRN %in% registryids$MRN) %>%
    filter(!MRN %in% screened_out$MRN) %>%
    ## OPTIONAL: filter by age at appointment
    ## calculate age at the appointment
    mutate(age = interval(DOB, date)/years()) %>%
    filter(age < 2) %>%
    ## select potential screening variables
    select(MRN, DOB, date, age, provider = VisitProviderName, visit_type = AppointmentVisitTypeName, location = EffectiveDepartmentName) %>%
    ## identify the first appointment per patient
    group_by(MRN) %>%
    slice_min(date) %>%
    arrange(date)
  
  ## GET A LIST OF MRNS for DD COHORT
  screening_MRN <- potential_subjects %>%
    select(MRN)
  
  openxlsx::write.xlsx(screening_MRN, file.path(workdir, make_date, "cohort_gen_interactive_demo.xlsx"))
}

