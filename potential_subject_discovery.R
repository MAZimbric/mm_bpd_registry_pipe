library(tidyverse)
source("H:/medical_record_processing/src/load_dd_sheets.R")

##**INSERT PROCESS TO CREATE EMPTY DIRECTORY STRUCTURE for saving DD files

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
  ## due to issues with database updates sometimes appointments outside of the date range are included
  filter(date > as.Date("2026-06-30"))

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

## HERE WRITE OUT TO XLSX in format required for DD upload
## Run DD query to obtain Stork data 

## RETRIEVE STORK DATA GENERATED WITH DD
stork_ga <- load_dd_sheets(file_paths = file.path(workdir, make_date, "stork", "stork.csv"), mrn_file_path = file.path(workdir, make_date, "stork", "PatientInfo.csv")) %>% 
  ## only relevant data is GA expressed in total days
  select(MRN, ga_total = GESTATIONAL_AGE)

## combine subject list with stork data
stork_screening <- potential_subjects %>%
  left_join(stork_ga) 

## identify subjects with stork data indicating GA 36+
too_old <- stork_screening %>% 
  filter(ga_total >= 7*36)

## INSERT write to the screened exclusions file

## format data for manual screening process
## manual screening looks for: 
## data availability, whether there is NICU chart available
## gestational age at birth
## whether 28+ days of oxygen therapy given at birth
manual_screening <- stork_screening %>%
  ## screen out patients with stork data indicating ineligibility
  filter(!MRN %in% too_old$MRN) %>%
  ## format stork GA
  mutate(ga_weeks = floor(ga_total/7), ga_days = ga_total %% 7) %>%
  ## cut time off of birthdate and rename to standard name
  mutate(birth_date = date(DOB)) %>%
  ## calculate dol28 to use for inclusion screening
  mutate(dol28 = birth_date + 28) %>%
  ## select only the needed columns for writeout
  select(MRN, birth_date, dol28, ga_weeks, ga_days) %>%
  arrange(birth_date) %>%
  ## format for transfer to Access or Excel
  mutate(across(where(is.Date), ~format(.x, "%m/%d/%Y")))

#write_csv(manual_screening, file = "H:/bpd_registry/data/PHI/bpd_subject_identification/2026_11_16/manual_screening.csv", na = "")
