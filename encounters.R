library(tidyverse)
source("H:/medical_record_processing/src/load_dd_sheets.R")

## EncountersAll
all_raw <- load_dd_sheets("H:/bpd_registry/data/PHI/first_half_2026_new/EncounterAll.csv", mrn_file_path = "H:/bpd_registry/data/PHI/first_half_2026_new/PatientInfo.csv")
## EncountersProperties
properties_raw <- load_dd_sheets("H:/bpd_registry/data/PHI/first_half_2026_new/EncounterProperties.csv", mrn_file_path = "H:/bpd_registry/data/PHI/first_half_2026_new/PatientInfo.csv")

registryids <- read_csv(file = "H:/bpd_registry/data/PHI/new_ids.csv")
dept <- read_csv(file = "H:/bpd_registry/data/department_classifier.csv")
## clean "all" data
all <- all_raw %>%
  mutate(across(c(AdmitDate, DischargeDate), mdy_hm)) %>%
  select(-ends_with("PlanName"), -Zip5)


encounters <- properties_raw %>%
  left_join(registryids) %>%
  select(-AdmitDate, -DischargeDate) %>%
  left_join(all, by = c("MRN" = "MRN", "EncounterID" = "EncounterID")) %>%
  left_join(dept, by = c("EffectiveDepartmentName" = "dept_name")) %>%
  filter(!is.na(dept_cat)) %>%
  filter(dept_cat == "pulm") %>%
  filter(!PatientClassName %in% c("Cancelled", "Canceled") & !AppointmentStatusName %in% c("Cancelled", "Canceled"))

appt_only_data <- encounters %>%
  select(record_id, MRN, EncounterID, date = AdmitDate, dept = EffectiveDepartmentName, dept_cat, provider = VisitProviderName, visit_cat = EncounterTypeName, visit_desc = AppointmentVisitTypeName, DischargeDate, Zip5, ends_with("PlanType")) %>%
  mutate(check_time = interval(date, DischargeDate)/days()) %>%
  filter(!is.na(date)) %>%
  filter(visit_cat %in% c("Virtual Visit", "Appointment", "Office Visit")) %>%
  select(-EncounterID) %>%
  unique() %>%
  arrange(record_id, date) %>%
  filter(!is.na(record_id)) %>%
  group_by(record_id, MRN, date)


insurance <- appt_only_data %>%
  select(ends_with("PlanType")) %>%
  pivot_longer(cols = ends_with("PlanType")) %>%
  select(-name) %>%
  unique() %>%
  filter(!is.na(value)) %>%
  mutate(true = TRUE) %>%
  pivot_wider(names_from = value, values_from = true, values_fill = FALSE) %>%
  mutate(insurance_date = date(date)) %>%
  ungroup() %>%
  select(MRN, insurance_date, 
         insurance_type___1	= `Private Insurance`,
         insurance_type___2	= Medicaid,
         insurance_type___3 = `Other Governmental Insurance`,
         insurance_type___4 = Other) %>%
  mutate(across(starts_with("insurance_type"), as.integer))

### all insurance information for filling in
all_ins <- encounters %>%
  select(MRN, AdmitDate, ends_with("Type"))

first_appt <- appt_only_data %>%
  select(MRN, date, dept) %>%
  group_by(MRN) %>%
  slice_min(date) %>%
  unique()

total_appts <- appt_only_data %>%
  select() %>%
  unique() %>%
  ungroup() %>%
  group_by(record_id) %>%
  summarize(annual_appts = n()) 

appt_print <- appt_only_data %>%
  select(record_id, MRN, date, dept, provider, visit_desc, check_time) %>%
  unique() %>%
  left_join(insurance) %>%
  mutate(date = format(date, "%m/%d/%Y"))

### how many clinic visits in neonatology/pulm do our registry pts have 
### total and annual
appt_counting <- appt_only_data %>%
  mutate(year = year(date)) %>%
  group_by(MRN, dept_cat, year) %>%
  summarize(annual_appts = n()) %>%
  pivot_wider(values_from = annual_appts, 
              names_from = year, values_fill = 0) %>%
  relocate(`2025`, .after = `2024`) %>%
  relocate(`2026`, .after = `2025`) %>%
  left_join(total_appts) %>%
  left_join(mutate(registry, MRN = as.numeric(MRN))) %>%
  relocate(registry_id) %>%
  arrange(registry_id, dept_cat) 

only_2026_appts <- appt_counting %>%
  select(registry_id, MRN, `2026`, total_appts) %>%
  filter(`2026` > 0) %>%
  group_by(registry_id, MRN) %>%
  summarize(across(`2026`:total_appts, sum)) %>%
  mutate(percent_covered  = round(`2026`/total_appts*100, 3)) 


appts_of_2026_pts <- appt_counting %>%
  filter(MRN %in% only_2026_appts$MRN) %>%
  ungroup() %>%
  select(`2016`:total_appts) %>%
  summarise_all(sum) %>%
  pivot_longer(cols = `2016`:total_appts)

outpatient_arm <- raw_redcap %>%
  filter(redcap_event_name == "outpatient_arm_1") %>%
  filter(is.na(redcap_repeat_instrument)) %>%
  filter(record_id %in% firsts_2026$registry_id) %>%
  map(~.x) %>%
  discard(~all(is.na(.x))) %>%
  map_df(~.x) %>%
  select(record_id, outpatient_demographics_complete)
  

firsts_2026 <- first_appt %>%
  filter(MRN %in% only_2026_appts$MRN) %>%
  left_join(mutate(registry, MRN = as.numeric(MRN))) %>%
  relocate(registry_id) %>%
  arrange(registry_id) %>%
  mutate(date = format(date, format = "%m/%d/%Y")) %>%
  left_join(mutate(outpatient_arm, record_id = as.character(record_id)), by = c("registry_id" = "record_id"))

