## formatting outpatient demographics data into the BPD registry RedCap format
library(tidyverse)
## load data exported from Access
access_dat_raw <- read_csv(file = "H:/bpd_registry/data/PHI/first_half_2026_new/outpatient_demographics_skeleton.csv")

source("H:/bpd_registry/src/demographics_cleaning.R")

##helper
effective_fio2 <- function(wt, flow, o2){
  effective <- 0.21 + (flow* 1000/wt* (o2-.21))
  return(effective)
}

dat <- access_dat_raw %>%
  mutate(across(c("dob", "nicu_discharge"), mdy_hms)) %>%
  ##calculate discharge variables
  mutate(discharge_age = interval(dob,nicu_discharge)) %>%
  mutate(discharge_age_yrs = floor(discharge_age/years()),
         remainder = floor(discharge_age/days()
                           - discharge_age_yrs*365)) %>%
  mutate(discharge_age_mos = floor(remainder/30), 
         discharge_age_days = remainder %% 30) %>%
  select(-discharge_age, -remainder) %>%
  ## classification of nasal cannula pts
  mutate(calc_o2 = effective_fio2(timepoint_wt, timepoint_flow, timepoint_fio2)) %>%
  mutate(bpd_severity = case_when(timepoint_flow > 2 ~ 3,
                                  timepoint_flow <=2 & calc_o2 >= .3 ~ 3,
                                  timepoint_flow <= 2 & calc_o2 < .3 ~ 2,
                                  .default = severity_rating)) %>%
  mutate(oligohydramnios = case_when(oligohydramnios == "No" ~ 1,
                                    oligohydramnios == "Yes" ~ 2,
                                    .default = 3),
         ivf = case_when(ivf == "No" ~ 1,
                                     ivf == "Yes" ~ 2,
                                     .default = 3),
         out_del_method = case_when(delivery_method == "vaginal" ~ 1,
                                    delivery_method == "caesarean" ~ 2,
                                    .default = 3),
         rsv_vac_dur_preg = case_when(rsv_prenatal == "No" ~ 1,
                                      rsv_prenatal == "Yes" ~ 2,
                                      .default = 3))%>%
  mutate(iude___4 = as.numeric(!is.na(other_drugs)),
         pda = case_when(pda == "Unclosed" ~ 1,
                         pda == "Medication" ~ 3,
                         pda == "Procedure" ~ 4,
                         .default = 2),
         pulm_htn = case_when(!is.na(ph_after_36) ~ 2,
                              .default = 1),
         heart_disease = as.numeric(!is.na(cyanotic_hd))+1,
         syndrome = as.numeric(!is.na(congenital_conditions))+1,
         csf_shunt = shunt + 1) %>%
  left_join(cleaned_demo, by = c("MRN" = "MRN"))



#redcap format
redcap <- dat %>% 
  select(record_id,
         out_gender,
         starts_with("race"),
         ethnicity,
         res_zip,
    out_ga = ga_weeks, 
         ga_days,
         bw_ab55ee = birth_weight,
         multiple_gestation = multiplicity,
         oligohydramnios,
         ivf,
         out_del_method,
         iude___1 = tobacco,
         iude___2 = ecig,
         iude___3 = marijuana,
         iude___4,
         iude_other = other_drugs,
         rsv_vac_dur_preg,
         discharge_age_yrs,
         discharge_age_mos,
         discharge_age_days,
         bpd_severity,
         csf_shunt,
         pda,
         pulm_htn, 
         heart_disease,
         heart_disease_type = cyanotic_hd,
         syndrome,
         syndrome_type = congenital_conditions) %>%
  mutate(out_bpd_id = record_id,
         out_center = 22, 
         redcap_event_name = "outpatient_arm_1",
         form_year = 26,
         # 2 = pulmonology
         provider = 2,
         outpatient_demographics_complete = 2) %>%
  relocate(redcap_event_name, .after = record_id) %>%
  relocate(out_center, .after = redcap_event_name) %>%
  relocate(out_bpd_id, .after = out_center) %>%
  relocate(form_year, .after = out_bpd_id) %>%
  relocate(provider, .after = form_year) %>%
  relocate(race___2, .after = race___1) %>%
  relocate(race___4, .after = race___3) %>%
  relocate(race___6, .after = race___5) %>%
  arrange(record_id)

# write_csv(redcap, file = "H:/bpd_registry/data/PHI/redcap/imports/outpatient_demographics_firsthalf2026.csv", na = "")
