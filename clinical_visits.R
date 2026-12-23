library(tidyverse)

raw_clinical <- read_csv(file = "H:/bpd_registry/data/PHI/first_half_2026_new/clinic_visits.csv")

## simple formatting and dealing with vaccine data
process <- raw_clinical %>%
  mutate(across(c(dob, visit_date), mdy_hms)) %>%
  ### the next 4 lines give basic structure for beyfortus/influenza
  ## vax data 
  mutate(visit_month = month(visit_date)) %>%
  mutate(need_vax = visit_month < 5 | visit_month > 9) %>%
  mutate(visit_age = interval(dob, visit_date)/years()) %>%
  mutate(no_bey = visit_age > 2, no_flu = visit_age < 0.5) %>%
  ## fill the values with defaults of zero (interval history)
  relocate(abx_names) %>%
  mutate(across(sick_visits:systemic_steroids, ~replace_na(.x, 0))) %>%
  ## fill values with defaults of 1 (current symptoms)
  mutate(across(breathing_problems:oral_steroids, ~replace_na(.x, 1))) %>%
  ## arrange to set up for filling in treatment data
  arrange(record_id, visit_date)

filled_set <- process %>%
  group_by(record_id) %>%
  fill(resp_support:lpm) %>%
  fill(chronic_meds:phtn_meds)

## start to format for RedCap
## general method: handling in chunks starting from the end of the set
## then use relocate to stick the chunk in the beginning
## to drop the excess columns at the end
format <- filled_set %>% 
  #### PFTs #### 
  ## no pfts because pts too young
  mutate(pft_yn = 0) %>%
  relocate(pft_yn) %>%
  #### CURRENT SYMPTOMS ###
  relocate(breathing_problems,
           nighttime_problems = night_resp,
           activity_limits = activity_int,
           rescue_meds = albuterol,
           oral_steroids) %>%
  #### INTERVAL HISTORY ####
  relocate(sick_visits, 
           ed_visits = er_visits,
           admissions,
           antibiotics = abx_courses,
           antibiotics_which = abx_names,
           steroids = systemic_steroids) %>%
  mutate(antibiotics_which = replace_na(antibiotics_which, "NA")) %>%
  #### INSURANCE ####
  # insurance frame created with encounters.R script
  left_join(insurance, 
            by = c("MRN" = "MRN", "visit_date" = "insurance_date")) %>%
  relocate(starts_with("insurance_type")) %>%
  #### MEDICATIONS #####
  replace_na(list("phtn_meds" = "none")) %>%
  mutate(phtn_meds___1 = str_detect(phtn_meds, "afil"),
         phtn_meds___2 = str_detect(phtn_meds, "tan"),
         phtn_meds___3 = str_detect(phtn_meds, "prost"),
         phtn_meds___unk = 0,
         phtn_meds___na = str_detect(phtn_meds, "one")) %>%
  mutate(across(starts_with("phtn_meds_"), as.integer)) %>%
  relocate(starts_with("phtn_meds_")) %>%
  replace_na(list("chronic_meds" = "none")) %>%
  mutate(resp_meds___1 = str_detect(chronic_meds, "iur"),
         resp_meds___2 = str_detect(chronic_meds, "syst"),
         resp_meds___3 = str_detect(chronic_meds, "inhal"),
         resp_meds___4 = 0,
         resp_meds___5 = str_detect(chronic_meds, "llergy"),
         resp_meds___6 = 0,
         resp_meds___7 = str_detect(chronic_meds, "acrolide"),
         resp_meds___unk = 0,
         resp_meds___na = str_detect(chronic_meds, "one")) %>%
  mutate(across(starts_with("resp_meds_"), as.integer)) %>%
  relocate(starts_with("resp_meds_")) %>%
 #### RESPIRATORY SUPPORT ####
  ## convert to character to fill NA values
  mutate(oxygen_lpm = as.character(lpm),
         oxygen_fio2 = as.character(percentO2)) %>%
  mutate(across(starts_with("oxygen"), ~replace_na(.,"NA"))) %>%
  relocate(starts_with("oxygen")) %>%
  ## ugly duplicative way of formatting respiratory support
  mutate(resp_support___1 = str_detect(resp_support, "xyg"),
         resp_support___2 = str_detect(resp_support, "O2"),
         resp_support___3 = str_detect(resp_support, "trach"),
         ## this only works because all vent pts have trachs
         resp_support___4 = str_detect(resp_support, ";vent"),
         resp_support___5 = str_detect(resp_support, "t \\(n"),
         resp_support___6 = str_detect(resp_support, "IPP"),
         resp_support___unk = 0,
         resp_support___na = str_detect(resp_support, "None")) %>%
  mutate(across(starts_with("resp_support_"), as.integer)) %>%
  relocate(starts_with("resp_support_")) %>%
  #### VACCINE DATA ###
  ## vaccines, generally 1 = no, 2 = yes, 3 = inappropriate age, 4 = not season
  mutate(flu_shot = case_when(flu_text == "No" ~  1,
                              flu_text == "Yes" ~ 2,
             ## default to zero, not an option, to find missing values
                              .default = 0),
         ## none of our patients got synagis, which is defunct
         synagis = 1,
         beyfortus = case_when(bey_text == "No" ~  1,
                               bey_text == "Yes" ~ 2,
                               .default = 0)) %>%
  mutate(across(flu_shot:beyfortus, ~case_when(!need_vax ~ 4,
                                               .default = .x))) %>%
  ## fill in age based exclusions
  mutate(across(synagis:beyfortus, ~case_when(visit_age > 2 ~ 3,
                                              .default = .x))) %>%
  mutate(flu_shot = case_when(visit_age < 0.5 ~ 3,
                              .default = flu_shot)) %>%
  ## pneumovax-23 wasn't given to any of the over 2s
  mutate(pneumovax = case_when(visit_age > 2 ~ 1,
                               .default = 3)) %>%
  relocate(flu_shot:pneumovax) %>%
  ##### HEIGHT AND WEIGHT ####
  # Redcap requires one decimal point for heights 
 
  ## fill the unknowns, which requires transforming to a character type
  ## this little horror sets NA values to "  NA" 
  mutate(ht = format(ht, nsmall = 1)) %>%
  relocate(current_height = ht) %>%
  relocate(current_weight = wt) %>%
  ## this function will set NA values to character "NA" 
  mutate(across(starts_with("current_"), ~replace_na(as.character(.x), "UNK"))) %>%
  ## correct the NA values that format set in current_height
  mutate(current_height = case_when(current_height == "  NA" ~ "UNK",
                                    .default = current_height)) %>%
  
  
  #### AGE ####
  ## visit age variables 
  mutate(current_age_yrs = floor(visit_age), age_remainder = visit_age - current_age_yrs) %>%
  mutate(current_age_mos = floor(age_remainder * 12)) %>%
  relocate(starts_with("current_age")) %>%
  select(-age_remainder) %>%
  ### INDEXING ### 
  ## verify arrangement
  arrange(record_id, visit_date) %>%
  mutate(redcap_event_name = "outpatient_arm_1",
         redcap_repeat_instrument = "clinic_visits",
         redcap_repeat_instance = row_number()) %>%
  relocate(starts_with("redcap")) %>%
  relocate(record_id) %>%
  select(-(MRN:no_flu)) %>%
  ### COMPLETENESS ### 
  # we'll say this is complete, they didn't give any guidance on what that means
  ## going to try and enter the missing insurance later, so setting those five to incomplete
  mutate(clinic_visits_complete = case_when(is.na(insurance_type___1) ~ 1,
                                            .default = 2))

write_csv(format, file = "H:/bpd_registry/data/PHI/redcap/imports/first_half_2026_clinic_visits.csv", na = "")

