#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 2/ Clean raw data: decoding general vars from DHS



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rdhs)
library(geoutils)



# REFERENCE ---------------------------------------------------------------


#### DHS ####

countries <- dhs_countries() %>%
  select(CountryName, WHO_CountryCode, DHS_CountryCode, ISO3_CountryCode, RegionName, SubregionName)
colnames(countries) <- c("country", "admin0_code", "dhs_country", "iso3", "region", "subregion")

unique(countries$region)


#### WHO ####

data("admin0")

whoregions <- admin0 %>%
  select(who_region_code, admin0_code)
rm(admin0)



# LOOP -----------------------------------------------------------------


steps <- c(1:8)


#### Data ####

for (step in 1:8) {
  
  
  #### Get ####
  
  data <- readRDS(file = paste0("Data/All_Raw_Vax_data_", steps[step], ".Rds"))
  
  
  #### Set Variables ####
  
  information <- read.csv("Data/All_vax_available.csv")
  
  var_basic <- c("CASEID", "V000", "V001", "V002", "V005", "V006", "V007")
  var_basic_names <- c("id", "country_phase", "cluster_no", "hh_no", "weight", "int_month", "int_year")
  var_basic_dir <- data.frame(var = var_basic, name = var_basic_names)
  
  var_geo <- c("V024", "V025", "V026")
  var_geo_names <- c("geo_region", "geo_urban", "geo_place")
  var_geo_dir <- data.frame(var = var_geo, name = var_geo_names)
  
  var_hh <- c("V130", "V131", "V151", "V190", "V705", "V717")
  var_hh_names <- c("hh_religion", "hh_ethnic", "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation")
  var_hh_dir <- data.frame(var = var_hh, name = var_hh_names)
  
  var_mat <- c("V013", "V106", "V501", "V467A", "V467B", "V467C", "V467D")
  var_mat_names <- c("mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance")
  var_mat_dir <- data.frame(var = var_mat, name = var_mat_names)
  
  var_demo <- c("V201", "BORD", "B1", "B2", "B4", "B5", "B8", "H1", "M14")
  var_demo_names <- c("total_kids", "birth_order", "dob_month", "dob_year", "sex", "alive", "age", "health_card", "anc_visits")
  var_demo_dir <- data.frame(var = var_demo, name = var_demo_names)
  
  var_vax <- c("H2", "H2D", "H2M", "H2Y",
               "H0", "H0D", "H0M", "H0Y",
               "H3", "H3D", "H3M", "H3Y", "H4", "H4D", "H4M", "H4Y",
               "H5", "H5D", "H5M", "H5Y", "H6", "H6D", "H6M", "H6Y",
               "H7", "H7D", "H7M", "H7Y", "H8", "H8D", "H8M", "H8Y",
               "H9", "H9D", "H9M", "H9Y", "H9A", "H9AD", "H9AM", "H9AY",
               "H60", "H60D", "H60M", "H60Y",
               "H50", "H50D", "H50M", "H50Y", "H61", "H61D", "H61M", "H61Y", "H62", "H62D", "H62M", "H62Y", "H63", "H63D", "H63M", "H63Y",
               "H54", "H54D", "H54M", "H54Y", "H55", "H55D", "H55M", "H55Y", "H56", "H56D", "H56M", "H56Y",
               "H57", "H57D", "H57M", "H57Y", "H58", "H58D", "H58M", "H58Y", "H59", "H59D", "H59M", "H59Y",
               "H64", "H64D", "H64M", "H64Y", "H65", "H65D", "H65M", "H65Y", "H66", "H66D", "H66M", "H66Y",
               "H51", "H51D", "H51M", "H51Y", "H52", "H52D", "H52M", "H52Y", "H53", "H53D", "H53M", "H53Y")
  var_vax_names <- c("BCG", "BCG_d", "BCG_mo", "BCG_y",
                     "OPV0", "OPV0_d", "OPV0_mo", "OPV0_y",
                     "DTP1", "DTP1_d", "DTP1_mo", "DTP1_y", "OPV1", "OPV1_d", "OPV1_mo", "OPV1_y",
                     "DTP2", "DTP2_d", "DTP2_mo", "DTP2_y", "OPV2", "OPV2_d", "OPV2_mo", "OPV2_y",
                     "DTP3", "DTP3_d", "DTP3_mo", "DTP3_y", "OPV3", "OPV3_d", "OPV3_mo", "OPV3_y",
                     "MCV1", "MCV1_d", "MCV1_mo", "MCV1_y", "MCV2", "MCV2_d", "MCV2_mo", "MCV2_y",
                     "IPV1", "IPV1_d", "IPV1_mo", "IPV1_y",
                     "HepB0", "HepB0_d", "HepB0_mo", "HepB0_y", "HepB1", "HepB1_d", "HepB1_mo", "HepB1_y", "HepB2", "HepB2_d", "HepB2_mo", "HepB2_y", "HepB3", "HepB3_d", "HepB3_mo", "HepB3_y",
                     "Pneumo1", "Pneumo1_d", "Pneumo1_mo", "Pneumo1_y", "Pneumo2", "Pneumo2_d", "Pneumo2_mo", "Pneumo2_y", "Pneumo3", "Pneumo3_d", "Pneumo3_mo", "Pneumo3_y",
                     "Rota1", "Rota1_d", "Rota1_mo", "Rota1_y", "Rota2", "Rota2_d", "Rota2_mo", "Rota2_y", "Rota3", "Rota3_d", "Rota3_mo", "Rota3_y",
                     "Hib1", "Hib1_d", "Hib1_mo", "Hib1_y", "Hib2", "Hib2_d", "Hib2_mo", "Hib2_y", "Hib3", "Hib3_d", "Hib3_mo", "Hib3_y",
                     "Penta1", "Penta1_d", "Penta1_mo", "Penta1_y", "Penta2", "Penta2_d", "Penta2_mo", "Penta2_y", "Penta3", "Penta3_d", "Penta3_mo", "Penta3_y")
  var_vax_dir <- data.frame(var = var_vax, name = var_vax_names)
  
  var_non_standard <- unique(information$var[information$standard == 0])
  
  # Checks
  
  table(var_basic %in% colnames(data))
  table(var_geo %in% colnames(data))
  table(var_hh %in% colnames(data))
  table(var_mat %in% colnames(data))
  table(var_demo %in% colnames(data))
  
  table(var_vax %in% colnames(data))      # Only antigen specific vars
  table(var_non_standard %in% colnames(data)) # Only antigen specific vars
  
  
  #### Colnames ####
  
  # Renaming to easy-to-handle names
  
  for (i in 1:ncol(data)) {
    
    if(names(data)[i] %in% var_basic_dir$var) {
      names(data)[i] <- var_basic_dir$name[var_basic_dir$var == names(data)[i]]
    }
    if(names(data)[i] %in% var_geo_dir$var) {
      names(data)[i] <- var_geo_dir$name[var_geo_dir$var == names(data)[i]]
    }
    if(names(data)[i] %in% var_hh_dir$var) {
      names(data)[i] <- var_hh_dir$name[var_hh_dir$var == names(data)[i]]
    }
    if(names(data)[i] %in% var_mat_dir$var) {
      names(data)[i] <- var_mat_dir$name[var_mat_dir$var == names(data)[i]]
    }
    if(names(data)[i] %in% var_demo_dir$var) {
      names(data)[i] <- var_demo_dir$name[var_demo_dir$var == names(data)[i]]
    }
    if(names(data)[i] %in% var_vax_dir$var) {
      names(data)[i] <- var_vax_dir$name[var_vax_dir$var == names(data)[i]]
    }
  }
  
  # Set our vaccination variables of interest
  
  var_vax_names_info <- c("BCG", "OPV0", "DTP1", "OPV1", "DTP2", "OPV2", "DTP3", "OPV3",
                          "MCV1", "MCV2", "IPV1", "HepB0", "HepB1", "HepB2", "HepB3",
                          "Pneumo1", "Pneumo2", "Pneumo3", "Rota1", "Rota2", "Rota3",
                          "Hib1", "Hib2", "Hib3", "Penta1", "Penta2", "Penta3")
  var_vax_names_time <- var_vax_names[!(var_vax_names %in% var_vax_names_info)]
  
  var_non_standard_names <- unique(information$var[information$standard == 0 & information$date_info == 0])
  var_non_standard_dates <- unique(information$var[information$standard == 0 & information$date_info == 1])
  
  # Subset to the variables we have (depending on each data set - different)
  
  var_vax_names_info <- var_vax_names_info[var_vax_names_info %in% colnames(data)]
  var_vax_names_time <- var_vax_names_time[var_vax_names_time %in% colnames(data)]
  var_non_standard_names <- var_non_standard_names[var_non_standard_names %in% colnames(data)]
  var_non_standard_dates <- var_non_standard_dates[var_non_standard_dates %in% colnames(data)]
  
  # Same for socio-economic, in case some vars are picked and others aren't because missing in that survey
  
  var_geo_names <- var_geo_names[var_geo_names %in% colnames(data)]
  var_hh_names <- var_hh_names[var_hh_names %in% colnames(data)]
  var_mat_names <- var_mat_names[var_mat_names %in% colnames(data)]
  var_demo_names <- var_demo_names[var_demo_names %in% colnames(data)]
  
  
  #### General ####
  
  # Get the country
  
  data <- data %>%
    mutate(dhs_country = substr(country_phase, 1, 2))
  data <- merge(data, countries, by = "dhs_country", all.x = TRUE)
  
  # Get the region
  
  data <- merge(data, whoregions, by = "admin0_code", all.x = TRUE)
  
  # ID
  
  data <- data %>%
    mutate(cluster_no = as.numeric(cluster_no)) %>%
    mutate(hh_no = as.numeric(hh_no)) %>%
    mutate(DHSID = paste0(dhs_country, int_year, str_pad(cluster_no, 8, pad = "0")))
  
  # Time: phase and year
  # Note survey_year is the year for survey publication,
  # and int_year is interview year (interviews may span two years)
  
  data <- data %>%
    mutate(survey_year = as.numeric(survey_year)) %>%
    mutate(int_year = as.numeric(int_year)) %>%
    mutate(int_month = as.numeric(int_month)) %>%
    mutate(int_year = case_when(int_year >= 1000 ~ int_year,
                                int_year < 1000 & int_year > 10 ~ int_year+1900,
                                int_year <= 10 ~ int_year+2000)) %>%
    mutate(int_year = case_when(int_year >= 1980 & int_year <= 2025 ~ int_year,
                                int_year < 1980 | int_year > 2025 ~ NA_real_)) %>%
    mutate(survey_year = case_when(survey_year >= 1000 ~ survey_year,
                                   survey_year < 1000 & survey_year > 10 ~ survey_year+1900,
                                   survey_year <= 10 ~ survey_year+2000)) %>%
    mutate(survey_year = case_when(survey_year >= 1980 & survey_year <= 2025 ~ survey_year,
                                   survey_year < 1980 | survey_year > 2025 ~ NA_real_)) %>%
    mutate(phase = as.numeric(substr(country_phase, 3, 3)))
  
  # Class of vars: demographic and then others
  
  data <- data %>%
    mutate_at(var_geo_names, list( ~ as.numeric(.))) %>%
    mutate_at(var_hh_names, list( ~ as.numeric(.))) %>%
    mutate_at(var_mat_names, list( ~ as.numeric(.))) %>%
    mutate_at(var_demo_names, list( ~ as.numeric(.))) %>%
    mutate_at(var_vax_names_info, list( ~ as.numeric(.))) %>%
    mutate_at(var_vax_names_time, list( ~ as.numeric(.))) %>%
    mutate_at(var_non_standard_names, list( ~ as.numeric(.))) %>%
    mutate_at(var_non_standard_dates, list( ~ as.numeric(.)))
  
  
  #### Decoding ####
  
  ## All vaccination vars to binary
  
  data <- data %>%
    mutate_at(c(var_vax_names_info, var_non_standard_names),
              list( ~ case_when(. == 0 ~ 0,
                                . == 1 | . == 2 | . == 3 ~ 1,
                                . > 3 ~ NA_real_)))
  
  ## Demographic and socio-economic: if present, decode / if not, create NA
  
  # Geo
  
  if ("geo_region" %in% colnames(data)) {
    data <- data
  } else {
    data <- data %>% mutate(geo_region = NA)
  }
  
  if ("geo_urban" %in% colnames(data)) {
    data <- data %>% mutate(geo_urban = factor(geo_urban, levels = c(1, 2),
                                               labels = c("Urban", "Rural")))
  } else {
    data <- data %>% mutate(geo_urban = NA)
  }
  
  if ("geo_place" %in% colnames(data)) {
    data <- data %>% mutate(geo_place = factor(geo_place, levels = c(0, 1, 2, 3),
                                               labels = c("Capital/City", "SmallCity", "Town", "Countryside")))
  } else {
    data <- data %>% mutate(geo_place = NA)
  }
  
  # HH
  
  if ("hh_religion" %in% colnames(data)) {
    data <- data
  } else {
    data <- data %>% mutate(hh_religion = NA)
  }
  
  if ("hh_ethnic" %in% colnames(data)) {
    data <- data
  } else {
    data <- data %>% mutate(hh_ethnic = NA)
  }
  
  if ("hh_sex_head" %in% colnames(data)) {
    data <- data %>% mutate(hh_sex_head = factor(hh_sex_head, levels = c(1, 2),
                                                 labels = c("Male", "Female")))
  } else {
    data <- data %>% mutate(hh_sex_head = NA)
  }
  
  if ("hh_wealth" %in% colnames(data)) {
    data <- data %>% mutate(hh_wealth = factor(hh_wealth, levels = c(1:5),
                                               labels = c("Poorest", "Poor", "Middle", "Richer", "Richest")))
  } else {
    data <- data %>% mutate(hh_wealth = NA)
  }
  
  if ("hh_husband_ocu" %in% colnames(data)) {
    data <- data %>%
      mutate(hh_husband_ocu = case_when(hh_husband_ocu == 0 ~ 0,
                                        hh_husband_ocu == 1 | hh_husband_ocu == 2 | hh_husband_ocu == 3 ~ 1,
                                        hh_husband_ocu == 4 | hh_husband_ocu == 5 ~ 2,
                                        hh_husband_ocu == 6 | hh_husband_ocu == 7 ~ 3,
                                        hh_husband_ocu == 8 | hh_husband_ocu == 9 ~ 4,
                                        hh_husband_ocu > 9 ~ NA_real_)) %>%
      mutate(hh_husband_ocu = factor(hh_husband_ocu, levels = c(0:4),
                                     labels = c("NoWork", "Professional/Managerial/Clerical/Sales",
                                                "Agricultural", "Household/Services", "ManualWork")))
  } else {
    data <- data %>% mutate(hh_husband_ocu = NA)
  }
  
  if ("hh_occupation" %in% colnames(data)) {
    data <- data %>%
      mutate(hh_occupation = case_when(hh_occupation == 0 ~ 0,
                                        hh_occupation == 1 | hh_occupation == 2 | hh_occupation == 3 ~ 1,
                                        hh_occupation == 4 | hh_occupation == 5 ~ 2,
                                        hh_occupation == 6 | hh_occupation == 7 ~ 3,
                                        hh_occupation == 8 | hh_occupation == 9 ~ 4,
                                        hh_occupation > 9 ~ NA_real_)) %>%
      mutate(hh_occupation = factor(hh_occupation, levels = c(0:4),
                                     labels = c("NoWork", "Professional/Managerial/Clerical/Sales",
                                                "Agricultural", "Household/Services", "ManualWork")))
  } else {
    data <- data %>% mutate(hh_occupation = NA)
  }
  
  # MAT
  
  if ("mat_age" %in% colnames(data)) {
    data <- data %>% mutate(mat_age = factor(mat_age, levels = c(1:7),
                                             labels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")))
  } else {
    data <- data %>% mutate(mat_age = NA)
  }
  
  if ("mat_education" %in% colnames(data)) {
    data <- data %>% mutate(mat_education = factor(mat_education, levels = c(0:3),
                                                   labels = c("None", "Primary", "Secondary", "Higher")))
  } else {
    data <- data %>% mutate(mat_education = NA)
  }
  
  if ("mat_marriage" %in% colnames(data)) {
    data <- data %>%
      mutate(mat_marriage = case_when(mat_marriage == 0 ~ 0,
                                 mat_marriage == 1 | mat_marriage == 2 ~ 1,
                                 mat_marriage == 3 | mat_marriage == 4 | mat_marriage == 5 ~ 2,
                                 mat_marriage > 5 ~ NA_real_)) %>%
      mutate(mat_marriage = factor(mat_marriage, levels = c(0:2),
                                   labels = c("NotMarried", "Married/LivingTogether", "Widow/Divorced/NotLivingTogether")))
  } else {
    data <- data %>% mutate(mat_marriage = NA)
  }
  
  if ("mat_hc_know" %in% colnames(data)) {
    data <- data %>% mutate(mat_hc_know = factor(mat_hc_know, levels = c(0:2),
                                                 labels = c("NoProblem", "BigProblem", "NotBigProblem")))
  } else {
    data <- data %>% mutate(mat_hc_know = NA)
  }
  
  if ("mat_hc_permit" %in% colnames(data)) {
    data <- data %>% mutate(mat_hc_permit = factor(mat_hc_permit, levels = c(0:2),
                                                  labels = c("NoProblem", "BigProblem", "NotBigProblem")))
  } else {
    data <- data %>% mutate(mat_hc_permit = NA)
  }
  
  if ("mat_hc_money" %in% colnames(data)) {
    data <- data %>% mutate(mat_hc_money = factor(mat_hc_money, levels = c(0:2),
                                                  labels = c("NoProblem", "BigProblem", "NotBigProblem")))
  } else {
    data <- data %>% mutate(mat_hc_money = NA)
  }
  
  if ("mat_hc_distance" %in% colnames(data)) {
    data <- data %>% mutate(mat_hc_distance = factor(mat_hc_distance, levels = c(0:2),
                                                    labels = c("NoProblem", "BigProblem", "NotBigProblem")))
  } else {
    data <- data %>% mutate(mat_hc_distance = NA)
  }
  
  # DEMO
  
  data <- data %>%
    mutate(birth_order = case_when(birth_order < 5 ~ birth_order,
                                   birth_order >= 5 ~ 5)) %>%
    mutate(birth_order = as.factor(birth_order)) %>%
    mutate(sex = factor(sex, levels = c(1, 2), labels = c("Male", "Female"))) %>%
    mutate(alive = factor(alive, levels = c(0, 1), labels = c("No", "Yes"))) %>%
    mutate(health_card = factor(health_card, levels = c(0:2), labels = c("No", "Yes-Seen", "Yes-NotSeen"))) %>%
    mutate(anc_visits = as.factor(anc_visits))

  
  #### Reorder ####
  
  names(data)
  
  data <- data %>%
    select("phase", "survey_year", "int_year", "int_month", "DHSID", "cluster_no", "hh_no", "id", "weight",
           "country_phase", "dhs_country", "iso3", "country", "region", "subregion", "who_region_code",
           "geo_region", "geo_urban", "geo_place",
           "hh_religion", "hh_ethnic", "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation",
           "mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance",
           "total_kids", "birth_order", "dob_month", "dob_year", "sex", "alive", "age", "health_card",
           all_of(c(var_vax_names_info, var_vax_names_time,
                    var_non_standard_names, var_non_standard_dates)))
  
  names(data)
  
  
  #### Save ####
  
  
  saveRDS(data, file = paste0("Data/Clean_vax_data_", steps[step], ".Rds")) 
  
  
}
