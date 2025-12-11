#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 2/ Clean raw data: final dataset for analysis with zero-dose and undervacc status



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(matrixStats)
library(lubridate)  # make_date



# DATA --------------------------------------------------------------------


# Read data from previous step

vaxdata <- readRDS(file = "Data/Analysis_FirstDataset_BasicVaxIndicators.Rds")



# EXTRA VAX INDICATORS ---------------------------------------------------


# Creating individual-level indicatora


#### DOB and age at survey ####

# DOB

# To create a date, use 15th of each month as approx - for both dates

vaxdata <- vaxdata %>%
  mutate(dob_year = case_when(dob_year <= 10 ~ dob_year+2000,
                              dob_year > 10 & dob_year < 1000 ~ dob_year+1900,
                              dob_year >= 1000 & dob_year <= 2022 ~ dob_year,
                              dob_year > 2022 ~ NA_real_)) %>%
  mutate(dob = make_date(dob_year, dob_month, 15))

# Getting year at which each kid is 12, 24, 36, 48 mos

vaxdata <- vaxdata %>%
  mutate(date_12 = as.Date(365*1 + dob)) %>%
  mutate(date_24 = as.Date(365*2 + dob)) %>%
  mutate(date_36 = as.Date(365*3 + dob)) %>%
  mutate(date_48 = as.Date(365*4 + dob)) %>%
  mutate(year_12 = as.numeric(format(date_12, '%Y'))) %>%
  mutate(year_24 = as.numeric(format(date_24, '%Y'))) %>%
  mutate(year_36 = as.numeric(format(date_36, '%Y'))) %>%
  mutate(year_48 = as.numeric(format(date_48, '%Y')))


#### Vaccination age ####

# Lists of vars

vars_list <- list(vax = c("bcg", "dtp1", "dtp2", "dtp3", "dtp4",
                          "opv0", "opv1", "opv2", "opv3", "opv4",
                          "ipv1", "ipv2", "mcv1", "mcv2",
                          "hepB0", "hepB1", "hepB2", "hepB3",
                          "hib1", "hib2", "hib3",
                          "pneumo1", "pneumo2", "pneumo3",
                          "rota1", "rota2", "rota3"),
                  yea = c("bcg_year", "dtp1_year", "dtp2_year", "dtp3_year", "dtp4_year",
                          "opv0_year", "opv1_year", "opv2_year", "opv3_year", "opv4_year",
                          "ipv1_year", "ipv2_year", "mcv1_year", "mcv2_year",
                          "hepB0_year", "hepB1_year", "hepB2_year", "hepB3_year",
                          "hib1_year", "hib2_year", "hib3_year",
                          "pneumo1_year", "pneumo2_year", "pneumo3_year",
                          "rota1_year", "rota2_year", "rota3_year"),
                  mon = c("bcg_month", "dtp1_month", "dtp2_month", "dtp3_month", "dtp4_month",
                          "opv0_month", "opv1_month", "opv2_month", "opv3_month", "opv4_month",
                          "ipv1_month", "ipv2_month", "mcv1_month", "mcv2_month",
                          "hepB0_month", "hepB1_month", "hepB2_month", "hepB3_month",
                          "hib1_month", "hib2_month", "hib3_month",
                          "pneumo1_month", "pneumo2_month", "pneumo3_month",
                          "rota1_month", "rota2_month", "rota3_month"),
                  day = c("bcg_day", "dtp1_day", "dtp2_day", "dtp3_day", "dtp4_day",
                          "opv0_day", "opv1_day", "opv2_day", "opv3_day", "opv4_day",
                          "ipv1_day", "ipv2_day", "mcv1_day", "mcv2_day",
                          "hepB0_day", "hepB1_day", "hepB2_day", "hepB3_day",
                          "hib1_day", "hib2_day", "hib3_day",
                          "pneumo1_day", "pneumo2_day", "pneumo3_day",
                          "rota1_day", "rota2_day", "rota3_day"),
                  dat = c("date_bcg", "date_dtp1", "date_dtp2", "date_dtp3", "date_dtp4",
                          "date_opv0", "date_opv1", "date_opv2", "date_opv3", "date_opv4",
                          "date_ipv1", "date_ipv2", "date_mcv1", "date_mcv2",
                          "date_hepB0", "date_hepB1", "date_hepB2", "date_hepB3",
                          "date_hib1", "date_hib2", "date_hib3",
                          "date_pneumo1", "date_pneumo2", "date_pneumo3",
                          "date_rota1", "date_rota2", "date_rota3"),
                  age = c("age_bcg", "age_dtp1", "age_dtp2", "age_dtp3", "age_dtp4",
                          "age_opv0", "age_opv1", "age_opv2", "age_opv3", "age_opv4",
                          "age_ipv1", "age_ipv2", "age_mcv1", "age_mcv2",
                          "age_hepB0", "age_hepB1", "age_hepB2", "age_hepB3",
                          "age_hib1", "age_hib2", "age_hib3",
                          "age_pneumo1", "age_pneumo2", "age_pneumo3",
                          "age_rota1", "age_rota2", "age_rota3"))

# Doing this in a loop

for (vaccine in 1:27) {
  
  number_cols <- dim(vaxdata)[2]
  
  # Correcting the year
  
  vaxdata <- vaxdata %>%
    mutate_at(vars_list[[2]][vaccine],
              list( ~ case_when(. <= 22 ~ .+2000,
                                . > 22 & . < 80 ~ NA_real_,
                                . >= 80 & . < 1900 ~ .+1900,
                                . >= 1900 & . <= 2022 ~ .,
                                . > 2022 ~ NA_real_)))
  
  # Correcting the month
  
  vaxdata <- vaxdata %>%
    mutate_at(vars_list[[3]][vaccine],
              list( ~ case_when(. <= 0 ~ NA_real_,
                                . > 0 & . <= 12 ~ .,
                                . > 12 ~ NA_real_)))
  
  # Correcting the day
  
  vaxdata <- vaxdata %>%
    mutate_at(vars_list[[4]][vaccine],
              list( ~ case_when(. <= 0 ~ NA_real_,
                                . > 0 & . <= 31 ~ .,
                                . > 31 ~ NA_real_)))
  
  # Calculating date of vaccination and age at vax
  
  date <- make_date(vaxdata[,vars_list[[2]][vaccine]], vaxdata[,vars_list[[3]][vaccine]], vaxdata[,vars_list[[4]][vaccine]])
  age <- round(as.numeric(date - vaxdata$dob)/7, digits = 0) # Calc age, by default in days, and transform to weeks
  age[age < -2] <- NA # If age is "negative" (allow 2 we error), put NA
  
  # Adding to main database
  
  vaxdata <- cbind(vaxdata, date)
  vaxdata <- cbind(vaxdata, age)
  
  # Changing colnames
  
  colnames(vaxdata)[number_cols+1] <- paste0(vars_list[[5]][vaccine])
  colnames(vaxdata)[number_cols+2] <- paste0(vars_list[[6]][vaccine])
  
}

rm(vaccine, number_cols, age, date)


#### Vax-by-age indicators ####

# Individual vaccines' indicators with consistent var naming
# Individual vaccines' "vaccinated-at-age" indicators:
# for each vaccine, if kid was vaccinated at each "age-step": 12/24/36/48 mos

vars_more <- list(vax = c("bcg", "dtp1", "dtp2", "dtp3", "dtp4",
                          "opv0", "opv1", "opv2", "opv3", "opv4",
                          "ipv1", "ipv2", "mcv1", "mcv2",
                          "hepB0", "hepB1", "hepB2", "hepB3",
                          "hib1", "hib2", "hib3",
                          "pneumo1", "pneumo2", "pneumo3",
                          "rota1", "rota2", "rota3"),
                  yea = c("bcg_year", "dtp1_year", "dtp2_year", "dtp3_year", "dtp4_year",
                          "opv0_year", "opv1_year", "opv2_year", "opv3_year", "opv4_year",
                          "ipv1_year", "ipv2_year", "mcv1_year", "mcv2_year",
                          "hepB0_year", "hepB1_year", "hepB2_year", "hepB3_year",
                          "hib1_year", "hib2_year", "hib3_year",
                          "pneumo1_year", "pneumo2_year", "pneumo3_year",
                          "rota1_year", "rota2_year", "rota3_year"),
                  mon = c("bcg_month", "dtp1_month", "dtp2_month", "dtp3_month", "dtp4_month",
                          "opv0_month", "opv1_month", "opv2_month", "opv3_month", "opv4_month",
                          "ipv1_month", "ipv2_month", "mcv1_month", "mcv2_month",
                          "hepB0_month", "hepB1_month", "hepB2_month", "hepB3_month",
                          "hib1_month", "hib2_month", "hib3_month",
                          "pneumo1_month", "pneumo2_month", "pneumo3_month",
                          "rota1_month", "rota2_month", "rota3_month"),
                  day = c("bcg_day", "dtp1_day", "dtp2_day", "dtp3_day", "dtp4_day",
                          "opv0_day", "opv1_day", "opv2_day", "opv3_day", "opv4_day",
                          "ipv1_day", "ipv2_day", "mcv1_day", "mcv2_day",
                          "hepB0_day", "hepB1_day", "hepB2_day", "hepB3_day",
                          "hib1_day", "hib2_day", "hib3_day",
                          "pneumo1_day", "pneumo2_day", "pneumo3_day",
                          "rota1_day", "rota2_day", "rota3_day"),
                  dat = c("date_bcg", "date_dtp1", "date_dtp2", "date_dtp3", "date_dtp4",
                          "date_opv0", "date_opv1", "date_opv2", "date_opv3", "date_opv4",
                          "date_ipv1", "date_ipv2", "date_mcv1", "date_mcv2",
                          "date_hepB0", "date_hepB1", "date_hepB2", "date_hepB3",
                          "date_hib1", "date_hib2", "date_hib3",
                          "date_pneumo1", "date_pneumo2", "date_pneumo3",
                          "date_rota1", "date_rota2", "date_rota3"),
                  age = c("age_bcg", "age_dtp1", "age_dtp2", "age_dtp3", "age_dtp4",
                          "age_opv0", "age_opv1", "age_opv2", "age_opv3", "age_opv4",
                          "age_ipv1", "age_ipv2", "age_mcv1", "age_mcv2",
                          "age_hepB0", "age_hepB1", "age_hepB2", "age_hepB3",
                          "age_hib1", "age_hib2", "age_hib3",
                          "age_pneumo1", "age_pneumo2", "age_pneumo3",
                          "age_rota1", "age_rota2", "age_rota3"),
                  v12 = c("v12mo_bcg", "v12mo_dtp1", "v12mo_dtp2", "v12mo_dtp3", "v12mo_dtp4",
                          "v12mo_opv0", "v12mo_opv1", "v12mo_opv2", "v12mo_opv3", "v12mo_opv4",
                          "v12mo_ipv1", "v12mo_ipv2", "v12mo_mcv1", "v12mo_mcv2",
                          "v12mo_hepB0", "v12mo_hepB1", "v12mo_hepB2", "v12mo_hepB3",
                          "v12mo_hib1", "v12mo_hib2", "v12mo_hib3",
                          "v12mo_pneumo1", "v12mo_pneumo2", "v12mo_pneumo3",
                          "v12mo_rota1", "v12mo_rota2", "v12mo_rota3"),
                  v24 = c("v24mo_bcg", "v24mo_dtp1", "v24mo_dtp2", "v24mo_dtp3", "v24mo_dtp4",
                          "v24mo_opv0", "v24mo_opv1", "v24mo_opv2", "v24mo_opv3", "v24mo_opv4",
                          "v24mo_ipv1", "v24mo_ipv2", "v24mo_mcv1", "v24mo_mcv2",
                          "v24mo_hepB0", "v24mo_hepB1", "v24mo_hepB2", "v24mo_hepB3",
                          "v24mo_hib1", "v24mo_hib2", "v24mo_hib3",
                          "v24mo_pneumo1", "v24mo_pneumo2", "v24mo_pneumo3",
                          "v24mo_rota1", "v24mo_rota2", "v24mo_rota3"),
                  v36 = c("v36mo_bcg", "v36mo_dtp1", "v36mo_dtp2", "v36mo_dtp3", "v36mo_dtp4",
                          "v36mo_opv0", "v36mo_opv1", "v36mo_opv2", "v36mo_opv3", "v36mo_opv4",
                          "v36mo_ipv1", "v36mo_ipv2", "v36mo_mcv1", "v36mo_mcv2",
                          "v36mo_hepB0", "v36mo_hepB1", "v36mo_hepB2", "v36mo_hepB3",
                          "v36mo_hib1", "v36mo_hib2", "v36mo_hib3",
                          "v36mo_pneumo1", "v36mo_pneumo2", "v36mo_pneumo3",
                          "v36mo_rota1", "v36mo_rota2", "v36mo_rota3"),
                  v48 = c("v48mo_bcg", "v48mo_dtp1", "v48mo_dtp2", "v48mo_dtp3", "v48mo_dtp4",
                          "v48mo_opv0", "v48mo_opv1", "v48mo_opv2", "v48mo_opv3", "v48mo_opv4",
                          "v48mo_ipv1", "v48mo_ipv2", "v48mo_mcv1", "v48mo_mcv2",
                          "v48mo_hepB0", "v48mo_hepB1", "v48mo_hepB2", "v48mo_hepB3",
                          "v48mo_hib1", "v48mo_hib2", "v48mo_hib3",
                          "v48mo_pneumo1", "v48mo_pneumo2", "v48mo_pneumo3",
                          "v48mo_rota1", "v48mo_rota2", "v48mo_rota3"))

# Do this in a loop for all vaccines

for (vaccine in 1:27) {
  
  number_cols <- dim(vaxdata)[2]
  
  # Indicators if vaccinated by each age
  
  var_12 <- data.frame(date_12 = vaxdata$date_12,
                       date_vax = vaxdata[, vars_more[[5]][vaccine]],
                       vax = vaxdata[, vars_more[[1]][vaccine]]) %>%
    mutate(var_12 = case_when(date_vax <= date_12 ~ 1,
                              date_vax > date_12 ~ 0,
                              vax == 1 & is.na(date_vax) ~ 1,
                              vax == 0 ~ 0)) %>%
    select(var_12)
  
  var_24 <- data.frame(date_24 = vaxdata$date_24,
                       date_vax = vaxdata[, vars_more[[5]][vaccine]],
                       vax = vaxdata[, vars_more[[1]][vaccine]]) %>%
    mutate(var_24 = case_when(date_vax <= date_24 ~ 1,
                              date_vax > date_24 ~ 0,
                              vax == 1 & is.na(date_vax) ~ 1,
                              vax == 0 ~ 0)) %>%
    select(var_24)
  
  var_36 <- data.frame(date_36 = vaxdata$date_36,
                       date_vax = vaxdata[, vars_more[[5]][vaccine]],
                       vax = vaxdata[, vars_more[[1]][vaccine]]) %>%
    mutate(var_36 = case_when(date_vax <= date_36 ~ 1,
                              date_vax > date_36 ~ 0,
                              vax == 1 & is.na(date_vax) ~ 1,
                              vax == 0 ~ 0)) %>%
    select(var_36)
  
  var_48 <- data.frame(date_48 = vaxdata$date_48,
                       date_vax = vaxdata[, vars_more[[5]][vaccine]],
                       vax = vaxdata[, vars_more[[1]][vaccine]]) %>%
    mutate(var_48 = case_when(date_vax <= date_48 ~ 1,
                              date_vax > date_48 ~ 0,
                              vax == 1 & is.na(date_vax) ~ 1,
                              vax == 0 ~ 0)) %>%
    select(var_48)
   
  # Add to the database
  
  vaxdata <- cbind(vaxdata, var_12)
  vaxdata <- cbind(vaxdata, var_24)
  vaxdata <- cbind(vaxdata, var_36)
  vaxdata <- cbind(vaxdata, var_48)
  
  # Changing colnames
  
  colnames(vaxdata)[number_cols+1] <- paste0(vars_more[[7]][vaccine])
  colnames(vaxdata)[number_cols+2] <- paste0(vars_more[[8]][vaccine])
  colnames(vaxdata)[number_cols+3] <- paste0(vars_more[[9]][vaccine])
  colnames(vaxdata)[number_cols+4] <- paste0(vars_more[[10]][vaccine])
  
}

rm(vaccine, number_cols,
   var_12, var_24, var_36, var_48)


#### Summary indicators ####

# Getting the number of doses received by each age,
# indicators on if only received 1, 2, 3, or 4 doses,
# individual indicators for zero-dose and FIC

vaxdata <- vaxdata %>%
  ## At 12 mo
  # Vaccine with multiple doses
  mutate(v12mo_dtp_any = do.call(pmax, c(subset(., select = c(v12mo_dtp1, v12mo_dtp2, v12mo_dtp3)),
                                         na.rm = TRUE))) %>%
  mutate(v12mo_opv_any = do.call(pmax, c(subset(., select = c(v12mo_opv1, v12mo_opv2, v12mo_opv3)),
                                         na.rm = TRUE))) %>%
  mutate(v12mo_dtp_all = case_when(v12mo_dtp1 == 1 & v12mo_dtp2 == 1 & v12mo_dtp3 == 1 ~ 1,
                                   v12mo_dtp1 == 0 | v12mo_dtp2 == 0 | v12mo_dtp3 == 0 ~ 0,
                                   is.na(v12mo_dtp1) | is.na(v12mo_dtp2) | is.na(v12mo_dtp3) ~ NA_real_)) %>%
  mutate(v12mo_opv_all = case_when(v12mo_opv1 == 1 & v12mo_opv2 == 1 & v12mo_opv3 == 1 ~ 1,
                                   v12mo_opv1 == 0 | v12mo_opv2 == 0 | v12mo_opv3 == 0 ~ 0,
                                   is.na(v12mo_opv1) | is.na(v12mo_opv2) | is.na(v12mo_opv3) ~ NA_real_)) %>%
  mutate(v12mo_mcv_all = case_when(v12mo_mcv1 == 1 & v12mo_mcv2 == 1 ~ 1,
                                   v12mo_mcv1 == 0 | v12mo_mcv2 == 0 ~ 0,
                                   is.na(v12mo_mcv1) | is.na(v12mo_mcv2) ~ NA_real_)) %>%
  mutate(v12mo_hepB_all = case_when(v12mo_hepB1 == 1 & v12mo_hepB2 == 1 & v12mo_hepB3 == 1 ~ 1,
                                    v12mo_hepB1 == 0 | v12mo_hepB2 == 0 | v12mo_hepB3 == 0 ~ 0,
                                    is.na(v12mo_hepB1) | is.na(v12mo_hepB2) | is.na(v12mo_hepB3) ~ NA_real_)) %>%
  mutate(v12mo_hib_all = case_when(v12mo_hib1 == 1 & v12mo_hib2 == 1 & v12mo_hib3 == 1 ~ 1,
                                   v12mo_hib1 == 0 | v12mo_hib2 == 0 | v12mo_hib3 == 0 ~ 0,
                                   is.na(v12mo_hib1) | is.na(v12mo_hib2) | is.na(v12mo_hib3) ~ NA_real_)) %>%
  mutate(v12mo_pneumo_all = case_when(v12mo_pneumo1 == 1 & v12mo_pneumo2 == 1 & v12mo_pneumo3 == 1 ~ 1,
                                      v12mo_pneumo1 == 0 | v12mo_pneumo2 == 0 | v12mo_pneumo3 == 0 ~ 0,
                                      is.na(v12mo_pneumo1) | is.na(v12mo_pneumo2) | is.na(v12mo_pneumo3) ~ NA_real_)) %>%
  mutate(v12mo_rota_all = case_when(v12mo_rota1 == 1 & v12mo_rota2 == 1 ~ 1,
                                    v12mo_rota1 == 0 | v12mo_rota2 == 0 ~ 0,
                                    is.na(v12mo_rota1) | is.na(v12mo_rota2) ~ NA_real_)) %>%
  # Number of vaccines
  mutate(v12mo_no_vax_all = rowSums(select(., v12mo_bcg, v12mo_dtp_all, 
                                           v12mo_hepB_all, v12mo_hib_all,
                                           v12mo_mcv_all, v12mo_opv_all,
                                           v12mo_pneumo_all, v12mo_rota_all), na.rm = TRUE)) %>%
  mutate(v12mo_no_vax_four = rowSums(select(., v12mo_bcg, v12mo_dtp_any, 
                                           v12mo_mcv1, v12mo_opv_any), na.rm = TRUE)) %>%
  # ZD
  mutate(v12mo_zd_all = case_when(v12mo_no_vax_all == 0 ~ 1,
                                  v12mo_no_vax_all > 0 ~ 0)) %>%
  mutate(v12mo_zd_four = case_when(v12mo_no_vax_four == 0 ~ 1,
                                   v12mo_no_vax_four > 0 ~ 0)) %>%
  ## At 24 mo
  # Vaccine with multiple doses
  mutate(v24mo_dtp_any = do.call(pmax, c(subset(., select = c(v24mo_dtp1, v24mo_dtp2, v24mo_dtp3)),
                                         na.rm = TRUE))) %>%
  mutate(v24mo_opv_any = do.call(pmax, c(subset(., select = c(v24mo_opv1, v24mo_opv2, v24mo_opv3)),
                                         na.rm = TRUE))) %>%
  mutate(v24mo_dtp_all = case_when(v24mo_dtp1 == 1 & v24mo_dtp2 == 1 & v24mo_dtp3 == 1 ~ 1,
                                   v24mo_dtp1 == 0 | v24mo_dtp2 == 0 | v24mo_dtp3 == 0 ~ 0,
                                   is.na(v24mo_dtp1) | is.na(v24mo_dtp2) | is.na(v24mo_dtp3) ~ NA_real_)) %>%
  mutate(v24mo_opv_all = case_when(v24mo_opv1 == 1 & v24mo_opv2 == 1 & v24mo_opv3 == 1 ~ 1,
                                   v24mo_opv1 == 0 | v24mo_opv2 == 0 | v24mo_opv3 == 0 ~ 0,
                                   is.na(v24mo_opv1) | is.na(v24mo_opv2) | is.na(v24mo_opv3) ~ NA_real_)) %>%
  mutate(v24mo_mcv_all = case_when(v24mo_mcv1 == 1 & v24mo_mcv2 == 1 ~ 1,
                                   v24mo_mcv1 == 0 | v24mo_mcv2 == 0 ~ 0,
                                   is.na(v24mo_mcv1) | is.na(v24mo_mcv2) ~ NA_real_)) %>%
  mutate(v24mo_hepB_all = case_when(v24mo_hepB1 == 1 & v24mo_hepB2 == 1 & v24mo_hepB3 == 1 ~ 1,
                                    v24mo_hepB1 == 0 | v24mo_hepB2 == 0 | v24mo_hepB3 == 0 ~ 0,
                                    is.na(v24mo_hepB1) | is.na(v24mo_hepB2) | is.na(v24mo_hepB3) ~ NA_real_)) %>%
  mutate(v24mo_hib_all = case_when(v24mo_hib1 == 1 & v24mo_hib2 == 1 & v24mo_hib3 == 1 ~ 1,
                                   v24mo_hib1 == 0 | v24mo_hib2 == 0 | v24mo_hib3 == 0 ~ 0,
                                   is.na(v24mo_hib1) | is.na(v24mo_hib2) | is.na(v24mo_hib3) ~ NA_real_)) %>%
  mutate(v24mo_pneumo_all = case_when(v24mo_pneumo1 == 1 & v24mo_pneumo2 == 1 & v24mo_pneumo3 == 1 ~ 1,
                                      v24mo_pneumo1 == 0 | v24mo_pneumo2 == 0 | v24mo_pneumo3 == 0 ~ 0,
                                      is.na(v24mo_pneumo1) | is.na(v24mo_pneumo2) | is.na(v24mo_pneumo3) ~ NA_real_)) %>%
  mutate(v24mo_rota_all = case_when(v24mo_rota1 == 1 & v24mo_rota2 == 1 ~ 1,
                                    v24mo_rota1 == 0 | v24mo_rota2 == 0 ~ 0,
                                    is.na(v24mo_rota1) | is.na(v24mo_rota2) ~ NA_real_)) %>%
  # Number of vaccines
  mutate(v24mo_no_vax_all = rowSums(select(., v24mo_bcg, v24mo_dtp_all, 
                                           v24mo_hepB_all, v24mo_hib_all,
                                           v24mo_mcv_all, v24mo_opv_all,
                                           v24mo_pneumo_all, v24mo_rota_all), na.rm = TRUE)) %>%
  mutate(v24mo_no_vax_four = rowSums(select(., v24mo_bcg, v24mo_dtp_any, 
                                            v24mo_mcv1, v24mo_opv_any), na.rm = TRUE)) %>%
  # ZD
  mutate(v24mo_zd_all = case_when(v24mo_no_vax_all == 0 ~ 1,
                                  v24mo_no_vax_all > 0 ~ 0)) %>%
  mutate(v24mo_zd_four = case_when(v24mo_no_vax_four == 0 ~ 1,
                                   v24mo_no_vax_four > 0 ~ 0)) %>%
  ## At 36 mo
  # Vaccine with multiple doses
  mutate(v36mo_dtp_any = do.call(pmax, c(subset(., select = c(v36mo_dtp1, v36mo_dtp2, v36mo_dtp3)),
                                         na.rm = TRUE))) %>%
  mutate(v36mo_opv_any = do.call(pmax, c(subset(., select = c(v36mo_opv1, v36mo_opv2, v36mo_opv3)),
                                         na.rm = TRUE))) %>%
  mutate(v36mo_dtp_all = case_when(v36mo_dtp1 == 1 & v36mo_dtp2 == 1 & v36mo_dtp3 == 1 ~ 1,
                                   v36mo_dtp1 == 0 | v36mo_dtp2 == 0 | v36mo_dtp3 == 0 ~ 0,
                                   is.na(v36mo_dtp1) | is.na(v36mo_dtp2) | is.na(v36mo_dtp3) ~ NA_real_)) %>%
  mutate(v36mo_opv_all = case_when(v36mo_opv1 == 1 & v36mo_opv2 == 1 & v36mo_opv3 == 1 ~ 1,
                                   v36mo_opv1 == 0 | v36mo_opv2 == 0 | v36mo_opv3 == 0 ~ 0,
                                   is.na(v36mo_opv1) | is.na(v36mo_opv2) | is.na(v36mo_opv3) ~ NA_real_)) %>%
  mutate(v36mo_mcv_all = case_when(v36mo_mcv1 == 1 & v36mo_mcv2 == 1 ~ 1,
                                   v36mo_mcv1 == 0 | v36mo_mcv2 == 0 ~ 0,
                                   is.na(v36mo_mcv1) | is.na(v36mo_mcv2) ~ NA_real_)) %>%
  mutate(v36mo_hepB_all = case_when(v36mo_hepB1 == 1 & v36mo_hepB2 == 1 & v36mo_hepB3 == 1 ~ 1,
                                    v36mo_hepB1 == 0 | v36mo_hepB2 == 0 | v36mo_hepB3 == 0 ~ 0,
                                    is.na(v36mo_hepB1) | is.na(v36mo_hepB2) | is.na(v36mo_hepB3) ~ NA_real_)) %>%
  mutate(v36mo_hib_all = case_when(v36mo_hib1 == 1 & v36mo_hib2 == 1 & v36mo_hib3 == 1 ~ 1,
                                   v36mo_hib1 == 0 | v36mo_hib2 == 0 | v36mo_hib3 == 0 ~ 0,
                                   is.na(v36mo_hib1) | is.na(v36mo_hib2) | is.na(v36mo_hib3) ~ NA_real_)) %>%
  mutate(v36mo_pneumo_all = case_when(v36mo_pneumo1 == 1 & v36mo_pneumo2 == 1 & v36mo_pneumo3 == 1 ~ 1,
                                      v36mo_pneumo1 == 0 | v36mo_pneumo2 == 0 | v36mo_pneumo3 == 0 ~ 0,
                                      is.na(v36mo_pneumo1) | is.na(v36mo_pneumo2) | is.na(v36mo_pneumo3) ~ NA_real_)) %>%
  mutate(v36mo_rota_all = case_when(v36mo_rota1 == 1 & v36mo_rota2 == 1 ~ 1,
                                    v36mo_rota1 == 0 | v36mo_rota2 == 0 ~ 0,
                                    is.na(v36mo_rota1) | is.na(v36mo_rota2) ~ NA_real_)) %>%
  # Number of vaccines
  mutate(v36mo_no_vax_all = rowSums(select(., v36mo_bcg, v36mo_dtp_all, 
                                           v36mo_hepB_all, v36mo_hib_all,
                                           v36mo_mcv_all, v36mo_opv_all,
                                           v36mo_pneumo_all, v36mo_rota_all), na.rm = TRUE)) %>%
  mutate(v36mo_no_vax_four = rowSums(select(., v36mo_bcg, v36mo_dtp_any, 
                                            v36mo_mcv1, v36mo_opv_any), na.rm = TRUE)) %>%
  # ZD
  mutate(v36mo_zd_all = case_when(v36mo_no_vax_all == 0 ~ 1,
                                  v36mo_no_vax_all > 0 ~ 0)) %>%
  mutate(v36mo_zd_four = case_when(v36mo_no_vax_four == 0 ~ 1,
                                   v36mo_no_vax_four > 0 ~ 0)) %>%
  ## At 48 mo
  # Vaccine with multiple doses
  mutate(v48mo_dtp_any = do.call(pmax, c(subset(., select = c(v48mo_dtp1, v48mo_dtp2, v48mo_dtp3)),
                                         na.rm = TRUE))) %>%
  mutate(v48mo_opv_any = do.call(pmax, c(subset(., select = c(v48mo_opv1, v48mo_opv2, v48mo_opv3)),
                                         na.rm = TRUE))) %>%
  mutate(v48mo_dtp_all = case_when(v48mo_dtp1 == 1 & v48mo_dtp2 == 1 & v48mo_dtp3 == 1 ~ 1,
                                   v48mo_dtp1 == 0 | v48mo_dtp2 == 0 | v48mo_dtp3 == 0 ~ 0,
                                   is.na(v48mo_dtp1) | is.na(v48mo_dtp2) | is.na(v48mo_dtp3) ~ NA_real_)) %>%
  mutate(v48mo_opv_all = case_when(v48mo_opv1 == 1 & v48mo_opv2 == 1 & v48mo_opv3 == 1 ~ 1,
                                   v48mo_opv1 == 0 | v48mo_opv2 == 0 | v48mo_opv3 == 0 ~ 0,
                                   is.na(v48mo_opv1) | is.na(v48mo_opv2) | is.na(v48mo_opv3) ~ NA_real_)) %>%
  mutate(v48mo_mcv_all = case_when(v48mo_mcv1 == 1 & v48mo_mcv2 == 1 ~ 1,
                                   v48mo_mcv1 == 0 | v48mo_mcv2 == 0 ~ 0,
                                   is.na(v48mo_mcv1) | is.na(v48mo_mcv2) ~ NA_real_)) %>%
  mutate(v48mo_hepB_all = case_when(v48mo_hepB1 == 1 & v48mo_hepB2 == 1 & v48mo_hepB3 == 1 ~ 1,
                                    v48mo_hepB1 == 0 | v48mo_hepB2 == 0 | v48mo_hepB3 == 0 ~ 0,
                                    is.na(v48mo_hepB1) | is.na(v48mo_hepB2) | is.na(v48mo_hepB3) ~ NA_real_)) %>%
  mutate(v48mo_hib_all = case_when(v48mo_hib1 == 1 & v48mo_hib2 == 1 & v48mo_hib3 == 1 ~ 1,
                                   v48mo_hib1 == 0 | v48mo_hib2 == 0 | v48mo_hib3 == 0 ~ 0,
                                   is.na(v48mo_hib1) | is.na(v48mo_hib2) | is.na(v48mo_hib3) ~ NA_real_)) %>%
  mutate(v48mo_pneumo_all = case_when(v48mo_pneumo1 == 1 & v48mo_pneumo2 == 1 & v48mo_pneumo3 == 1 ~ 1,
                                      v48mo_pneumo1 == 0 | v48mo_pneumo2 == 0 | v48mo_pneumo3 == 0 ~ 0,
                                      is.na(v48mo_pneumo1) | is.na(v48mo_pneumo2) | is.na(v48mo_pneumo3) ~ NA_real_)) %>%
  mutate(v48mo_rota_all = case_when(v48mo_rota1 == 1 & v48mo_rota2 == 1 ~ 1,
                                    v48mo_rota1 == 0 | v48mo_rota2 == 0 ~ 0,
                                    is.na(v48mo_rota1) | is.na(v48mo_rota2) ~ NA_real_)) %>%
  # Number of vaccines
  mutate(v48mo_no_vax_all = rowSums(select(., v48mo_bcg, v48mo_dtp_all, 
                                           v48mo_hepB_all, v48mo_hib_all,
                                           v48mo_mcv_all, v48mo_opv_all,
                                           v48mo_pneumo_all, v48mo_rota_all), na.rm = TRUE)) %>%
  mutate(v48mo_no_vax_four = rowSums(select(., v48mo_bcg, v48mo_dtp_any, 
                                            v48mo_mcv1, v48mo_opv_any), na.rm = TRUE)) %>%
  # ZD
  mutate(v48mo_zd_all = case_when(v48mo_no_vax_all == 0 ~ 1,
                                  v48mo_no_vax_all > 0 ~ 0)) %>%
  mutate(v48mo_zd_four = case_when(v48mo_no_vax_four == 0 ~ 1,
                                   v48mo_no_vax_four > 0 ~ 0)) 


#### BackUp ####

# Checks and filters to ensure:
# Alive children
# Somewhere recent data

analysis_main <- vaxdata %>%
  
  # Remove surveys from >20 years ago
  filter(survey_year >= 2004) %>%
  
  # Alive children
  filter(alive == "Yes")

## Since we want to analyse evolution, only include countries that
## at least two surveys

analysis_main <- analysis_main %>%
  group_by(country) %>%
  mutate(no_surveys = length(unique(survey_year))) %>%
  ungroup() %>%
  filter(no_surveys >= 2) %>% select(-no_surveys)

# Correction

analysis_main$who_region_code [analysis_main$country == "Timor-Leste"] <- "SEARO"

# Save

saveRDS(analysis_main, file = "Data/Analysis_FinalDataset_IndividualData.Rds")
