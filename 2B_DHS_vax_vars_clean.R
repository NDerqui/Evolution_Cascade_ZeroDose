#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 2/ Clean raw data: decoding vaccination vars with dictionary and combine all extract



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(matrixStats)
library(lubridate)  # make_date

# Folder to store results

dir.create("Data")



# REFERENCES --------------------------------------------------------------


# Vars dictionary

information <- read.csv("Data/All_Vax_available.csv")



# LOOP -----------------------------------------------------------------


steps <- c(1:8)

## Because we have the data in eight small datasets, then merge

for (step in 1:8) {
  
  
  #### Data ####
  
  data <- readRDS(file = paste0("Data/Clean_Vax_data_", steps[step], ".Rds"))
  
  # Dummy data for cleaning
  
  vaxdata <- data
  
  
  #### Identify extra vars ####
  
  # Establish the extra vars for each antigen
  
  # Identify all the vars we need for each antigen
  #1 Identify with the dictionary
  #2 Remove NAs
  #3 Select vars present in each database
  
  # Need to do this by hand for each vaccine: specs on dose
  
  ##### General #####
  
  # BCG
  vars_BCG <- information$var[information$antigen == "BCG"
                              & information$standard == 0 & information$date_info == 0]
  vars_BCG <- vars_BCG[!is.na(vars_BCG)]
  vars_BCG <- vars_BCG[vars_BCG %in% colnames(vaxdata)]
  
  # DTP1
  vars_DTP1 <- information$var[information$antigen == "DTP" & information$dose == 1
                               & information$standard == 0 & information$date_info == 0]
  vars_DTP1 <- vars_DTP1[!is.na(vars_DTP1)]
  vars_DTP1 <- vars_DTP1[vars_DTP1 %in% colnames(vaxdata)]
  
  # DTP2
  vars_DTP2 <- information$var[information$antigen == "DTP" & information$dose == 2
                               & information$standard == 0 & information$date_info == 0]
  vars_DTP2 <- vars_DTP2[!is.na(vars_DTP2)]
  vars_DTP2 <- vars_DTP2[vars_DTP2 %in% colnames(vaxdata)]
  
  # DTP3
  vars_DTP3 <- information$var[information$antigen == "DTP" & information$dose == 3
                               & information$standard == 0 & information$date_info == 0]
  vars_DTP3 <- vars_DTP3[!is.na(vars_DTP3)]
  vars_DTP3 <- vars_DTP3[vars_DTP3 %in% colnames(vaxdata)]
  
  # DTP4
  vars_DTP4 <- information$var[information$antigen == "DTP" & information$dose == 4
                               & information$standard == 0 & information$date_info == 0]
  vars_DTP4 <- vars_DTP4[!is.na(vars_DTP4)]
  vars_DTP4 <- vars_DTP4[vars_DTP4 %in% colnames(vaxdata)]
  
  # OPV0
  vars_OPV0 <- information$var[information$antigen == "OPV" & information$dose == 0
                               & information$standard == 0 & information$date_info == 0]
  vars_OPV0 <- vars_OPV0[!is.na(vars_OPV0)]
  vars_OPV0 <- vars_OPV0[vars_OPV0 %in% colnames(vaxdata)]
  
  # OPV1
  vars_OPV1 <- information$var[information$antigen == "OPV" & information$dose == 1
                                 & information$standard == 0 & information$date_info == 0]
  vars_OPV1 <- vars_OPV1[!is.na(vars_OPV1)]
  vars_OPV1 <- vars_OPV1[vars_OPV1 %in% colnames(vaxdata)]
  
  # OPV2
  vars_OPV2 <- information$var[information$antigen == "OPV" & information$dose == 2
                                 & information$standard == 0 & information$date_info == 0]
  vars_OPV2 <- vars_OPV2[!is.na(vars_OPV2)]
  vars_OPV2 <- vars_OPV2[vars_OPV2 %in% colnames(vaxdata)]
  
  # OPV3
  vars_OPV3 <- information$var[information$antigen == "OPV" & information$dose == 3
                                 & information$standard == 0 & information$date_info == 0]
  vars_OPV3 <- vars_OPV3[!is.na(vars_OPV3)]
  vars_OPV3 <- vars_OPV3[vars_OPV3 %in% colnames(vaxdata)]
  
  # OPV4
  vars_OPV4 <- information$var[information$antigen == "OPV" & information$dose == 4
                               & information$standard == 0 & information$date_info == 0]
  vars_OPV4 <- vars_OPV4[!is.na(vars_OPV4)]
  vars_OPV4 <- vars_OPV4[vars_OPV4 %in% colnames(vaxdata)]
  
  # IPV1
  vars_IPV1 <- information$var[information$antigen == "IPV" & information$dose == 1
                               & information$standard == 0 & information$date_info == 0]
  vars_IPV1 <- vars_IPV1[!is.na(vars_IPV1)]
  vars_IPV1 <- vars_IPV1[vars_IPV1 %in% colnames(vaxdata)]
  
  # IPV2
  vars_IPV2 <- information$var[information$antigen == "IPV" & information$dose == 2
                               & information$date_info == 0]
  vars_IPV2 <- vars_IPV2[!is.na(vars_IPV2)]
  vars_IPV2 <- vars_IPV2[vars_IPV2 %in% colnames(vaxdata)]
  
  # MCV1
  vars_MCV1 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                               & (information$dose == 1 | is.na(information$dose))
                               & information$standard == 0 & information$date_info == 0]
  vars_MCV1 <- vars_MCV1[!is.na(vars_MCV1)]
  vars_MCV1 <- vars_MCV1[vars_MCV1 %in% colnames(vaxdata)]
  
  # MCV2
  vars_MCV2 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                               & information$dose == 2
                               & information$standard == 0 & information$date_info == 0]
  vars_MCV2 <- vars_MCV2[!is.na(vars_MCV2)]
  vars_MCV2 <- vars_MCV2[vars_MCV2 %in% colnames(vaxdata)]
  
  # HepB0
  vars_HepB0 <- information$var[information$antigen == "HepB" & information$dose == 0
                                & information$standard == 0 & information$date_info == 0]
  vars_HepB0 <- vars_HepB0[!is.na(vars_HepB0)]
  vars_HepB0 <- vars_HepB0[vars_HepB0 %in% colnames(vaxdata)]
  
  # HepB1
  vars_HepB1 <- information$var[information$antigen == "HepB" & information$dose == 1
                                & information$standard == 0 & information$date_info == 0]
  vars_HepB1 <- vars_HepB1[!is.na(vars_HepB1)]
  vars_HepB1 <- vars_HepB1[vars_HepB1 %in% colnames(vaxdata)]
  
  # HepB2
  vars_HepB2 <- information$var[information$antigen == "HepB" & information$dose == 2
                                & information$standard == 0 & information$date_info == 0]
  vars_HepB2 <- vars_HepB2[!is.na(vars_HepB2)]
  vars_HepB2 <- vars_HepB2[vars_HepB2 %in% colnames(vaxdata)]
  
  # HepB3
  vars_HepB3 <- information$var[information$antigen == "HepB" & information$dose == 3
                                & information$standard == 0 & information$date_info == 0]
  vars_HepB3 <- vars_HepB3[!is.na(vars_HepB3)]
  vars_HepB3 <- vars_HepB3[vars_HepB3 %in% colnames(vaxdata)]
  
  # Hib1
  vars_Hib1 <- information$var[information$antigen == "Hib" & information$dose == 1
                               & information$standard == 0 & information$date_info == 0]
  vars_Hib1 <- vars_Hib1[!is.na(vars_Hib1)]
  vars_Hib1 <- vars_Hib1[vars_Hib1 %in% colnames(vaxdata)]
  
  # Hib2
  vars_Hib2 <- information$var[information$antigen == "Hib" & information$dose == 2
                               & information$standard == 0 & information$date_info == 0]
  vars_Hib2 <- vars_Hib2[!is.na(vars_Hib2)]
  vars_Hib2 <- vars_Hib2[vars_Hib2 %in% colnames(vaxdata)]
  
  # Hib3
  vars_Hib3 <- information$var[information$antigen == "Hib" & information$dose == 3
                               & information$standard == 0 & information$date_info == 0]
  vars_Hib3 <- vars_Hib3[!is.na(vars_Hib3)]
  vars_Hib3 <- vars_Hib3[vars_Hib3 %in% colnames(vaxdata)]
  
  # Pneumo1
  vars_Pneumo1 <- information$var[information$antigen == "Pneumo" & information$dose == 1
                                  & information$standard == 0 & information$date_info == 0]
  vars_Pneumo1 <- vars_Pneumo1[!is.na(vars_Pneumo1)]
  vars_Pneumo1 <- vars_Pneumo1[vars_Pneumo1 %in% colnames(vaxdata)]
  
  # Pneumo2
  vars_Pneumo2 <- information$var[information$antigen == "Pneumo" & information$dose == 2
                                  & information$standard == 0 & information$date_info == 0]
  vars_Pneumo2 <- vars_Pneumo2[!is.na(vars_Pneumo2)]
  vars_Pneumo2 <- vars_Pneumo2[vars_Pneumo2 %in% colnames(vaxdata)]
  
  # Pneumo3
  vars_Pneumo3 <- information$var[information$antigen == "Pneumo" & information$dose == 3
                                  & information$standard == 0 & information$date_info == 0]
  vars_Pneumo3 <- vars_Pneumo3[!is.na(vars_Pneumo3)]
  vars_Pneumo3 <- vars_Pneumo3[vars_Pneumo3 %in% colnames(vaxdata)]
  
  # Rota1
  vars_Rota1 <- information$var[information$antigen == "Rota" & information$dose == 1
                                & information$standard == 0 & information$date_info == 0]
  vars_Rota1 <- vars_Rota1[!is.na(vars_Rota1)]
  vars_Rota1 <- vars_Rota1[vars_Rota1 %in% colnames(vaxdata)]
  
  # Rota2
  vars_Rota2 <- information$var[information$antigen == "Rota" & information$dose == 2
                                & information$standard == 0 & information$date_info == 0]
  vars_Rota2 <- vars_Rota2[!is.na(vars_Rota2)]
  vars_Rota2 <- vars_Rota2[vars_Rota2 %in% colnames(vaxdata)]
  
  # Rota3
  vars_Rota3 <- information$var[information$antigen == "Rota" & information$dose == 3
                                & information$standard == 0 & information$date_info == 0]
  vars_Rota3 <- vars_Rota3[!is.na(vars_Rota3)]
  vars_Rota3 <- vars_Rota3[vars_Rota3 %in% colnames(vaxdata)]
  
  ##### Dates ##### 
  
  ######## Year
  
  # BCG
  vars_y_BCG <- information$var[information$antigen == "BCG"
                                & information$standard == 0 & information$date_year == TRUE]
  vars_y_BCG <- vars_y_BCG[!is.na(vars_y_BCG)]
  vars_y_BCG <- vars_y_BCG[vars_y_BCG %in% colnames(vaxdata)]
  
  # DTP1
  vars_y_DTP1 <- information$var[information$antigen == "DTP" & information$dose == 1
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_DTP1 <- vars_y_DTP1[!is.na(vars_y_DTP1)]
  vars_y_DTP1 <- vars_y_DTP1[vars_y_DTP1 %in% colnames(vaxdata)]
  
  # DTP2
  vars_y_DTP2 <- information$var[information$antigen == "DTP" & information$dose == 2
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_DTP2 <- vars_y_DTP2[!is.na(vars_y_DTP2)]
  vars_y_DTP2 <- vars_y_DTP2[vars_y_DTP2 %in% colnames(vaxdata)]
  
  # DTP3
  vars_y_DTP3 <- information$var[information$antigen == "DTP" & information$dose == 3
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_DTP3 <- vars_y_DTP3[!is.na(vars_y_DTP3)]
  vars_y_DTP3 <- vars_y_DTP3[vars_y_DTP3 %in% colnames(vaxdata)]
  
  # DTP4
  vars_y_DTP4 <- information$var[information$antigen == "DTP" & information$dose == 4
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_DTP4 <- vars_y_DTP4[!is.na(vars_y_DTP4)]
  vars_y_DTP4 <- vars_y_DTP4[vars_y_DTP4 %in% colnames(vaxdata)]
  
  # OPV0
  vars_y_OPV0 <- information$var[information$antigen == "OPV" & information$dose == 0
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_OPV0 <- vars_y_OPV0[!is.na(vars_y_OPV0)]
  vars_y_OPV0 <- vars_y_OPV0[vars_y_OPV0 %in% colnames(vaxdata)]
  
  # OPV1
  vars_y_OPV1 <- information$var[information$antigen == "OPV" & information$dose == 1
                                   & information$standard == 0 & information$date_year == TRUE]
  vars_y_OPV1 <- vars_y_OPV1[!is.na(vars_y_OPV1)]
  vars_y_OPV1 <- vars_y_OPV1[vars_y_OPV1 %in% colnames(vaxdata)]
  
  # OPV2
  vars_y_OPV2 <- information$var[information$antigen == "OPV" & information$dose == 2
                                   & information$standard == 0 & information$date_year == TRUE]
  vars_y_OPV2 <- vars_y_OPV2[!is.na(vars_y_OPV2)]
  vars_y_OPV2 <- vars_y_OPV2[vars_y_OPV2 %in% colnames(vaxdata)]
  
  # OPV3
  vars_y_OPV3 <- information$var[information$antigen == "OPV" & information$dose == 3
                                   & information$standard == 0 & information$date_year == TRUE]
  vars_y_OPV3 <- vars_y_OPV3[!is.na(vars_y_OPV3)]
  vars_y_OPV3 <- vars_y_OPV3[vars_y_OPV3 %in% colnames(vaxdata)]
  
  # OPV4
  vars_y_OPV4 <- information$var[information$antigen == "OPV" & information$dose == 4
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_OPV4 <- vars_y_OPV4[!is.na(vars_y_OPV4)]
  vars_y_OPV4 <- vars_y_OPV4[vars_y_OPV4 %in% colnames(vaxdata)]
  
  # IPV1
  vars_y_IPV1 <- information$var[information$antigen == "IPV" & information$dose == 1
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_IPV1 <- vars_y_IPV1[!is.na(vars_y_IPV1)]
  vars_y_IPV1 <- vars_y_IPV1[vars_y_IPV1 %in% colnames(vaxdata)]
  
  # IPV2
  vars_y_IPV2 <- information$var[information$antigen == "IPV" & information$dose == 2
                                 & information$date_year == TRUE]
  vars_y_IPV2 <- vars_y_IPV2[!is.na(vars_y_IPV2)]
  vars_y_IPV2 <- vars_y_IPV2[vars_y_IPV2 %in% colnames(vaxdata)]
  
  # MCV1
  vars_y_MCV1 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                                 & (information$dose == 1 | is.na(information$dose))
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_MCV1 <- vars_y_MCV1[!is.na(vars_y_MCV1)]
  vars_y_MCV1 <- vars_y_MCV1[vars_y_MCV1 %in% colnames(vaxdata)]
  
  # MCV2
  vars_y_MCV2 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                                 & information$dose == 2
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_MCV2 <- vars_y_MCV2[!is.na(vars_y_MCV2)]
  vars_y_MCV2 <- vars_y_MCV2[vars_y_MCV2 %in% colnames(vaxdata)]
  
  # HepB0
  vars_y_HepB0 <- information$var[information$antigen == "HepB" & information$dose == 0
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_HepB0 <- vars_y_HepB0[!is.na(vars_y_HepB0)]
  vars_y_HepB0 <- vars_y_HepB0[vars_y_HepB0 %in% colnames(vaxdata)]
  
  # HepB1
  vars_y_HepB1 <- information$var[information$antigen == "HepB" & information$dose == 1
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_HepB1 <- vars_y_HepB1[!is.na(vars_y_HepB1)]
  vars_y_HepB1 <- vars_y_HepB1[vars_y_HepB1 %in% colnames(vaxdata)]
  
  # HepB2
  vars_y_HepB2 <- information$var[information$antigen == "HepB" & information$dose == 2
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_HepB2 <- vars_y_HepB2[!is.na(vars_y_HepB2)]
  vars_y_HepB2 <- vars_y_HepB2[vars_y_HepB2 %in% colnames(vaxdata)]
  
  # HepB3
  vars_y_HepB3 <- information$var[information$antigen == "HepB" & information$dose == 3
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_HepB3 <- vars_y_HepB3[!is.na(vars_y_HepB3)]
  vars_y_HepB3 <- vars_y_HepB3[vars_y_HepB3 %in% colnames(vaxdata)]
  
  # Hib1
  vars_y_Hib1 <- information$var[information$antigen == "Hib" & information$dose == 1
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_Hib1 <- vars_y_Hib1[!is.na(vars_y_Hib1)]
  vars_y_Hib1 <- vars_y_Hib1[vars_y_Hib1 %in% colnames(vaxdata)]
  
  # Hib2
  vars_y_Hib2 <- information$var[information$antigen == "Hib" & information$dose == 2
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_Hib2 <- vars_y_Hib2[!is.na(vars_y_Hib2)]
  vars_y_Hib2 <- vars_y_Hib2[vars_y_Hib2 %in% colnames(vaxdata)]
  
  # Hib3
  vars_y_Hib3 <- information$var[information$antigen == "Hib" & information$dose == 3
                                 & information$standard == 0 & information$date_year == TRUE]
  vars_y_Hib3 <- vars_y_Hib3[!is.na(vars_y_Hib3)]
  vars_y_Hib3 <- vars_y_Hib3[vars_y_Hib3 %in% colnames(vaxdata)]
  
  # Pneumo1
  vars_y_Pneumo1 <- information$var[information$antigen == "Pneumo" & information$dose == 1
                                    & information$standard == 0 & information$date_year == TRUE]
  vars_y_Pneumo1 <- vars_y_Pneumo1[!is.na(vars_y_Pneumo1)]
  vars_y_Pneumo1 <- vars_y_Pneumo1[vars_y_Pneumo1 %in% colnames(vaxdata)]
  
  # Pneumo2
  vars_y_Pneumo2 <- information$var[information$antigen == "Pneumo" & information$dose == 2
                                    & information$standard == 0 & information$date_year == TRUE]
  vars_y_Pneumo2 <- vars_y_Pneumo2[!is.na(vars_y_Pneumo2)]
  vars_y_Pneumo2 <- vars_y_Pneumo2[vars_y_Pneumo2 %in% colnames(vaxdata)]
  
  # Pneumo3
  vars_y_Pneumo3 <- information$var[information$antigen == "Pneumo" & information$dose == 3
                                    & information$standard == 0 & information$date_year == TRUE]
  vars_y_Pneumo3 <- vars_y_Pneumo3[!is.na(vars_y_Pneumo3)]
  vars_y_Pneumo3 <- vars_y_Pneumo3[vars_y_Pneumo3 %in% colnames(vaxdata)]
  
  # Rota1
  vars_y_Rota1 <- information$var[information$antigen == "Rota" & information$dose == 1
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_Rota1 <- vars_y_Rota1[!is.na(vars_y_Rota1)]
  vars_y_Rota1 <- vars_y_Rota1[vars_y_Rota1 %in% colnames(vaxdata)]
  
  # Rota2
  vars_y_Rota2 <- information$var[information$antigen == "Rota" & information$dose == 2
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_Rota2 <- vars_y_Rota2[!is.na(vars_y_Rota2)]
  vars_y_Rota2 <- vars_y_Rota2[vars_y_Rota2 %in% colnames(vaxdata)]
  
  # Rota3
  vars_y_Rota3 <- information$var[information$antigen == "Rota" & information$dose == 3
                                  & information$standard == 0 & information$date_year == TRUE]
  vars_y_Rota3 <- vars_y_Rota3[!is.na(vars_y_Rota3)]
  vars_y_Rota3 <- vars_y_Rota3[vars_y_Rota3 %in% colnames(vaxdata)]
  
  ######## Month
  
  # BCG
  vars_m_BCG <- information$var[information$antigen == "BCG"
                                & information$standard == 0 & information$date_month == TRUE]
  vars_m_BCG <- vars_m_BCG[!is.na(vars_m_BCG)]
  vars_m_BCG <- vars_m_BCG[vars_m_BCG %in% colnames(vaxdata)]
  
  # DTP1
  vars_m_DTP1 <- information$var[information$antigen == "DTP" & information$dose == 1
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_DTP1 <- vars_m_DTP1[!is.na(vars_m_DTP1)]
  vars_m_DTP1 <- vars_m_DTP1[vars_m_DTP1 %in% colnames(vaxdata)]
  
  # DTP2
  vars_m_DTP2 <- information$var[information$antigen == "DTP" & information$dose == 2
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_DTP2 <- vars_m_DTP2[!is.na(vars_m_DTP2)]
  vars_m_DTP2 <- vars_m_DTP2[vars_m_DTP2 %in% colnames(vaxdata)]
  
  # DTP3
  vars_m_DTP3 <- information$var[information$antigen == "DTP" & information$dose == 3
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_DTP3 <- vars_m_DTP3[!is.na(vars_m_DTP3)]
  vars_m_DTP3 <- vars_m_DTP3[vars_m_DTP3 %in% colnames(vaxdata)]
  
  # DTP4
  vars_m_DTP4 <- information$var[information$antigen == "DTP" & information$dose == 4
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_DTP4 <- vars_m_DTP4[!is.na(vars_m_DTP4)]
  vars_m_DTP4 <- vars_m_DTP4[vars_m_DTP4 %in% colnames(vaxdata)]
  
  # OPV0
  vars_m_OPV0 <- information$var[information$antigen == "OPV" & information$dose == 0
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_OPV0 <- vars_m_OPV0[!is.na(vars_m_OPV0)]
  vars_m_OPV0 <- vars_m_OPV0[vars_m_OPV0 %in% colnames(vaxdata)]
  
  # OPV1
  vars_m_OPV1 <- information$var[information$antigen == "OPV" & information$dose == 1
                                   & information$standard == 0 & information$date_month == TRUE]
  vars_m_OPV1 <- vars_m_OPV1[!is.na(vars_m_OPV1)]
  vars_m_OPV1 <- vars_m_OPV1[vars_m_OPV1 %in% colnames(vaxdata)]
  
  # OPV2
  vars_m_OPV2 <- information$var[information$antigen == "OPV" & information$dose == 2
                                   & information$standard == 0 & information$date_month == TRUE]
  vars_m_OPV2 <- vars_m_OPV2[!is.na(vars_m_OPV2)]
  vars_m_OPV2 <- vars_m_OPV2[vars_m_OPV2 %in% colnames(vaxdata)]
  
  # OPV3
  vars_m_OPV3 <- information$var[information$antigen == "OPV" & information$dose == 3
                                   & information$standard == 0 & information$date_month == TRUE]
  vars_m_OPV3 <- vars_m_OPV3[!is.na(vars_m_OPV3)]
  vars_m_OPV3 <- vars_m_OPV3[vars_m_OPV3 %in% colnames(vaxdata)]
  
  # OPV4
  vars_m_OPV4 <- information$var[information$antigen == "OPV" & information$dose == 4
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_OPV4 <- vars_m_OPV4[!is.na(vars_m_OPV4)]
  vars_m_OPV4 <- vars_m_OPV4[vars_m_OPV4 %in% colnames(vaxdata)]
  
  # IPV1
  vars_m_IPV1 <- information$var[information$antigen == "IPV" & information$dose == 1
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_IPV1 <- vars_m_IPV1[!is.na(vars_m_IPV1)]
  vars_m_IPV1 <- vars_m_IPV1[vars_m_IPV1 %in% colnames(vaxdata)]
  
  # IPV2
  vars_m_IPV2 <- information$var[information$antigen == "IPV" & information$dose == 2
                                 & information$date_month == TRUE]
  vars_m_IPV2 <- vars_m_IPV2[!is.na(vars_m_IPV2)]
  vars_m_IPV2 <- vars_m_IPV2[vars_m_IPV2 %in% colnames(vaxdata)]
  
  # MCV1
  vars_m_MCV1 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                                 & (information$dose == 1 | is.na(information$dose))
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_MCV1 <- vars_m_MCV1[!is.na(vars_m_MCV1)]
  vars_m_MCV1 <- vars_m_MCV1[vars_m_MCV1 %in% colnames(vaxdata)]
  
  # MCV2
  vars_m_MCV2 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                                 & information$dose == 2
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_MCV2 <- vars_m_MCV2[!is.na(vars_m_MCV2)]
  vars_m_MCV2 <- vars_m_MCV2[vars_m_MCV2 %in% colnames(vaxdata)]
  
  # HepB0
  vars_m_HepB0 <- information$var[information$antigen == "HepB" & information$dose == 0
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_HepB0 <- vars_m_HepB0[!is.na(vars_m_HepB0)]
  vars_m_HepB0 <- vars_m_HepB0[vars_m_HepB0 %in% colnames(vaxdata)]
  
  # HepB1
  vars_m_HepB1 <- information$var[information$antigen == "HepB" & information$dose == 1
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_HepB1 <- vars_m_HepB1[!is.na(vars_m_HepB1)]
  vars_m_HepB1 <- vars_m_HepB1[vars_m_HepB1 %in% colnames(vaxdata)]
  
  # HepB2
  vars_m_HepB2 <- information$var[information$antigen == "HepB" & information$dose == 2
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_HepB2 <- vars_m_HepB2[!is.na(vars_m_HepB2)]
  vars_m_HepB2 <- vars_m_HepB2[vars_m_HepB2 %in% colnames(vaxdata)]
  
  # HepB3
  vars_m_HepB3 <- information$var[information$antigen == "HepB" & information$dose == 3
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_HepB3 <- vars_m_HepB3[!is.na(vars_m_HepB3)]
  vars_m_HepB3 <- vars_m_HepB3[vars_m_HepB3 %in% colnames(vaxdata)]
  
  # Hib1
  vars_m_Hib1 <- information$var[information$antigen == "Hib" & information$dose == 1
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_Hib1 <- vars_m_Hib1[!is.na(vars_m_Hib1)]
  vars_m_Hib1 <- vars_m_Hib1[vars_m_Hib1 %in% colnames(vaxdata)]
  
  # Hib2
  vars_m_Hib2 <- information$var[information$antigen == "Hib" & information$dose == 2
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_Hib2 <- vars_m_Hib2[!is.na(vars_m_Hib2)]
  vars_m_Hib2 <- vars_m_Hib2[vars_m_Hib2 %in% colnames(vaxdata)]
  
  # Hib3
  vars_m_Hib3 <- information$var[information$antigen == "Hib" & information$dose == 3
                                 & information$standard == 0 & information$date_month == TRUE]
  vars_m_Hib3 <- vars_m_Hib3[!is.na(vars_m_Hib3)]
  vars_m_Hib3 <- vars_m_Hib3[vars_m_Hib3 %in% colnames(vaxdata)]
  
  # Pneumo1
  vars_m_Pneumo1 <- information$var[information$antigen == "Pneumo" & information$dose == 1
                                    & information$standard == 0 & information$date_month == TRUE]
  vars_m_Pneumo1 <- vars_m_Pneumo1[!is.na(vars_m_Pneumo1)]
  vars_m_Pneumo1 <- vars_m_Pneumo1[vars_m_Pneumo1 %in% colnames(vaxdata)]
  
  # Pneumo2
  vars_m_Pneumo2 <- information$var[information$antigen == "Pneumo" & information$dose == 2
                                    & information$standard == 0 & information$date_month == TRUE]
  vars_m_Pneumo2 <- vars_m_Pneumo2[!is.na(vars_m_Pneumo2)]
  vars_m_Pneumo2 <- vars_m_Pneumo2[vars_m_Pneumo2 %in% colnames(vaxdata)]
  
  # Pneumo3
  vars_m_Pneumo3 <- information$var[information$antigen == "Pneumo" & information$dose == 3
                                    & information$standard == 0 & information$date_month == TRUE]
  vars_m_Pneumo3 <- vars_m_Pneumo3[!is.na(vars_m_Pneumo3)]
  vars_m_Pneumo3 <- vars_m_Pneumo3[vars_m_Pneumo3 %in% colnames(vaxdata)]
  
  # Rota1
  vars_m_Rota1 <- information$var[information$antigen == "Rota" & information$dose == 1
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_Rota1 <- vars_m_Rota1[!is.na(vars_m_Rota1)]
  vars_m_Rota1 <- vars_m_Rota1[vars_m_Rota1 %in% colnames(vaxdata)]
  
  # Rota2
  vars_m_Rota2 <- information$var[information$antigen == "Rota" & information$dose == 2
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_Rota2 <- vars_m_Rota2[!is.na(vars_m_Rota2)]
  vars_m_Rota2 <- vars_m_Rota2[vars_m_Rota2 %in% colnames(vaxdata)]
  
  # Rota3
  vars_m_Rota3 <- information$var[information$antigen == "Rota" & information$dose == 3
                                  & information$standard == 0 & information$date_month == TRUE]
  vars_m_Rota3 <- vars_m_Rota3[!is.na(vars_m_Rota3)]
  vars_m_Rota3 <- vars_m_Rota3[vars_m_Rota3 %in% colnames(vaxdata)]
  
  ######## Day
  
  # BCG
  vars_d_BCG <- information$var[information$antigen == "BCG"
                                & information$standard == 0 & information$date_day == TRUE]
  vars_d_BCG <- vars_d_BCG[!is.na(vars_d_BCG)]
  vars_d_BCG <- vars_d_BCG[vars_d_BCG %in% colnames(vaxdata)]
  
  # DTP1
  vars_d_DTP1 <- information$var[information$antigen == "DTP" & information$dose == 1
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_DTP1 <- vars_d_DTP1[!is.na(vars_d_DTP1)]
  vars_d_DTP1 <- vars_d_DTP1[vars_d_DTP1 %in% colnames(vaxdata)]
  
  # DTP2
  vars_d_DTP2 <- information$var[information$antigen == "DTP" & information$dose == 2
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_DTP2 <- vars_d_DTP2[!is.na(vars_d_DTP2)]
  vars_d_DTP2 <- vars_d_DTP2[vars_d_DTP2 %in% colnames(vaxdata)]
  
  # DTP3
  vars_d_DTP3 <- information$var[information$antigen == "DTP" & information$dose == 3
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_DTP3 <- vars_d_DTP3[!is.na(vars_d_DTP3)]
  vars_d_DTP3 <- vars_d_DTP3[vars_d_DTP3 %in% colnames(vaxdata)]
  
  # DTP4
  vars_d_DTP4 <- information$var[information$antigen == "DTP" & information$dose == 4
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_DTP4 <- vars_d_DTP4[!is.na(vars_d_DTP4)]
  vars_d_DTP4 <- vars_d_DTP4[vars_d_DTP4 %in% colnames(vaxdata)]
  
  # OPV0
  vars_d_OPV0 <- information$var[information$antigen == "OPV" & information$dose == 0
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_OPV0 <- vars_d_OPV0[!is.na(vars_d_OPV0)]
  vars_d_OPV0 <- vars_d_OPV0[vars_d_OPV0 %in% colnames(vaxdata)]
  
  # OPV1
  vars_d_OPV1 <- information$var[information$antigen == "OPV" & information$dose == 1
                                   & information$standard == 0 & information$date_day == TRUE]
  vars_d_OPV1 <- vars_d_OPV1[!is.na(vars_d_OPV1)]
  vars_d_OPV1 <- vars_d_OPV1[vars_d_OPV1 %in% colnames(vaxdata)]
  
  # OPV2
  vars_d_OPV2 <- information$var[information$antigen == "OPV" & information$dose == 2
                                   & information$standard == 0 & information$date_day == TRUE]
  vars_d_OPV2 <- vars_d_OPV2[!is.na(vars_d_OPV2)]
  vars_d_OPV2 <- vars_d_OPV2[vars_d_OPV2 %in% colnames(vaxdata)]
  
  # OPV3
  vars_d_OPV3 <- information$var[information$antigen == "OPV" & information$dose == 3
                                   & information$standard == 0 & information$date_day == TRUE]
  vars_d_OPV3 <- vars_d_OPV3[!is.na(vars_d_OPV3)]
  vars_d_OPV3 <- vars_d_OPV3[vars_d_OPV3 %in% colnames(vaxdata)]
  
  # OPV4
  vars_d_OPV4 <- information$var[information$antigen == "OPV" & information$dose == 4
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_OPV4 <- vars_d_OPV4[!is.na(vars_d_OPV4)]
  vars_d_OPV4 <- vars_d_OPV4[vars_d_OPV4 %in% colnames(vaxdata)]
  
  # IPV1
  vars_d_IPV1 <- information$var[information$antigen == "IPV" & information$dose == 1
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_IPV1 <- vars_d_IPV1[!is.na(vars_d_IPV1)]
  vars_d_IPV1 <- vars_d_IPV1[vars_d_IPV1 %in% colnames(vaxdata)]
  
  # IPV2
  vars_d_IPV2 <- information$var[information$antigen == "IPV" & information$dose == 2
                                 & information$date_day == TRUE]
  vars_d_IPV2 <- vars_d_IPV2[!is.na(vars_d_IPV2)]
  vars_d_IPV2 <- vars_d_IPV2[vars_d_IPV2 %in% colnames(vaxdata)]
  
  # MCV1
  vars_d_MCV1 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                                 & (information$dose == 1 | is.na(information$dose))
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_MCV1 <- vars_d_MCV1[!is.na(vars_d_MCV1)]
  vars_d_MCV1 <- vars_d_MCV1[vars_d_MCV1 %in% colnames(vaxdata)]
  
  # MCV2
  vars_d_MCV2 <- information$var[(information$antigen == "MCV" | information$antigen == "MMR")
                                 & information$dose == 2
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_MCV2 <- vars_d_MCV2[!is.na(vars_d_MCV2)]
  vars_d_MCV2 <- vars_d_MCV2[vars_d_MCV2 %in% colnames(vaxdata)]
  
  # HepB0
  vars_d_HepB0 <- information$var[information$antigen == "HepB" & information$dose == 0
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_HepB0 <- vars_d_HepB0[!is.na(vars_d_HepB0)]
  vars_d_HepB0 <- vars_d_HepB0[vars_d_HepB0 %in% colnames(vaxdata)]
  
  # HepB1
  vars_d_HepB1 <- information$var[information$antigen == "HepB" & information$dose == 1
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_HepB1 <- vars_d_HepB1[!is.na(vars_d_HepB1)]
  vars_d_HepB1 <- vars_d_HepB1[vars_d_HepB1 %in% colnames(vaxdata)]
  
  # HepB2
  vars_d_HepB2 <- information$var[information$antigen == "HepB" & information$dose == 2
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_HepB2 <- vars_d_HepB2[!is.na(vars_d_HepB2)]
  vars_d_HepB2 <- vars_d_HepB2[vars_d_HepB2 %in% colnames(vaxdata)]
  
  # HepB3
  vars_d_HepB3 <- information$var[information$antigen == "HepB" & information$dose == 3
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_HepB3 <- vars_d_HepB3[!is.na(vars_d_HepB3)]
  vars_d_HepB3 <- vars_d_HepB3[vars_d_HepB3 %in% colnames(vaxdata)]
  
  # Hib1
  vars_d_Hib1 <- information$var[information$antigen == "Hib" & information$dose == 1
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_Hib1 <- vars_d_Hib1[!is.na(vars_d_Hib1)]
  vars_d_Hib1 <- vars_d_Hib1[vars_d_Hib1 %in% colnames(vaxdata)]
  
  # Hib2
  vars_d_Hib2 <- information$var[information$antigen == "Hib" & information$dose == 2
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_Hib2 <- vars_d_Hib2[!is.na(vars_d_Hib2)]
  vars_d_Hib2 <- vars_d_Hib2[vars_d_Hib2 %in% colnames(vaxdata)]
  
  # Hib3
  vars_d_Hib3 <- information$var[information$antigen == "Hib" & information$dose == 3
                                 & information$standard == 0 & information$date_day == TRUE]
  vars_d_Hib3 <- vars_d_Hib3[!is.na(vars_d_Hib3)]
  vars_d_Hib3 <- vars_d_Hib3[vars_d_Hib3 %in% colnames(vaxdata)]
  
  # Pneumo1
  vars_d_Pneumo1 <- information$var[information$antigen == "Pneumo" & information$dose == 1
                                    & information$standard == 0 & information$date_day == TRUE]
  vars_d_Pneumo1 <- vars_d_Pneumo1[!is.na(vars_d_Pneumo1)]
  vars_d_Pneumo1 <- vars_d_Pneumo1[vars_d_Pneumo1 %in% colnames(vaxdata)]
  
  # Pneumo2
  vars_d_Pneumo2 <- information$var[information$antigen == "Pneumo" & information$dose == 2
                                    & information$standard == 0 & information$date_day == TRUE]
  vars_d_Pneumo2 <- vars_d_Pneumo2[!is.na(vars_d_Pneumo2)]
  vars_d_Pneumo2 <- vars_d_Pneumo2[vars_d_Pneumo2 %in% colnames(vaxdata)]
  
  # Pneumo3
  vars_d_Pneumo3 <- information$var[information$antigen == "Pneumo" & information$dose == 3
                                    & information$standard == 0 & information$date_day == TRUE]
  vars_d_Pneumo3 <- vars_d_Pneumo3[!is.na(vars_d_Pneumo3)]
  vars_d_Pneumo3 <- vars_d_Pneumo3[vars_d_Pneumo3 %in% colnames(vaxdata)]
  
  # Rota1
  vars_d_Rota1 <- information$var[information$antigen == "Rota" & information$dose == 1
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_Rota1 <- vars_d_Rota1[!is.na(vars_d_Rota1)]
  vars_d_Rota1 <- vars_d_Rota1[vars_d_Rota1 %in% colnames(vaxdata)]
  
  # Rota2
  vars_d_Rota2 <- information$var[information$antigen == "Rota" & information$dose == 2
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_Rota2 <- vars_d_Rota2[!is.na(vars_d_Rota2)]
  vars_d_Rota2 <- vars_d_Rota2[vars_d_Rota2 %in% colnames(vaxdata)]
  
  # Rota3
  vars_d_Rota3 <- information$var[information$antigen == "Rota" & information$dose == 3
                                  & information$standard == 0 & information$date_day == TRUE]
  vars_d_Rota3 <- vars_d_Rota3[!is.na(vars_d_Rota3)]
  vars_d_Rota3 <- vars_d_Rota3[vars_d_Rota3 %in% colnames(vaxdata)]
  
  
  #### Save lists ####
  
  # List for normal var information
  
  vars_vax <- list(names = c("BCG", "DTP1", "DTP2", "DTP3", "DTP4",
                             "OPV0", "OPV1", "OPV2", "OPV3", "OPV4", 
                             "IPV1", "IPV2", "MCV1", "MCV2",
                             "HepB0", "HepB1", "HepB2", "HepB3",
                             "Hib1", "Hib2", "Hib3",
                             "Pneumo1", "Pneumo2", "Pneumo3",
                             "Rota1", "Rota2", "Rota3"),
                   vars = list(vars_BCG, vars_DTP1, vars_DTP2, vars_DTP3, vars_DTP4,
                               vars_OPV0, vars_OPV1, vars_OPV2, vars_OPV3, vars_OPV4,
                               vars_IPV1, vars_IPV2, vars_MCV1, vars_MCV2,
                               vars_HepB0, vars_HepB1, vars_HepB2, vars_HepB3,
                               vars_Hib1, vars_Hib2, vars_Hib3,
                               vars_Pneumo1, vars_Pneumo2, vars_Pneumo3,
                               vars_Rota1, vars_Rota2, vars_Rota3),
                   labels = c("bcg", "dtp1", "dtp2", "dtp3", "dtp4",
                              "opv0", "opv1", "opv2", "opv3", "opv4",
                              "ipv1", "ipv2", "mcv1", "mcv2",
                              "hepB0", "hepB1", "hepB2", "hepB3",
                              "hib1", "hib2", "hib3",
                              "pneumo1", "pneumo2", "pneumo3",
                              "rota1", "rota2", "rota3"))
  
  # List for year information
  
  vars_yea <- list(names = c("BCG_y", "DTP1_y", "DTP2_y", "DTP3_y", "DTP4_y",
                             "OPV0_y", "OPV1_y", "OPV2_y", "OPV3_y", "OPV4_y", 
                             "IPV1_y", "IPV2_y", "MCV1_y", "MCV2_y",
                             "HepB0_y", "HepB1_y", "HepB2_y", "HepB3_y",
                             "Hib1_y", "Hib2_y", "Hib3_y",
                             "Pneumo1_y", "Pneumo2_y", "Pneumo3_y",
                             "Rota1_y", "Rota2_y", "Rota3_y"),
                   vars = list(vars_y_BCG, vars_y_DTP1, vars_y_DTP2, vars_y_DTP3, vars_y_DTP4,
                               vars_y_OPV0, vars_y_OPV1, vars_y_OPV2, vars_y_OPV3, vars_y_OPV4,
                               vars_y_IPV1, vars_y_IPV2, vars_y_MCV1, vars_y_MCV2,
                               vars_y_HepB0, vars_y_HepB1, vars_y_HepB2, vars_y_HepB3,
                               vars_y_Hib1, vars_y_Hib2, vars_y_Hib3,
                               vars_y_Pneumo1, vars_y_Pneumo2, vars_y_Pneumo3,
                               vars_y_Rota1, vars_y_Rota2, vars_y_Rota3),
                   labels = c("bcg_year", "dtp1_year", "dtp2_year", "dtp3_year", "dtp4_year",
                              "opv0_year", "opv1_year", "opv2_year", "opv3_year", "opv4_year",
                              "ipv1_year", "ipv2_year", "mcv1_year", "mcv2_year",
                              "hepB0_year", "hepB1_year", "hepB2_year", "hepB3_year",
                              "hib1_year", "hib2_year", "hib3_year",
                              "pneumo1_year", "pneumo2_year", "pneumo3_year",
                              "rota1_year", "rota2_year", "rota3_year"))
  
  #  List for month information
  
  vars_mon <- list(names = c("BCG_mo", "DTP1_mo", "DTP2_mo", "DTP3_mo", "DTP4_mo",
                             "OPV0_mo", "OPV1_mo", "OPV2_mo", "OPV3_mo", "OPV4_mo", 
                             "IPV1_mo", "IPV2_mo", "MCV1_mo", "MCV2_mo",
                             "HepB0_mo", "HepB1_mo", "HepB2_mo", "HepB3_mo",
                             "Hib1_mo", "Hib2_mo", "Hib3_mo",
                             "Pneumo1_mo", "Pneumo2_mo", "Pneumo3_mo",
                             "Rota1_mo", "Rota2_mo", "Rota3_mo"),
                   vars = list(vars_m_BCG, vars_m_DTP1, vars_m_DTP2, vars_m_DTP3, vars_m_DTP4,
                               vars_m_OPV0, vars_m_OPV1, vars_m_OPV2, vars_m_OPV3, vars_m_OPV4,
                               vars_m_IPV1, vars_m_IPV2, vars_m_MCV1, vars_m_MCV2,
                               vars_m_HepB0, vars_m_HepB1, vars_m_HepB2, vars_m_HepB3,
                               vars_m_Hib1, vars_m_Hib2, vars_m_Hib3,
                               vars_m_Pneumo1, vars_m_Pneumo2, vars_m_Pneumo3,
                               vars_m_Rota1, vars_m_Rota2, vars_m_Rota3),
                   labels = c("bcg_month", "dtp1_month", "dtp2_month", "dtp3_month", "dtp4_month",
                              "opv0_month", "opv1_month", "opv2_month", "opv3_month", "opv4_month",
                              "ipv1_month", "ipv2_month", "mcv1_month", "mcv2_month",
                              "hepB0_month", "hepB1_month", "hepB2_month", "hepB3_month",
                              "hib1_month", "hib2_month", "hib3_month",
                              "pneumo1_month", "pneumo2_month", "pneumo3_month",
                              "rota1_month", "rota2_month", "rota3_month"))
  
  # List for day information
  
  vars_day <- list(names = c("BCG_d", "DTP1_d", "DTP2_d", "DTP3_d", "DTP4_d",
                             "OPV0_d", "OPV1_d", "OPV2_d", "OPV3_d", "OPV4_d", 
                             "IPV1_d", "IPV2_d", "MCV1_d", "MCV2_d",
                             "HepB0_d", "HepB1_d", "HepB2_d", "HepB3_d",
                             "Hib1_d", "Hib2_d", "Hib3_d",
                             "Pneumo1_d", "Pneumo2_d", "Pneumo3_d",
                             "Rota1_d", "Rota2_d", "Rota3_d"),
                   vars = list(vars_d_BCG, vars_d_DTP1, vars_d_DTP2, vars_d_DTP3, vars_d_DTP4,
                               vars_d_OPV0, vars_d_OPV1, vars_d_OPV2, vars_d_OPV3, vars_d_OPV4,
                               vars_d_IPV1, vars_d_IPV2, vars_d_MCV1, vars_d_MCV2,
                               vars_d_HepB0, vars_d_HepB1, vars_d_HepB2, vars_d_HepB3,
                               vars_d_Hib1, vars_d_Hib2, vars_d_Hib3,
                               vars_d_Pneumo1, vars_d_Pneumo2, vars_d_Pneumo3,
                               vars_d_Rota1, vars_d_Rota2, vars_d_Rota3),
                   labels = c("bcg_day", "dtp1_day", "dtp2_day", "dtp3_day", "dtp4_day",
                              "opv0_day", "opv1_day", "opv2_day", "opv3_day", "opv4_day",
                              "ipv1_day", "ipv2_day", "mcv1_day", "mcv2_day",
                              "hepB0_day", "hepB1_day", "hepB2_day", "hepB3_day",
                              "hib1_day", "hib2_day", "hib3_day",
                              "pneumo1_day", "pneumo2_day", "pneumo3_day",
                              "rota1_day", "rota2_day", "rota3_day"))
  
  
  #### Pooled vars ####
  
  # Create a variable for each vaccine - combi of: Reference vars from above +
  # The information on the standard DHS vars
  
  ##### General #####
  
  for (vaccine in 1:27) {
    
    number_cols <- dim(vaxdata)[2]
    
    if (vaccine %in% c(5, 10, 12)) {
      
      if(length(unlist(vars_vax[[2]][vaccine])) == 0) {
        add <- NA
      } else {
        
      add <- vaxdata %>%
        select(all_of(unlist(vars_vax[[2]][vaccine]))) %>% as.matrix() %>% rowMaxs(na.rm = TRUE)
      }
      
    } else {
      
      add <- vaxdata %>%
        select(c(vars_vax[[1]][vaccine], all_of(unlist(vars_vax[[2]][vaccine])))) %>%
        as.matrix() %>% rowMaxs(na.rm = TRUE)
      
    }
    
    add[add == "-Inf"] <- NA
    add[add == "Inf"] <- NA
    
    vaxdata <- cbind(vaxdata, add)
    
    colnames(vaxdata)[number_cols+1] <- paste0(vars_vax[[3]][vaccine])
    
  }
  
  ##### Dates #####
  
  # Year
  
  for (vaccine in 1:27) {
    
    number_cols <- dim(vaxdata)[2]
    
    if (vaccine %in% c(5, 10, 12)) {
      
      if(length(unlist(vars_yea[[2]][vaccine])) == 0) {
        add <- NA
      } else {
        
        add <- vaxdata %>%
          select(all_of(unlist(vars_yea[[2]][vaccine]))) %>% as.matrix() %>% rowMins(na.rm = TRUE)
      }
      
    } else {
      
      add <- vaxdata %>%
        select(c(vars_yea[[1]][vaccine], all_of(unlist(vars_yea[[2]][vaccine])))) %>%
        as.matrix() %>% rowMins(na.rm = TRUE)
      
    }
    
    add[add == "-Inf"] <- NA
    add[add == "Inf"] <- NA
    
    vaxdata <- cbind(vaxdata, add)
    
    colnames(vaxdata)[number_cols+1] <- paste0(vars_yea[[3]][vaccine])
    
  }
  
  # Month
  
  for (vaccine in 1:27) {
    
    number_cols <- dim(vaxdata)[2]
    
    if (vaccine %in% c(5, 10, 12)) {
      
      if(length(unlist(vars_mon[[2]][vaccine])) == 0) {
        add <- NA
      } else {
        
        add <- vaxdata %>%
          select( all_of(unlist(vars_mon[[2]][vaccine]))) %>% as.matrix() %>% rowMins(na.rm = TRUE)
      }
      
    } else {
      
      add <- vaxdata %>%
        select(c(vars_mon[[1]][vaccine], all_of(unlist(vars_mon[[2]][vaccine])))) %>%
        as.matrix() %>% rowMins(na.rm = TRUE)
      
    }
    
    add[add == "-Inf"] <- NA
    add[add == "Inf"] <- NA
    
    vaxdata <- cbind(vaxdata, add)
    
    colnames(vaxdata)[number_cols+1] <- paste0(vars_mon[[3]][vaccine])
    
  }
  
  # Day
  
  for (vaccine in 1:27) {
    
    number_cols <- dim(vaxdata)[2]
    
    if (vaccine %in% c(5, 10, 12)) {
      
      if(length(unlist(vars_day[[2]][vaccine])) == 0) {
        add <- NA
      } else {
        
        add <- vaxdata %>%
          select(all_of(unlist(vars_day[[2]][vaccine]))) %>% as.matrix() %>% rowMins(na.rm = TRUE)
      }
      
    } else {
      
      add <- vaxdata %>%
        select(c(vars_day[[1]][vaccine], all_of(unlist(vars_day[[2]][vaccine])))) %>%
        as.matrix() %>% rowMins(na.rm = TRUE)
      
    }
    
    add[add == "-Inf"] <- NA
    add[add == "Inf"] <- NA
    
    vaxdata <- cbind(vaxdata, add)
    
    colnames(vaxdata)[number_cols+1] <- paste0(vars_day[[3]][vaccine])
    
  }
  
  
  #### Clean data ####
  
  # Removing all the original vaccination variables
  # Not keeping original DHS vars for this analyses
  # Only the newly made vars that contain information of all DHSnormal+extra vars
  
  vaxdata <- vaxdata %>%
    select("phase", "survey_year", "int_year", "int_month", "DHSID", "cluster_no", "hh_no", "id", "weight",
           "country_phase", "dhs_country", "iso3", "country", "region", "subregion", "who_region_code",
           "geo_region", "geo_urban", "geo_place",
           "hh_religion", "hh_ethnic", "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation",
           "mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance",
           "total_kids", "birth_order", "dob_month", "dob_year", "sex", "alive", "age", "health_card",
           "bcg", "dtp1", "dtp2", "dtp3", "dtp4",
           "opv0", "opv1", "opv2", "opv3", "opv4",
           "ipv1", "ipv2", "mcv1", "mcv2",
           "hepB0", "hepB1", "hepB2", "hepB3",
           "hib1", "hib2", "hib3",
           "pneumo1", "pneumo2", "pneumo3",
           "rota1", "rota2", "rota3",
           "bcg_year", "dtp1_year", "dtp2_year", "dtp3_year", "dtp4_year",
           "opv0_year", "opv1_year", "opv2_year", "opv3_year", "opv4_year",
           "ipv1_year", "ipv2_year", "mcv1_year", "mcv2_year",
           "hepB0_year", "hepB1_year", "hepB2_year", "hepB3_year",
           "hib1_year", "hib2_year", "hib3_year",
           "pneumo1_year", "pneumo2_year", "pneumo3_year",
           "rota1_year", "rota2_year", "rota3_year",
           "bcg_month", "dtp1_month", "dtp2_month", "dtp3_month", "dtp4_month",
           "opv0_month", "opv1_month", "opv2_month", "opv3_month", "opv4_month",
           "ipv1_month", "ipv2_month", "mcv1_month", "mcv2_month",
           "hepB0_month", "hepB1_month", "hepB2_month", "hepB3_month",
           "hib1_month", "hib2_month", "hib3_month",
           "pneumo1_month", "pneumo2_month", "pneumo3_month",
           "rota1_month", "rota2_month", "rota3_month",
           "bcg_day", "dtp1_day", "dtp2_day", "dtp3_day", "dtp4_day",
           "opv0_day", "opv1_day", "opv2_day", "opv3_day", "opv4_day",
           "ipv1_day", "ipv2_day", "mcv1_day", "mcv2_day",
           "hepB0_day", "hepB1_day", "hepB2_day", "hepB3_day",
           "hib1_day", "hib2_day", "hib3_day",
           "pneumo1_day", "pneumo2_day", "pneumo3_day",
           "rota1_day", "rota2_day", "rota3_day")
  
  assign(paste0("data_", step), vaxdata)

}

rm(step, steps, vaccine, number_cols, add, data, vaxdata)



# MERGE -------------------------------------------------------------------


# Now that we have all the six databases reduced,
# (removed all extra vaccination vars and added information to a single var)
# and with the same columns, APPEND!

if (identical(colnames(data_1), colnames(data_2))) {
  
  if (identical(colnames(data_2), colnames(data_3))) {
    
    if (identical(colnames(data_3), colnames(data_4))) {
      
      if (identical(colnames(data_4), colnames(data_5))) {
        
        if (identical(colnames(data_5), colnames(data_6))) {
          
          if (identical(colnames(data_6), colnames(data_7))) {
            
            if (identical(colnames(data_7), colnames(data_8))) {
              
              data_all <- rbind(data_1, data_2)
              data_all <- rbind(data_all, data_3)
              data_all <- rbind(data_all, data_4)
              data_all <- rbind(data_all, data_5)
              data_all <- rbind(data_all, data_6)
              data_all <- rbind(data_all, data_7)
              data_all <- rbind(data_all, data_8)
              
            } else {cat("REVISE SCRIPT!")}
            
          } else {cat("REVISE SCRIPT!")}
          
        } else {cat("REVISE SCRIPT!")}
        
      } else {cat("REVISE SCRIPT!")}
    
    } else {cat("REVISE SCRIPT!")}
    
  } else {cat("REVISE SCRIPT!")}
  
} else {cat("REVISE SCRIPT!")}

# Save

saveRDS(data_all, file = "Data/Analysis_FirstDataset_BasicVaxIndicators.Rds")
