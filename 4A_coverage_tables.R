#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 4/ Vaccination coverage calcs: store tables for all countries and per country



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(sf)
library(stars)
library(terra)

# Create folder for results

dir.create("Results_Coverage")
dir.create("Results_Coverage/Tables")



# DATA --------------------------------------------------------------------


#### Main data ####

# Read data from previous step

analysis_main <- readRDS(file = "Data/Analysis_FinalDataset_IndividualData.Rds")

# Identify the basic demographic and socio-economic

save_basic <- names(analysis_main)[1:40]


#### Filter ####

# Subsets with data for age-group analysis: children 12-23 mos. / 24-35 mos.

analysis_main_12mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 12mo by the survey, not include
  filter(date_12 < (dint - 60)) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_12,
           v12mo_bcg, v12mo_dtp1, v12mo_dtp2, v12mo_dtp3, v12mo_dtp4, v12mo_dtp_all,
           v12mo_opv0, v12mo_opv1, v12mo_opv2, v12mo_opv3, v12mo_opv4, v12mo_opv_all,
           v12mo_ipv1, v12mo_ipv2, v12mo_mcv1, v12mo_mcv2, v12mo_mcv_all,
           v12mo_hepB0, v12mo_hepB1, v12mo_hepB2, v12mo_hepB3, v12mo_hepB_all,
           v12mo_hib1, v12mo_hib2, v12mo_hib3, v12mo_hib_all,
           v12mo_pneumo1, v12mo_pneumo2, v12mo_pneumo3, v12mo_pneumo_all,
           v12mo_rota1, v12mo_rota2, v12mo_rota3, v12mo_rota_all,
           v12mo_je, v12mo_menA, v12mo_rcv1, v12mo_rcv2, v12mo_yf,
           v12mo_no_vax_all, v12mo_zd_all, v12mo_no_vax_four, v12mo_zd_four))

analysis_main_24mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 24mo by the survey, not include
  filter(date_24 < (dint - 60)) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_24,
           v24mo_bcg, v24mo_dtp1, v24mo_dtp2, v24mo_dtp3, v24mo_dtp4, v24mo_dtp_all,
           v24mo_opv0, v24mo_opv1, v24mo_opv2, v24mo_opv3, v24mo_opv4, v24mo_opv_all,
           v24mo_ipv1, v24mo_ipv2, v24mo_mcv1, v24mo_mcv2, v24mo_mcv_all,
           v24mo_hepB0, v24mo_hepB1, v24mo_hepB2, v24mo_hepB3, v24mo_hepB_all,
           v24mo_hib1, v24mo_hib2, v24mo_hib3, v24mo_hib_all,
           v24mo_pneumo1, v24mo_pneumo2, v24mo_pneumo3, v24mo_pneumo_all,
           v24mo_rota1, v24mo_rota2, v24mo_rota3, v24mo_rota_all,
           v24mo_je, v24mo_menA, v24mo_rcv1, v24mo_rcv2, v24mo_yf,
           v24mo_no_vax_all, v24mo_zd_all, v24mo_no_vax_four, v24mo_zd_four))

analysis_main_36mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 36mo by the survey, not include
  filter(date_36 < (dint - 60)) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_36,
           v36mo_bcg, v36mo_dtp1, v36mo_dtp2, v36mo_dtp3, v36mo_dtp4, v36mo_dtp_all,
           v36mo_opv0, v36mo_opv1, v36mo_opv2, v36mo_opv3, v36mo_opv4, v36mo_opv_all,
           v36mo_ipv1, v36mo_ipv2, v36mo_mcv1, v36mo_mcv2, v36mo_mcv_all,
           v36mo_hepB0, v36mo_hepB1, v36mo_hepB2, v36mo_hepB3, v36mo_hepB_all,
           v36mo_hib1, v36mo_hib2, v36mo_hib3, v36mo_hib_all,
           v36mo_pneumo1, v36mo_pneumo2, v36mo_pneumo3, v36mo_pneumo_all,
           v36mo_rota1, v36mo_rota2, v36mo_rota3, v36mo_rota_all,
           v36mo_je, v36mo_menA, v36mo_rcv1, v36mo_rcv2, v36mo_yf,
           v36mo_no_vax_all, v36mo_zd_all, v36mo_no_vax_four, v36mo_zd_four))

# Subsets with data for overall vaccination status: by 5 years

analysis_main_5yea <- analysis_main %>%
  # Vars of interest
  select(c(all_of(save_basic), year_12,
           bcg, dtp1, dtp2, dtp3, dtp4, opv0, opv1, opv2, opv3, opv4, ipv1, ipv2, mcv1, mcv2,
           hepB0, hepB1, hepB2, hepB3, hib1, hib2, hib3, pneumo1, pneumo2, pneumo3,
           rota1, rota2, rota3, je, menA, rcv1, rcv2, yf))

## Space

rm(analysis_main)
gc()


#### List ####

analysis_main_list <- list(analysis_main_12mo, analysis_main_24mo,
                           analysis_main_36mo, analysis_main_5yea)



# COVERAGE ----------------------------------------------------------------


# Basic functions to get each basic vaccine coverage, and then
# master function to get all coverages, flexible by location to use

vaccines <- c("bcg", "dtp1", "dtp2", "dtp3", "dtp4", "opv0", "opv1", "opv2", "opv3", "opv4",
              "ipv1", "ipv2", "mcv1", "mcv2", "hepB0", "hepB1", "hepB2", "hepB3",
              "hib1", "hib2", "hib3", "pneumo1", "pneumo2", "pneumo3",
              "rota1", "rota2", "rota3", "je", "menA", "rcv1", "rcv2", "yf")

vars_vax_data <- paste0("no_data_", vaccines)
vars_vaccinated <- paste0("no_vax_", vaccines)
vars_prop <- paste0("coverage_", vaccines)
vars_95lo <- paste0("ci95low_", vaccines)
vars_95up <- paste0("ci95upp_", vaccines)


#### Basic functions ####

basic_coverages <- function(data_subset, vars_vaccine) {
  
  # Loop to get coverage
  
  for (v in 1:length(vars_vaccine)) {
    
    data <- length(which(!is.na(data_subset[[vars_vaccine[v]]])))
    vaccinees <- length(which(data_subset[[vars_vaccine[v]]] == 1))
    prop <- round(vaccinees/data, digits = 4)
    
    if (data > 0) {
      
      low <- round(prop.test(vaccinees, data)[[6]][1], digits = 4)
      upp <- round(prop.test(vaccinees, data)[[6]][2], digits = 4)
    
    } else {
      
      prop <- low <- upp <- NA
    } 
    
    # Assign variable names
    
    assign(vars_vax_data[v], data)
    assign(vars_vaccinated[v], vaccinees)
    assign(vars_prop[v], prop)
    assign(vars_95lo[v], low)
    assign(vars_95up[v], upp)
    
  }
  
  # Sum all results
  
  result <- cbind(no_vax_bcg, no_data_bcg, coverage_bcg, ci95low_bcg, ci95upp_bcg, no_vax_dtp1,     
            no_data_dtp1, coverage_dtp1,  ci95low_dtp1, ci95upp_dtp1, no_vax_dtp2, no_data_dtp2,    
            coverage_dtp2, ci95low_dtp2, ci95upp_dtp2, no_vax_dtp3, no_data_dtp3, coverage_dtp3,   
            ci95low_dtp3, ci95upp_dtp3, no_vax_dtp4, no_data_dtp4, coverage_dtp4, ci95low_dtp4,    
            ci95upp_dtp4, no_vax_opv0, no_data_opv0, coverage_opv0, ci95low_opv0, ci95upp_opv0,    
            no_vax_opv1, no_data_opv1, coverage_opv1, ci95low_opv1, ci95upp_opv1, no_vax_opv2,     
            no_data_opv2, coverage_opv2, ci95low_opv2, ci95upp_opv2, no_vax_opv3, no_data_opv3,    
            coverage_opv3,  ci95low_opv3, ci95upp_opv3, no_vax_opv4, no_data_opv4, coverage_opv4,   
            ci95low_opv4, ci95upp_opv4, no_vax_ipv1, no_data_ipv1, coverage_ipv1, ci95low_ipv1,    
            ci95upp_ipv1, no_vax_ipv2, no_data_ipv2, coverage_ipv2, ci95low_ipv2, ci95upp_ipv2,    
            no_vax_mcv1, no_data_mcv1, coverage_mcv1, ci95low_mcv1, ci95upp_mcv1, no_vax_mcv2,     
            no_data_mcv2, coverage_mcv2,  ci95low_mcv2, ci95upp_mcv2, no_vax_hepB0, no_data_hepB0,   
            coverage_hepB0, ci95low_hepB0, ci95upp_hepB0, no_vax_hepB1, no_data_hepB1, coverage_hepB1,  
            ci95low_hepB1,  ci95upp_hepB1, no_vax_hepB2, no_data_hepB2, coverage_hepB2, ci95low_hepB2,   
            ci95upp_hepB2, no_vax_hepB3, no_data_hepB3, coverage_hepB3, ci95low_hepB3, ci95upp_hepB3,   
            no_vax_hib1, no_data_hib1, coverage_hib1, ci95low_hib1, ci95upp_hib1, no_vax_hib2,     
            no_data_hib2, coverage_hib2,  ci95low_hib2, ci95upp_hib2, no_vax_hib3, no_data_hib3,    
            coverage_hib3, ci95low_hib3, ci95upp_hib3, no_vax_pneumo1, no_data_pneumo1,  coverage_pneumo1,
            ci95low_pneumo1, ci95upp_pneumo1, no_vax_pneumo2, no_data_pneumo2, coverage_pneumo2, ci95low_pneumo2, 
            ci95upp_pneumo2, no_vax_pneumo3,  no_data_pneumo3, coverage_pneumo3, ci95low_pneumo3, ci95upp_pneumo3, 
            no_vax_rota1, no_data_rota1,  coverage_rota1, ci95low_rota1,  ci95upp_rota1, no_vax_rota2,    
            no_data_rota2, coverage_rota2, ci95low_rota2, ci95upp_rota2, no_vax_rota3, no_data_rota3,   
            coverage_rota3, ci95low_rota3, ci95upp_rota3,
            no_vax_je, no_data_je, coverage_je, ci95low_je, ci95upp_je,
            no_vax_menA, no_data_menA, coverage_menA, ci95low_menA, ci95upp_menA,
            no_vax_rcv1, no_data_rcv1, coverage_rcv1, ci95low_rcv1, ci95upp_rcv1,
            no_vax_rcv2, no_data_rcv2, coverage_rcv2, ci95low_rcv2, ci95upp_rcv2,
            no_vax_yf, no_data_yf, coverage_yf, ci95low_yf, ci95upp_yf)
  
  return(result)
}


#### By place ####

## To get an evolution per survey

vax_coverage_per_survey <- function(data = data, vars_vaccine = vars_vaccine,
                                    place = c("who_region_code", "region", "subregion", "country", "DHSID")){
  
  # data to rotate between analysis_main_xxmo datasets: by 12-23, 24-35, 36-47 etc
  # vars_vaccine depends on the above
  # place can be who_region_code, region, subregion, country or DHSID
  
  if (place %in% c("who_region_code", "region", "subregion", "country", "DHSID")) {
    
    ## Create objects for loop
    
    # List of countries, regions or other places
    
    place_list <- sort(unique(data[[place]]))
    
    # Vector of results
    
    coverage_result <- data.frame()
    
    ## Loop
    
    for (p in 1:length(place_list)) {
      
      # List of years
      
      years_list <- sort(unique(data[["survey_year"]][data[[place]] == place_list[p]]))
      
      for (y in 1:length(years_list)) {
        
        # Subset to our data of interest
        
        data_subset <- data[data[[place]] == place_list[p] & data[["survey_year"]] == years_list[y],]
        
        # Get the estimates with the definitions above
        
        result_coverages <- basic_coverages(data_subset = data_subset, vars_vaccine = vars_vaccine)
        
        # Summary
        
        result <- cbind(location = place_list[p], year = years_list[y],
                        result_coverages)
        
        # Add to previous results
        
        coverage_result <- rbind(coverage_result, result)
        
      }
      
    }
    
    ## Return
    
    return(coverage_result)
    
    
  } else {
    
    print("'place' argument must be 'who_region_code', 'region', 'subregion', 'country', or 'DHSID'")
  }
  
}

## To get an evolution backdating

vax_coverage_evolution <- function(data = data, year_var, vars_vaccine = vars_vaccine,
                                   place = c("who_region_code", "region", "subregion", "country", "DHSID")){
  
  # data to rotate between analysis_main_xxmo datasets: by 12-23, 24-35, 36-47 etc
  # year_var and vars_vaccine correspond to that
  # place can be who_region_code, region, subregion, country or DHSID
  
  if (place %in% c("who_region_code", "region", "subregion", "country", "DHSID")) {
    
    ## Create objects for loop
    
    # List of countries, regions or other places
    
    place_list <- sort(unique(data[[place]]))
    
    # Vector of results
    
    coverage_result <- data.frame()
    
    ## Loop
    
    for (p in 1:length(place_list)) {
      
      # List of years
      
      years_list <- sort(unique(data[[year_var]][data[[place]] == place_list[p]]))
      
      for (y in 1:length(years_list)) {
        
        # Subset to our data of interest
        
        data_subset <- data[data[[place]] == place_list[p] & data[[year_var]] == years_list[y],]
        
        survey_year <- data_subset[["survey_year"]]
        
        # Get the estimates with the definitions above
        
        result_coverages <- basic_coverages(data_subset = data_subset, vars_vaccine = vars_vaccine)
        
        # Summary
        
        result <- cbind(location = place_list[p], survey_year = survey_year, year = years_list[y],
                        result_coverages)
        
        # Add to previous results
        
        coverage_result <- rbind(coverage_result, result)
        
      }
      
    }
    
    ## Return
    
    return(coverage_result)
    
    
  } else {
    
    print("'place' argument must be 'who_region_code', 'region', 'subregion', 'country', or 'DHSID'")
  }
  
}


#### Tables ####

# Rotations to general dataset or per age cohort

files_list <- c("_12mo", "_24mo", "_36mo", "")

vars_vaccine_list <- list(paste0("v12mo_", vaccines),
                          paste0("v24mo_", vaccines),
                          paste0("v36mo_", vaccines),
                          vaccines)

year_var_list <- c("year_12", "year_24", "year_36")

## General

for (cohort in 1:length(year_var_list)) {
  
  coverage_result <- data.frame()
  
  years_list <- sort(unique(analysis_main_list[[cohort]][[year_var_list[cohort]]]))
  
  for (y in 1:length(years_list)) {
    
    # Subset to our data of interest
    
    data_subset <- analysis_main_list[[cohort]][analysis_main_list[[cohort]][[year_var_list[cohort]]] == years_list[y] & analysis_main_list[[cohort]][["survey_year"]] != 2024,]
    
    # Get the estimates with the definitions above
    
    result_coverages <- basic_coverages(data_subset = data_subset, vars_vaccine = vars_vaccine_list[[cohort]])
    
    # Summary
    
    result <- cbind(year = years_list[y],
                    result_coverages)
    
    # Add to previous results
    
    coverage_result <- rbind(coverage_result, result)
    
  }
  
  write.csv(coverage_result,
            file = paste0("Results_Coverage/Tables/Coverage_General_Evolution", files_list[cohort], ".csv"),
            row.names = FALSE)
}

rm(y, years_list, data_subset, result_coverages, result, coverage_result)

## By location

for (cohort in 1:length(files_list)) {
  
  vax_coverage_per_survey(data = analysis_main_list[[cohort]], place = "who_region_code",
                          vars_vaccine = vars_vaccine_list[[cohort]]) %>%
    write.csv(file = paste0("Results_Coverage/Tables/Coverage_WHORegions_PerSurvey", files_list[cohort], ".csv"),
              row.names = FALSE)
  vax_coverage_per_survey(data = analysis_main_list[[cohort]], place = "country",
                          vars_vaccine = vars_vaccine_list[[cohort]]) %>%
    write.csv(file = paste0("Results_Coverage/Tables/Coverage_Country_PerSurvey", files_list[cohort], ".csv"),
              row.names = FALSE)
  
}
for (cohort in 1:length(year_var_list)) {
  
  vax_coverage_evolution(data = analysis_main_list[[cohort]], place = "who_region_code",
                        vars_vaccine = vars_vaccine_list[[cohort]], year_var = year_var_list[cohort]) %>%
    filter(!(cohort == 1 & year == survey_year)) %>%
    write.csv(file = paste0("Results_Coverage/Tables/Coverage_WHORegions_Evolution", files_list[cohort], ".csv"),
              row.names = FALSE)
  vax_coverage_evolution(data = analysis_main_list[[cohort]], place = "country",
                         vars_vaccine = vars_vaccine_list[[cohort]], year_var = year_var_list[cohort]) %>%
    filter(!(cohort == 1 & year == survey_year)) %>%
    write.csv(file = paste0("Results_Coverage/Tables/Coverage_Country_Evolution", files_list[cohort], ".csv"),
              row.names = FALSE)
  
}
