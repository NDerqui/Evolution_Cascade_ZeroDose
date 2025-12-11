#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 6/ Zero-dose and undervacc calcs: store tables for all countries and per country



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(sf)
library(stars)
library(terra)

# Create folder for results

dir.create("Results_Evol_ZeroDose")
dir.create("Results_Evol_ZeroDose/Tables")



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
           v36mo_no_vax_all, v36mo_zd_all, v36mo_no_vax_four, v36mo_zd_four))

# Subsets with data for overall vaccination status: by 5 years

analysis_main_5yea <- analysis_main %>%
  # Vars of interest
  select(c(all_of(save_basic), year_12,
           bcg, dtp1, dtp2, dtp3, dtp4, opv0, opv1, opv2, opv3, opv4, ipv1, ipv2, mcv1, mcv2,
           hepB0, hepB1, hepB2, hepB3, hib1, hib2, hib3, pneumo1, pneumo2, pneumo3,
           rota1, rota2, rota3))

## Space

rm(analysis_main)
gc()


#### List ####

analysis_main_list <- list(analysis_main_12mo, analysis_main_24mo,
                           analysis_main_36mo, analysis_main_5yea)



# ZERO-DOSE ----------------------------------------------------------------


# Basic functions to get each basic vaccine zerodose, and then
# master function to get all zerodoses, flexible by location to use

vaccines <- c("bcg", "dtp1", "dtp2", "dtp3", "dtp4", "opv0", "opv1", "opv2", "opv3", "opv4",
              "ipv1", "ipv2", "mcv1", "mcv2", "hepB0", "hepB1", "hepB2", "hepB3",
              "hib1", "hib2", "hib3", "pneumo1", "pneumo2", "pneumo3",
              "rota1", "rota2", "rota3")

vars_vax_data <- paste0("no_data_", vaccines)
vars_vaccinated <- paste0("no_unvax_", vaccines)
vars_prop <- paste0("zerodose_", vaccines)
vars_95lo <- paste0("ci95low_", vaccines)
vars_95up <- paste0("ci95upp_", vaccines)


#### Basic functions ####

## ZD by only one vaccine

basic_zd <- function(data_subset, vars_vaccine) {
  
  # Loop to get zerodose
  
  for (v in 1:length(vars_vaccine)) {
    
    data <- length(which(!is.na(data_subset[[vars_vaccine[v]]])))
    unvaccinees <- length(which(data_subset[[vars_vaccine[v]]] == 0))
    prop <- round(unvaccinees/data, digits = 4)
    
    if (data > 0) {
      
      low <- round(prop.test(unvaccinees, data)[[6]][1], digits = 4)
      upp <- round(prop.test(unvaccinees, data)[[6]][2], digits = 4)
    
    } else {
      
      prop <- low <- upp <- NA
    } 
    
    # Assign variable names
    
    assign(vars_vax_data[v], data)
    assign(vars_vaccinated[v], unvaccinees)
    assign(vars_prop[v], prop)
    assign(vars_95lo[v], low)
    assign(vars_95up[v], upp)
    
  }
  
  # Sum all results
  
  result <- cbind(no_unvax_bcg, no_data_bcg, zerodose_bcg, ci95low_bcg, ci95upp_bcg, no_unvax_dtp1,     
            no_data_dtp1, zerodose_dtp1,  ci95low_dtp1, ci95upp_dtp1, no_unvax_dtp2, no_data_dtp2,    
            zerodose_dtp2, ci95low_dtp2, ci95upp_dtp2, no_unvax_dtp3, no_data_dtp3, zerodose_dtp3,   
            ci95low_dtp3, ci95upp_dtp3, no_unvax_dtp4, no_data_dtp4, zerodose_dtp4, ci95low_dtp4,    
            ci95upp_dtp4, no_unvax_opv0, no_data_opv0, zerodose_opv0, ci95low_opv0, ci95upp_opv0,    
            no_unvax_opv1, no_data_opv1, zerodose_opv1, ci95low_opv1, ci95upp_opv1, no_unvax_opv2,     
            no_data_opv2, zerodose_opv2, ci95low_opv2, ci95upp_opv2, no_unvax_opv3, no_data_opv3,    
            zerodose_opv3,  ci95low_opv3, ci95upp_opv3, no_unvax_opv4, no_data_opv4, zerodose_opv4,   
            ci95low_opv4, ci95upp_opv4, no_unvax_ipv1, no_data_ipv1, zerodose_ipv1, ci95low_ipv1,    
            ci95upp_ipv1, no_unvax_ipv2, no_data_ipv2, zerodose_ipv2, ci95low_ipv2, ci95upp_ipv2,    
            no_unvax_mcv1, no_data_mcv1, zerodose_mcv1, ci95low_mcv1, ci95upp_mcv1, no_unvax_mcv2,     
            no_data_mcv2, zerodose_mcv2,  ci95low_mcv2, ci95upp_mcv2, no_unvax_hepB0, no_data_hepB0,   
            zerodose_hepB0, ci95low_hepB0, ci95upp_hepB0, no_unvax_hepB1, no_data_hepB1, zerodose_hepB1,  
            ci95low_hepB1,  ci95upp_hepB1, no_unvax_hepB2, no_data_hepB2, zerodose_hepB2, ci95low_hepB2,   
            ci95upp_hepB2, no_unvax_hepB3, no_data_hepB3, zerodose_hepB3, ci95low_hepB3, ci95upp_hepB3,   
            no_unvax_hib1, no_data_hib1, zerodose_hib1, ci95low_hib1, ci95upp_hib1, no_unvax_hib2,     
            no_data_hib2, zerodose_hib2,  ci95low_hib2, ci95upp_hib2, no_unvax_hib3, no_data_hib3,    
            zerodose_hib3, ci95low_hib3, ci95upp_hib3, no_unvax_pneumo1, no_data_pneumo1,  zerodose_pneumo1,
            ci95low_pneumo1, ci95upp_pneumo1, no_unvax_pneumo2, no_data_pneumo2, zerodose_pneumo2, ci95low_pneumo2, 
            ci95upp_pneumo2, no_unvax_pneumo3,  no_data_pneumo3, zerodose_pneumo3, ci95low_pneumo3, ci95upp_pneumo3, 
            no_unvax_rota1, no_data_rota1,  zerodose_rota1, ci95low_rota1,  ci95upp_rota1, no_unvax_rota2,    
            no_data_rota2, zerodose_rota2, ci95low_rota2, ci95upp_rota2, no_unvax_rota3, no_data_rota3,   
            zerodose_rota3, ci95low_rota3, ci95upp_rota3)
  
  return(result)
}

# ZD by using multiple vaccines

composite_zd <- function(data, subcohort) {
  
  # Get the vars depending on age cohort
  
  associated_vars <- paste0(subcohort, c("bcg", "dtp_all", "mcv1", "opv_all"))
  
  # Get data with info on all vaccines vars
  
  data_subset <- data[rowSums(is.na(data[associated_vars])) == 0, ]
  
  # Get the numbers of unvaccinated / undervaccinated
  
  denominator <- nrow(data_subset)
  
  unvaccinees <- length(which(data_subset[[paste0(subcohort, "no_vax_four")]] == 0))
  undervacc_1 <- length(which(data_subset[[paste0(subcohort, "no_vax_four")]] == 1))
  undervacc_2 <- length(which(data_subset[[paste0(subcohort, "no_vax_four")]] == 2))
  undervacc_3 <- length(which(data_subset[[paste0(subcohort, "no_vax_four")]] == 3))
  full_vaccin <- length(which(data_subset[[paste0(subcohort, "no_vax_four")]] == 4))
  
  # Get the proportion and a confidence interval
  
  prop_zd <- round(unvaccinees/denominator, digits = 4)
  prop_u1 <- round(undervacc_1/denominator, digits = 4)
  prop_u2 <- round(undervacc_2/denominator, digits = 4)
  prop_u3 <- round(undervacc_3/denominator, digits = 4)
  prop_fi <- round(full_vaccin/denominator, digits = 4)
  
  # Check
  
  if (denominator > 0) {
    
    low_zd <- round(prop.test(unvaccinees, denominator)[[6]][1], digits = 4)
    upp_zd <- round(prop.test(unvaccinees, denominator)[[6]][2], digits = 4)
    
    low_u1 <- round(prop.test(undervacc_1, denominator)[[6]][1], digits = 4)
    upp_u1 <- round(prop.test(undervacc_1, denominator)[[6]][2], digits = 4)
    
    low_u2 <- round(prop.test(undervacc_2, denominator)[[6]][1], digits = 4)
    upp_u2 <- round(prop.test(undervacc_2, denominator)[[6]][2], digits = 4)
    
    low_u3 <- round(prop.test(undervacc_3, denominator)[[6]][1], digits = 4)
    upp_u3 <- round(prop.test(undervacc_3, denominator)[[6]][2], digits = 4)
    
    low_fi <- round(prop.test(full_vaccin, denominator)[[6]][1], digits = 4)
    upp_fi <- round(prop.test(full_vaccin, denominator)[[6]][2], digits = 4)
    
  } else {
    
    prop_zd <- prop_u1 <- prop_u2 <- prop_u3 <- prop_fi <- NA
    low_zd <- low_u1 <- low_u2 <- low_u3 <- low_fi <- NA
    upp_zd <- upp_u1 <- upp_u2 <- upp_u3 <- upp_fi <- NA
  } 
  
  # Sum all results
  
  result <- cbind(denominator,
                  unvaccinees, prop_zd, low_zd, upp_zd,
                  undervacc_1, prop_u1, low_u1, upp_u1,
                  undervacc_2, prop_u2, low_u2, upp_u2,
                  undervacc_3, prop_u3, low_u3, upp_u3,
                  full_vaccin, prop_fi, low_fi, upp_fi)
  
  return(result)
}


#### By place ####

## To get an evolution per survey

vax_zerodose_per_survey <- function(data = data, vars_vaccine = vars_vaccine, subcohort,
                                    place = c("who_region_code", "region", "subregion", "country", "DHSID")){
  
  # data to rotate between analysis_main_xxmo datasets: by 12-23, 24-35, 36-47 etc
  # vars_vaccine depends on the above
  # place can be who_region_code, region, subregion, country or DHSID
  
  if (place %in% c("who_region_code", "region", "subregion", "country", "DHSID")) {
    
    ## Create objects for loop
    
    # List of countries, regions or other places
    
    place_list <- sort(unique(data[[place]]))
    
    # Vector of results
    
    zerodose_result <- data.frame()
    
    ## Loop
    
    for (p in 1:length(place_list)) {
      
      # List of years
      
      years_list <- sort(unique(data[["int_year"]][data[[place]] == place_list[p]]))
      
      for (y in 1:length(years_list)) {
        
        # Subset to our data of interest
        
        data_subset <- data[data[[place]] == place_list[p] & data[["int_year"]] == years_list[y],]
        
        # Get the estimates with the definitions above
        
        result_zerodose <- basic_zd(data_subset = data_subset, vars_vaccine = vars_vaccine)
        result_comp_zd <- composite_zd(data = data_subset, subcohort = subcohort)
        
        # Summary
        
        result <- cbind(location = place_list[p], year = years_list[y],
                        result_zerodose, result_comp_zd)
        
        # Add to previous results
        
        zerodose_result <- rbind(zerodose_result, result)
        
      }
      
    }
    
    ## Return
    
    return(zerodose_result)
    
    
  } else {
    
    print("'place' argument must be 'who_region_code', 'region', 'subregion', 'country', or 'DHSID'")
  }
  
}

## To get an evolution backdating

vax_zerodose_evolution <- function(data = data, year_var, vars_vaccine = vars_vaccine, subcohort,
                                   place = c("who_region_code", "region", "subregion", "country", "DHSID")){
  
  # data to rotate between analysis_main_xxmo datasets: by 12-23, 24-35, 36-47 etc
  # year_var and vars_vaccine correspond to that
  # place can be who_region_code, region, subregion, country or DHSID
  
  if (place %in% c("who_region_code", "region", "subregion", "country", "DHSID")) {
    
    ## Create objects for loop
    
    # List of countries, regions or other places
    
    place_list <- sort(unique(data[[place]]))
    
    # Vector of results
    
    zerodose_result <- data.frame()
    
    ## Loop
    
    for (p in 1:length(place_list)) {
      
      # List of years
      
      years_list <- sort(unique(data[[year_var]][data[[place]] == place_list[p]]))
      
      for (y in 1:length(years_list)) {
        
        # Subset to our data of interest
        
        data_subset <- data[data[[place]] == place_list[p] & data[[year_var]] == years_list[y],]
        
        # Get the estimates with the definitions above
        
        result_zerodose <- basic_zd(data_subset = data_subset, vars_vaccine = vars_vaccine)
        result_comp_zd <- composite_zd(data = data_subset, subcohort = subcohort)
        
        # Summary
        
        result <- cbind(location = place_list[p], year = years_list[y],
                        result_zerodose, result_comp_zd)
        
        # Add to previous results
        
        zerodose_result <- rbind(zerodose_result, result)
        
      }
      
    }
    
    ## Return
    
    return(zerodose_result)
    
    
  } else {
    
    print("'place' argument must be 'who_region_code', 'region', 'subregion', 'country', or 'DHSID'")
  }
  
}


#### Tables ####

# Rotations to general dataset or per age cohort

files_list <- c("_12mo", "_24mo", "_36mo")

vars_vaccine_list <- list(paste0("v12mo_", vaccines),
                          paste0("v24mo_", vaccines),
                          paste0("v36mo_", vaccines))

year_var_list <- c("year_12", "year_24", "year_36")

cohort_vars <- c("v12mo_", "v24mo_", "v36mo_")


### General tables

## General, no evolution

for (cohort in 1:length(year_var_list)) {
  
  zerodose_result <- data.frame()
  
  # Subset to last 20 years
  
  data_subset <- analysis_main_list[[cohort]][analysis_main_list[[cohort]][[year_var_list[cohort]]] >= 2005 & analysis_main_list[[cohort]][["survey_year"]] != 2024,]
  
  # Get the estimates with the definitions above
  
  result_zd <- basic_zd(data_subset = data_subset, vars_vaccine = vars_vaccine_list[[cohort]])
  result_comp_zd <- composite_zd(data = data_subset, subcohort = cohort_vars[cohort])
  
  # Summary
  
  result <- cbind(year = "Since 2005", result_zd, result_comp_zd)
  
  # Add the two together
  
  zerodose_result <- rbind(zerodose_result, result)
  
  # Subset to last 15 years
  
  data_subset <- analysis_main_list[[cohort]][analysis_main_list[[cohort]][[year_var_list[cohort]]] >= 2010 & analysis_main_list[[cohort]][["survey_year"]] != 2024,]
  
  # Get the estimates with the definitions above
  
  result_zd <- basic_zd(data_subset = data_subset, vars_vaccine = vars_vaccine_list[[cohort]])
  result_comp_zd <- composite_zd(data = data_subset, subcohort = cohort_vars[cohort])
  
  # Summary
  
  result <- cbind(year = "Since 2010", result_zd, result_comp_zd)
  
  # Add the two together
  
  zerodose_result <- rbind(zerodose_result, result)
  
  # Save
  
  write.csv(zerodose_result,
            file = paste0("Results_Evol_ZeroDose/Tables/ZeroDose_General_", files_list[cohort], ".csv"),
            row.names = FALSE)
}

## General evolution

for (cohort in 1:length(year_var_list)) {
  
  zerodose_result <- data.frame()
  
  years_list <- sort(unique(analysis_main_list[[cohort]][[year_var_list[cohort]]]))
  
  for (y in 1:length(years_list)) {
    
    # Subset to our data of interest
    
    data_subset <- analysis_main_list[[cohort]][analysis_main_list[[cohort]][[year_var_list[cohort]]] == years_list[y] & analysis_main_list[[cohort]][["survey_year"]] != 2024,]
    
    # Get the estimates with the definitions above
    
    result_zd <- basic_zd(data_subset = data_subset, vars_vaccine = vars_vaccine_list[[cohort]])
    result_comp_zd <- composite_zd(data = data_subset, subcohort = cohort_vars[cohort])
    
    # Summary
    
    result <- cbind(year = years_list[y],
                    result_zd, result_comp_zd)
    
    # Add to previous results
    
    zerodose_result <- rbind(zerodose_result, result)
    
  }
  
  write.csv(zerodose_result,
            file = paste0("Results_Evol_ZeroDose/Tables/ZeroDose_General_Evolution", files_list[cohort], ".csv"),
            row.names = FALSE)
}

rm(y, years_list, data_subset, result_zerodose, result, zerodose_result)


### By WHO reg or country

## By location

for (cohort in 1:length(files_list)) {
  
  vax_zerodose_per_survey(data = analysis_main_list[[cohort]], place = "who_region_code",
                          vars_vaccine = vars_vaccine_list[[cohort]], subcohort = cohort_vars[cohort]) %>%
    write.csv(file = paste0("Results_Evol_ZeroDose/Tables/ZeroDose_WHORegions_PerSurvey", files_list[cohort], ".csv"),
              row.names = FALSE)
  
  vax_zerodose_per_survey(data = analysis_main_list[[cohort]], place = "country",
                          vars_vaccine = vars_vaccine_list[[cohort]], subcohort = cohort_vars[cohort]) %>%
    write.csv(file = paste0("Results_Evol_ZeroDose/Tables/ZeroDose_Country_PerSurvey", files_list[cohort], ".csv"),
              row.names = FALSE)
  
}

for (cohort in 1:length(year_var_list)) {
  
  vax_zerodose_evolution(data = analysis_main_list[[cohort]], place = "who_region_code",
                        vars_vaccine = vars_vaccine_list[[cohort]],
                        year_var = year_var_list[cohort],
                        subcohort = cohort_vars[cohort]) %>%
    group_by(location) %>% mutate(max_year = max(year)) %>% ungroup() %>%
    filter(!(cohort == 1 & year == max_year)) %>% select(-max_year) %>%
    write.csv(file = paste0("Results_Evol_ZeroDose/Tables/ZeroDose_WHORegions_Evolution", files_list[cohort], ".csv"),
              row.names = FALSE)
  
  vax_zerodose_evolution(data = analysis_main_list[[cohort]], place = "country",
                         vars_vaccine = vars_vaccine_list[[cohort]],
                         year_var = year_var_list[cohort],
                         subcohort = cohort_vars[cohort]) %>%
    group_by(location) %>% mutate(max_year = max(year)) %>% ungroup() %>%
    filter(!(cohort == 1 & year == max_year)) %>% select(-max_year) %>%
    write.csv(file = paste0("Results_Evol_ZeroDose/Tables/ZeroDose_Country_Evolution", files_list[cohort], ".csv"),
              row.names = FALSE)
  
}