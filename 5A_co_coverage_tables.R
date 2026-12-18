#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 5/ Co-coverage: How does DTP1 coverage relate to other vaccines coverage?
# We have this as % of children, who receiving DTP1 or not receiving DTP1,
# also receive X / Y / Z. Aggregate all countries, and per country.



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)

# Folder for results

dir.create("Results_Co_Coverage")
dir.create("Results_Co_Coverage/Tables")



# DATA --------------------------------------------------------------------


#### Main data ####

# Read data from previous step

analysis_main <- readRDS(file = "Data/Analysis_FinalDataset_IndividualData.Rds")

# Get date of interview to avoid forecasting in year_12/year_24 estimates

analysis_main <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15))

# Identify the basic demographic and socio-economic

save_basic <- names(analysis_main)[1:40]


#### Variables ####

# Our vaccines of interest

vars_vax_basic <- c("bcg", "dtp1", "dtp3",
                    "mcv1", "mcv2", "opv1", "opv3",
                    "hepB0", "hepB1", "hepB3", "hib1", "hib3",
                    "pneumo1", "pneumo3", "rota1", "rota2")

vars_vax_title <- c("BCG", "DTP1", "DTP3", "MCV1", "MCV2", "OPV1", "OPV3",
                    "HepB-BD", "HepB1", "HepB3", "Hib1", "Hib3", "PCV1", "PCV3",
                    "RV1", "RV2")



# LOOP -----------------------------------------------------------


# First, estimate no_children with DTP1 data
# Then, get the children who receive or not receive DTP1
# Among those, get the ones that receive other vaccines


# Per country, per survey year


#### By country ####

# List of countries

countries <- sort(unique(analysis_main$country))

# Vector for results

final_result <- data.frame()

# Loop with country

for (c in 1:length(countries)) {
  
  # Subset the data to that country
  
  data_subset_country <- analysis_main[analysis_main$country == countries[c],]
  
  # Get number of survey year for that country
  
  years <- sort(unique(data_subset_country$survey_year))
  
  # Vector for results
  
  result_country <- data.frame()
  
  # Loop over years
  
  for (y in 1:length(years)) {
    
    # Subset the data to that year survey
    
    data_subset_year <- data_subset_country[data_subset_country$survey_year == years[y],]
    
    # Get the number of children with DTP data
    
    data_subset_year_vax_data <- data_subset_year[!is.na(data_subset_year[["dtp1"]]),]
    
    total_children_dtp <- nrow(data_subset_year_vax_data) # No of children with dtp1 DATA
    
    # Get children VACCINATED / NOT VACCINATED for DTP1 - our marker of interest
    
    data_subset_year_vax_yes <- data_subset_year[!is.na(data_subset_year[["dtp1"]]) & data_subset_year[["dtp1"]] == 1,]
    data_subset_year_vax_no <- data_subset_year[!is.na(data_subset_year[["dtp1"]]) & data_subset_year[["dtp1"]] == 0,]
    
    # Get the numbers of cross vaccination
    
    total_children_yes <- nrow(data_subset_year_vax_yes) # No of children VAX with dtp1
    total_children_no <- nrow(data_subset_year_vax_no) # No of children NOT VAX with dtp1
    
    ## Checkpoint for data in that vaccine in that year
    
    if (total_children_yes != 0 & total_children_no != 0) {
      
      # Vector to store results
      
      add_yes <- data.frame(total_children_dtp, "TRUE", total_children_yes,
                            total_children_yes/total_children_dtp)
      add_no <- data.frame(total_children_dtp, "FALSE", total_children_no,
                           total_children_no/total_children_dtp)
      
      # Loop over data vars to see vax data availability
      
      for (v in 1:length(vars_vax_basic)) {
        
       # Add the proportion of DTP1-pos and DTP1-neg who have each vaccine
        
        add_yes <- cbind(add_yes,
                         nrow(data_subset_year_vax_yes[!is.na(data_subset_year_vax_yes[[vars_vax_basic[v]]]) & data_subset_year_vax_yes[[vars_vax_basic[v]]] == 1,])/total_children_yes)
        
        add_no <- cbind(add_no,
                         nrow(data_subset_year_vax_no[!is.na(data_subset_year_vax_no[[vars_vax_basic[v]]]) & data_subset_year_vax_no[[vars_vax_basic[v]]] == 1,])/total_children_no)
      }
      
      # Join together
      
      colnames(add_yes) <- colnames(add_no) <- c("no_dtp1_data", "dtp1_received",
                                                 "no_dtp1_outcome", "dtp1_coverage",
                                                 paste0("received_", vars_vax_basic))
      
      result_year <- rbind(add_yes, add_no)
      
      # Add to previous results from that country
      
      result_country <- rbind(result_country, cbind(country = countries[c],
                                                    year = years[y],
                                                    result_year))
    
    }
  }
  
  # Add to final results
  
  final_result <- rbind(final_result, result_country)
  
}

# Clean

rm(v, data_subset_year_vax_data, data_subset_year_vax_yes, data_subset_year_vax_no,
   total_children_dtp, total_children_yes, total_children_no, add_yes, add_no,
   y, result_year, data_subset_year,
   c, result_country, data_subset_country, years)

# Save

write.csv(final_result, "Results_Co_Coverage/Tables/Country_CrossVaccinationPercentage.csv", row.names = FALSE)


#### By year_12 country ####

# List of countries

countries <- sort(unique(analysis_main$country))

# Vector for results

final_result <- data.frame()

# Loop with country

for (c in 1:length(countries)) {
  
  # Subset the data to that country
  
  data_subset_country <- analysis_main[analysis_main$country == countries[c],] %>%
    # No forecasting (i.e. not account children for whose year of being 12-23 is close to or after the survey)
    filter(date_12 < (dint - 60))
  
  # Get number of survey year for that country
  
  years <- sort(unique(data_subset_country$year_12))
  
  # Vector for results
  
  result_country <- data.frame()
  
  # Loop over years
  
  for (y in 1:length(years)) {
    
    # Subset the data to that year survey
    
    data_subset_year <- data_subset_country[data_subset_country$year_12 == years[y],]
    
    survey_year <- max(data_subset_year$survey_year)
    
    # Get the number of children with DTP data
    
    data_subset_year_vax_data <- data_subset_year[!is.na(data_subset_year[["v12mo_dtp1"]]),]
    
    total_children_dtp <- nrow(data_subset_year_vax_data) # No of children with dtp1 DATA
    
    # Get children VACCINATED / NOT VACCINATED for DTP1 - our marker of interest
    
    data_subset_year_vax_yes <- data_subset_year[!is.na(data_subset_year[["v12mo_dtp1"]]) & data_subset_year[["v12mo_dtp1"]] == 1,]
    data_subset_year_vax_no <- data_subset_year[!is.na(data_subset_year[["v12mo_dtp1"]]) & data_subset_year[["v12mo_dtp1"]] == 0,]
    
    # Get the numbers of cross vaccination
    
    total_children_yes <- nrow(data_subset_year_vax_yes) # No of children VAX with dtp1
    total_children_no <- nrow(data_subset_year_vax_no) # No of children NOT VAX with dtp1
    
    ## Checkpoint for data in that vaccine in that year
    
    if (total_children_yes != 0 & total_children_no != 0) {
      
      # Vector to store results
      
      add_yes <- data.frame(total_children_dtp, "TRUE", total_children_yes,
                            total_children_yes/total_children_dtp)
      add_no <- data.frame(total_children_dtp, "FALSE", total_children_no,
                           total_children_no/total_children_dtp)
      
      # Loop over data vars to see vax data availability
      
      vars_vax <- paste0("v12mo_", vars_vax_basic)
      
      for (v in 1:length(vars_vax)) {
        
        # Add the proportion of DTP1-pos and DTP1-neg who have each vaccine
        
        add_yes <- cbind(add_yes,
                         nrow(data_subset_year_vax_yes[!is.na(data_subset_year_vax_yes[[vars_vax[v]]]) & data_subset_year_vax_yes[[vars_vax[v]]] == 1,])/total_children_yes)
        
        add_no <- cbind(add_no,
                        nrow(data_subset_year_vax_no[!is.na(data_subset_year_vax_no[[vars_vax[v]]]) & data_subset_year_vax_no[[vars_vax[v]]] == 1,])/total_children_no)
      }
      
      # Join together
      
      colnames(add_yes) <- colnames(add_no) <- c("no_dtp1_data", "dtp1_received",
                                                 "no_dtp1_outcome", "dtp1_coverage",
                                                 paste0("received_", vars_vax))
      
      result_year <- rbind(add_yes, add_no)
      
      # Add to previous results from that country
      
      result_country <- rbind(result_country, cbind(country = countries[c],
                                                    survey_year = survey_year,
                                                    year_estimate = years[y],
                                                    result_year))
      
    }
  }
  
  # Add to final results
  
  final_result <- rbind(final_result, result_country)
  
}

# Clean

rm(v, data_subset_year_vax_data, data_subset_year_vax_yes, data_subset_year_vax_no,
   total_children_dtp, total_children_yes, total_children_no, add_yes, add_no,
   y, result_year, data_subset_year,
   c, result_country, data_subset_country, years)

# Save

write.csv(final_result, "Results_Co_Coverage/Tables/Country_CrossVaccinationPercentage_at12mo.csv", row.names = FALSE)


#### By year_24 country ####

# List of countries

countries <- sort(unique(analysis_main$country))

# Vector for results

final_result <- data.frame()

# Loop with country

for (c in 1:length(countries)) {
  
  # Subset the data to that country
  
  data_subset_country <- analysis_main[analysis_main$country == countries[c],] %>%
    # No forecasting (i.e. not account children for whose year of being 24-35 is close to or after the survey)
    filter(date_24 < (dint - 60))
  
  # Get number of survey year for that country
  
  years <- sort(unique(data_subset_country$year_24))
  
  # Vector for results
  
  result_country <- data.frame()
  
  # Loop over years
  
  for (y in 1:length(years)) {
    
    # Subset the data to that year survey
    
    data_subset_year <- data_subset_country[data_subset_country$year_24 == years[y],]
    
    survey_year <- max(data_subset_year$survey_year)
    
    # Get the number of children with DTP data
    
    data_subset_year_vax_data <- data_subset_year[!is.na(data_subset_year[["v24mo_dtp1"]]),]
    
    total_children_dtp <- nrow(data_subset_year_vax_data) # No of children with dtp1 DATA
    
    # Get children VACCINATED / NOT VACCINATED for DTP1 - our marker of interest
    
    data_subset_year_vax_yes <- data_subset_year[!is.na(data_subset_year[["v24mo_dtp1"]]) & data_subset_year[["v24mo_dtp1"]] == 1,]
    data_subset_year_vax_no <- data_subset_year[!is.na(data_subset_year[["v24mo_dtp1"]]) & data_subset_year[["v24mo_dtp1"]] == 0,]
    
    # Get the numbers of cross vaccination
    
    total_children_yes <- nrow(data_subset_year_vax_yes) # No of children VAX with dtp1
    total_children_no <- nrow(data_subset_year_vax_no) # No of children NOT VAX with dtp1
    
    ## Checkpoint for data in that vaccine in that year
    
    if (total_children_yes != 0 & total_children_no != 0) {
      
      # Vector to store results
      
      add_yes <- data.frame(total_children_dtp, "TRUE", total_children_yes,
                            total_children_yes/total_children_dtp)
      add_no <- data.frame(total_children_dtp, "FALSE", total_children_no,
                           total_children_no/total_children_dtp)
      
      # Loop over data vars to see vax data availability
      
      vars_vax <- paste0("v24mo_", vars_vax_basic)
      
      for (v in 1:length(vars_vax)) {
        
        # Add the proportion of DTP1-pos and DTP1-neg who have each vaccine
        
        add_yes <- cbind(add_yes,
                         nrow(data_subset_year_vax_yes[!is.na(data_subset_year_vax_yes[[vars_vax[v]]]) & data_subset_year_vax_yes[[vars_vax[v]]] == 1,])/total_children_yes)
        
        add_no <- cbind(add_no,
                        nrow(data_subset_year_vax_no[!is.na(data_subset_year_vax_no[[vars_vax[v]]]) & data_subset_year_vax_no[[vars_vax[v]]] == 1,])/total_children_no)
      }
      
      # Join together
      
      colnames(add_yes) <- colnames(add_no) <- c("no_dtp1_data", "dtp1_received",
                                                 "no_dtp1_outcome", "dtp1_coverage",
                                                 paste0("received_", vars_vax))
      
      result_year <- rbind(add_yes, add_no)
      
      # Add to previous results from that country
      
      result_country <- rbind(result_country, cbind(country = countries[c],
                                                    survey_year = survey_year,
                                                    year_estimate = years[y],
                                                    result_year))
      
    }
  }
  
  # Add to final results
  
  final_result <- rbind(final_result, result_country)
  
}

# Clean

rm(v, data_subset_year_vax_data, data_subset_year_vax_yes, data_subset_year_vax_no,
   total_children_dtp, total_children_yes, total_children_no, add_yes, add_no,
   y, result_year, data_subset_year,
   c, result_country, data_subset_country, years)

# Save

write.csv(final_result, "Results_Co_Coverage/Tables/Country_CrossVaccinationPercentage_at24mo.csv", row.names = FALSE)



# LOOP GENERAL ------------------------------------------------------------


#### By year_12 ####

# Vector for results

final_result <- data.frame()

# Subset the data as if were a country (to keep same code as much as possible)

data_subset <- analysis_main[,]

# Get number of survey year for that country

years <- sort(unique(data_subset$year_12))

# Loop over years

for (y in 1:length(years)) {
  
  # Subset the data to that year survey
  
  data_subset_year <- data_subset[data_subset$year_12 == years[y],] %>%
    # No forecasting (i.e. not account children for whose year of being 12-23 is close to or after the survey)
    filter(date_12 < (dint - 60))
  
  # Get the number of children with DTP data
  
  data_subset_year_vax_data <- data_subset_year[!is.na(data_subset_year[["v12mo_dtp1"]]),]
  
  total_children_dtp <- nrow(data_subset_year_vax_data) # No of children with dtp1 DATA
  
  # Get children VACCINATED / NOT VACCINATED for DTP1 - our marker of interest
  
  data_subset_year_vax_yes <- data_subset_year[!is.na(data_subset_year[["v12mo_dtp1"]]) & data_subset_year[["v12mo_dtp1"]] == 1,]
  data_subset_year_vax_no <- data_subset_year[!is.na(data_subset_year[["v12mo_dtp1"]]) & data_subset_year[["v12mo_dtp1"]] == 0,]
  
  # Get the numbers of cross vaccination
  
  total_children_yes <- nrow(data_subset_year_vax_yes) # No of children VAX with dtp1
  total_children_no <- nrow(data_subset_year_vax_no) # No of children NOT VAX with dtp1
  
  ## Checkpoint for data in that vaccine in that year
  
  if (total_children_yes != 0 & total_children_no != 0) {
    
    # Vector to store results
    
    add_yes <- data.frame(total_children_dtp, "TRUE", total_children_yes,
                          total_children_yes/total_children_dtp)
    add_no <- data.frame(total_children_dtp, "FALSE", total_children_no,
                         total_children_no/total_children_dtp)
    
    # Loop over data vars to see vax data availability
    
    vars_vax <- paste0("v12mo_", vars_vax_basic)
    
    for (v in 1:length(vars_vax)) {
      
      # Add the proportion of DTP1-pos and DTP1-neg who have each vaccine
      
      add_yes <- cbind(add_yes,
                       nrow(data_subset_year_vax_yes[!is.na(data_subset_year_vax_yes[[vars_vax[v]]]) & data_subset_year_vax_yes[[vars_vax[v]]] == 1,])/total_children_yes)
      
      add_no <- cbind(add_no,
                      nrow(data_subset_year_vax_no[!is.na(data_subset_year_vax_no[[vars_vax[v]]]) & data_subset_year_vax_no[[vars_vax[v]]] == 1,])/total_children_no)
    }
    
    # Join together
    
    colnames(add_yes) <- colnames(add_no) <- c("no_dtp1_data", "dtp1_received",
                                               "no_dtp1_outcome", "dtp1_coverage",
                                               paste0("received_", vars_vax))
    
    result_year <- rbind(add_yes, add_no)
    
    # Add to previous results from that country
    
    final_result <- rbind(final_result, cbind(year = years[y],
                                              result_year))
    
  }
}


# Clean

rm(v, data_subset_year_vax_data, data_subset_year_vax_yes, data_subset_year_vax_no,
   total_children_dtp, total_children_yes, total_children_no, add_yes, add_no,
   y, result_year, data_subset_year, data_subset_country, years)

# Save

write.csv(final_result, "Results_Co_Coverage/Tables/General_CrossVaccinationPercentage_at12mo.csv", row.names = FALSE)


#### By year_24 ####

# Vector for results

final_result <- data.frame()

# Subset the data as if were a country (to keep same code as much as possible)

data_subset <- analysis_main[,]

# Get number of survey year for that country

years <- sort(unique(data_subset$year_24))

# Loop over years

for (y in 1:length(years)) {
  
  # Subset the data to that year survey
  
  data_subset_year <- data_subset[data_subset$year_24 == years[y],] %>%
    # No forecasting (i.e. not account children for whose year of being 24-35 is close to or after the survey)
    filter(date_24 < (dint - 60))
  
  # Get the number of children with DTP data
  
  data_subset_year_vax_data <- data_subset_year[!is.na(data_subset_year[["v24mo_dtp1"]]),]
  
  total_children_dtp <- nrow(data_subset_year_vax_data) # No of children with dtp1 DATA
  
  # Get children VACCINATED / NOT VACCINATED for DTP1 - our marker of interest
  
  data_subset_year_vax_yes <- data_subset_year[!is.na(data_subset_year[["v24mo_dtp1"]]) & data_subset_year[["v24mo_dtp1"]] == 1,]
  data_subset_year_vax_no <- data_subset_year[!is.na(data_subset_year[["v24mo_dtp1"]]) & data_subset_year[["v24mo_dtp1"]] == 0,]
  
  # Get the numbers of cross vaccination
  
  total_children_yes <- nrow(data_subset_year_vax_yes) # No of children VAX with dtp1
  total_children_no <- nrow(data_subset_year_vax_no) # No of children NOT VAX with dtp1
  
  ## Checkpoint for data in that vaccine in that year
  
  if (total_children_yes != 0 & total_children_no != 0) {
    
    # Vector to store results
    
    add_yes <- data.frame(total_children_dtp, "TRUE", total_children_yes,
                          total_children_yes/total_children_dtp)
    add_no <- data.frame(total_children_dtp, "FALSE", total_children_no,
                         total_children_no/total_children_dtp)
    
    # Loop over data vars to see vax data availability
    
    vars_vax <- paste0("v24mo_", vars_vax_basic)
    
    for (v in 1:length(vars_vax)) {
      
      # Add the proportion of DTP1-pos and DTP1-neg who have each vaccine
      
      add_yes <- cbind(add_yes,
                       nrow(data_subset_year_vax_yes[!is.na(data_subset_year_vax_yes[[vars_vax[v]]]) & data_subset_year_vax_yes[[vars_vax[v]]] == 1,])/total_children_yes)
      
      add_no <- cbind(add_no,
                      nrow(data_subset_year_vax_no[!is.na(data_subset_year_vax_no[[vars_vax[v]]]) & data_subset_year_vax_no[[vars_vax[v]]] == 1,])/total_children_no)
    }
    
    # Join together
    
    colnames(add_yes) <- colnames(add_no) <- c("no_dtp1_data", "dtp1_received",
                                               "no_dtp1_outcome", "dtp1_coverage",
                                               paste0("received_", vars_vax))
    
    result_year <- rbind(add_yes, add_no)
    
    # Add to previous results from that country
    
    final_result <- rbind(final_result, cbind(year = years[y],
                                              result_year))
    
  }
}


# Clean

rm(v, data_subset_year_vax_data, data_subset_year_vax_yes, data_subset_year_vax_no,
   total_children_dtp, total_children_yes, total_children_no, add_yes, add_no,
   y, result_year, data_subset_year, data_subset_country, years)

# Save

write.csv(final_result, "Results_Co_Coverage/Tables/General_CrossVaccinationPercentage_at24mo.csv", row.names = FALSE)
