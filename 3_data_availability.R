#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 3/ Basic tables with data available



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)

# Folder for results

dir.create("Data_Available")



# DATA --------------------------------------------------------------------


#### Main data ####

# Read data from previous step

analysis_main <- readRDS(file = "Data/Analysis_FinalDataset_IndividualData.Rds")

# Identify the basic demographic and socio-economic

save_basic <- names(analysis_main)[1:40]


#### Variables ####

vars_vax = c("bcg", "dtp1", "dtp2", "dtp3", "dtp4",
             "opv0", "opv1", "opv2", "opv3", "opv4",
             "ipv1", "ipv2", "mcv1", "mcv2",
             "hepB0", "hepB1", "hepB2", "hepB3",
             "hib1", "hib2", "hib3",
             "pneumo1", "pneumo2", "pneumo3",
             "rota1", "rota2", "rota3")



# BASIC -------------------------------------------------------------------


## Country - year

country_year <- analysis_main %>%
  group_by(country, survey_year) %>%
  filter(row_number() == 1) %>%
  ungroup() %>%
  select(country, survey_year) %>%
  arrange(country, survey_year)

write.csv(country_year %>%
            group_by(country) %>%
            mutate(surveys = toString(survey_year)) %>%
            filter(row_number() == 1) %>%
            ungroup() %>% select(-survey_year), "Data_Available/year_country.csv", row.names = FALSE)


## No of surveyed children

# List of vars for data

vars_data = c("no_children_data_bcg", "no_children_data_dtp1", "no_children_data_dtp2", "no_children_data_dtp3", "no_children_data_dtp4",
              "no_children_data_opv0", "no_children_data_opv1", "no_children_data_opv2", "no_children_data_opv3", "no_children_data_opv4",
              "no_children_data_ipv1", "no_children_data_ipv2", "no_children_data_mcv1", "no_children_data_mcv2",
              "no_children_data_hepB0", "no_children_data_hepB1", "no_children_data_hepB2", "no_children_data_hepB3",
              "no_children_data_hib1", "no_children_data_hib2", "no_children_data_hib3",
              "no_children_data_pneumo1", "no_children_data_pneumo2", "no_children_data_pneumo3",
              "no_children_data_rota1", "no_children_data_rota2", "no_children_data_rota3")

vars_prop = c("prop_data_bcg", "prop_data_dtp1", "prop_data_dtp2", "prop_data_dtp3", "prop_data_dtp4",
              "prop_data_opv0", "prop_data_opv1", "prop_data_opv2", "prop_data_opv3", "prop_data_opv4",
              "prop_data_ipv1", "prop_data_ipv2", "prop_data_mcv1", "prop_data_mcv2",
              "prop_data_hepB0", "prop_data_hepB1", "prop_data_hepB2", "prop_data_hepB3",
              "prop_data_hib1", "prop_data_hib2", "prop_data_hib3",
              "prop_data_pneumo1", "prop_data_pneumo2", "prop_data_pneumo3",
              "prop_data_rota1", "prop_data_rota2", "prop_data_rota3")

# List of countries

countries <- sort(unique(analysis_main$country))

# Vector for results

data_available <- data.frame()

# Loop without country

for (c in 1:1) {
  
  # Subset the data
  
  data_subset_country <- analysis_main[,]
  
  # Get number of survey year
  
  years <- sort(unique(data_subset_country$survey_year))
  
  # Vector for results
  
  result_country <- data.frame()
  
  # Loop over years
  
  for (y in 1:length(years)) {
    
    # Subset the data
    
    data_subset_year <- data_subset_country[data_subset_country$survey_year == years[y],]
    
    # Total number of children
    
    total_children <- nrow(data_subset_year)
    
    total_male <- nrow(data_subset_year[data_subset_year$sex == "Male",])
    
    total_female <- nrow(data_subset_year[data_subset_year$sex == "Female",])
    
    # Loop over data vars to see vax data availability
    
    for (v in 1:length(vars_vax)) {
      
      add <- nrow(data_subset_year[!is.na(data_subset_year[[vars_vax[v]]]),])
      
      assign(vars_data[v], add)
      
      add2 <- round(add/total_children, digits = 4)
      
      assign(vars_prop[v], add2)
      
      rm(add, add2)
      
    }
    
    result_year <- cbind(country = "All",
                         year = years[y],
                         total_children, total_male, total_female,
                         no_children_data_bcg, prop_data_bcg, no_children_data_dtp1, prop_data_dtp1, no_children_data_dtp2, prop_data_dtp2, no_children_data_dtp3,   
                         prop_data_dtp3, no_children_data_dtp4, prop_data_dtp4, no_children_data_opv0, prop_data_opv0, no_children_data_opv1, prop_data_opv1,      
                         no_children_data_opv2, prop_data_opv2, no_children_data_opv3, prop_data_opv3, no_children_data_opv4, prop_data_opv4, no_children_data_ipv1,   
                         prop_data_ipv1, no_children_data_ipv2, prop_data_ipv2, no_children_data_mcv1, prop_data_mcv1, no_children_data_mcv2, prop_data_mcv2,      
                         no_children_data_hepB0, prop_data_hepB0, no_children_data_hepB1, prop_data_hepB1, no_children_data_hepB2, prop_data_hepB2, no_children_data_hepB3, 
                         prop_data_hepB3, no_children_data_hib1, prop_data_hib1, no_children_data_hib2, prop_data_hib2, no_children_data_hib3, prop_data_hib3,      
                         no_children_data_pneumo1, prop_data_pneumo1, no_children_data_pneumo2, prop_data_pneumo2, no_children_data_pneumo3, prop_data_pneumo3, no_children_data_rota1,
                         prop_data_rota1, no_children_data_rota2, prop_data_rota2, no_children_data_rota3, prop_data_rota3)
    
    # Add to previous results
    
    result_country <- rbind(result_country, result_year)
    
    # Clean
    
    rm(total_children, total_male, total_female,
       no_children_data_bcg, prop_data_bcg, no_children_data_dtp1, prop_data_dtp1, no_children_data_dtp2, prop_data_dtp2, no_children_data_dtp3,   
       prop_data_dtp3, no_children_data_dtp4, prop_data_dtp4, no_children_data_opv0, prop_data_opv0, no_children_data_opv1, prop_data_opv1,      
       no_children_data_opv2, prop_data_opv2, no_children_data_opv3, prop_data_opv3, no_children_data_opv4, prop_data_opv4, no_children_data_ipv1,   
       prop_data_ipv1, no_children_data_ipv2, prop_data_ipv2, no_children_data_mcv1, prop_data_mcv1, no_children_data_mcv2, prop_data_mcv2,      
       no_children_data_hepB0, prop_data_hepB0, no_children_data_hepB1, prop_data_hepB1, no_children_data_hepB2, prop_data_hepB2, no_children_data_hepB3, 
       prop_data_hepB3, no_children_data_hib1, prop_data_hib1, no_children_data_hib2, prop_data_hib2, no_children_data_hib3, prop_data_hib3,      
       no_children_data_pneumo1, prop_data_pneumo1, no_children_data_pneumo2, prop_data_pneumo2, no_children_data_pneumo3, prop_data_pneumo3, no_children_data_rota1,
       prop_data_rota1, no_children_data_rota2, prop_data_rota2, no_children_data_rota3, prop_data_rota3)
    
  }
  
  # Add to previous result
  
  data_available <- rbind(data_available, result_country)
  
}


# Loop

for (c in 1:length(countries)) {
  
  # Subset the data
  
  data_subset_country <- analysis_main[analysis_main$country == countries[c],]
  
  # Get number of survey year
  
  years <- sort(unique(data_subset_country$survey_year))
  
  # Vector for results
  
  result_country <- data.frame()
  
  # Loop over years
  
  for (y in 1:length(years)) {
    
    # Subset the data
    
    data_subset_year <- data_subset_country[data_subset_country$survey_year == years[y],]
    
    # Total number of children
    
    total_children <- nrow(data_subset_year)
    
    total_male <- nrow(data_subset_year[data_subset_year$sex == "Male",])
    
    total_female <- nrow(data_subset_year[data_subset_year$sex == "Female",])
    
    # Loop over data vars to see vax data availability
    
    for (v in 1:length(vars_vax)) {
      
      add <- nrow(data_subset_year[!is.na(data_subset_year[[vars_vax[v]]]),])
      
      assign(vars_data[v], add)
      
      add2 <- round(add/total_children, digits = 4)
      
      assign(vars_prop[v], add2)
      
      rm(add, add2)
      
    }
    
    result_year <- cbind(country = countries[c],
                         year = years[y],
                         total_children, total_male, total_female,
                         no_children_data_bcg, prop_data_bcg, no_children_data_dtp1, prop_data_dtp1, no_children_data_dtp2, prop_data_dtp2, no_children_data_dtp3,   
                         prop_data_dtp3, no_children_data_dtp4, prop_data_dtp4, no_children_data_opv0, prop_data_opv0, no_children_data_opv1, prop_data_opv1,      
                         no_children_data_opv2, prop_data_opv2, no_children_data_opv3, prop_data_opv3, no_children_data_opv4, prop_data_opv4, no_children_data_ipv1,   
                         prop_data_ipv1, no_children_data_ipv2, prop_data_ipv2, no_children_data_mcv1, prop_data_mcv1, no_children_data_mcv2, prop_data_mcv2,      
                         no_children_data_hepB0, prop_data_hepB0, no_children_data_hepB1, prop_data_hepB1, no_children_data_hepB2, prop_data_hepB2, no_children_data_hepB3, 
                         prop_data_hepB3, no_children_data_hib1, prop_data_hib1, no_children_data_hib2, prop_data_hib2, no_children_data_hib3, prop_data_hib3,      
                         no_children_data_pneumo1, prop_data_pneumo1, no_children_data_pneumo2, prop_data_pneumo2, no_children_data_pneumo3, prop_data_pneumo3, no_children_data_rota1,
                         prop_data_rota1, no_children_data_rota2, prop_data_rota2, no_children_data_rota3, prop_data_rota3)
    
    # Add to previous results
    
    result_country <- rbind(result_country, result_year)
    
    # Clean
    
    rm(total_children, total_male, total_female,
       no_children_data_bcg, prop_data_bcg, no_children_data_dtp1, prop_data_dtp1, no_children_data_dtp2, prop_data_dtp2, no_children_data_dtp3,   
       prop_data_dtp3, no_children_data_dtp4, prop_data_dtp4, no_children_data_opv0, prop_data_opv0, no_children_data_opv1, prop_data_opv1,      
       no_children_data_opv2, prop_data_opv2, no_children_data_opv3, prop_data_opv3, no_children_data_opv4, prop_data_opv4, no_children_data_ipv1,   
       prop_data_ipv1, no_children_data_ipv2, prop_data_ipv2, no_children_data_mcv1, prop_data_mcv1, no_children_data_mcv2, prop_data_mcv2,      
       no_children_data_hepB0, prop_data_hepB0, no_children_data_hepB1, prop_data_hepB1, no_children_data_hepB2, prop_data_hepB2, no_children_data_hepB3, 
       prop_data_hepB3, no_children_data_hib1, prop_data_hib1, no_children_data_hib2, prop_data_hib2, no_children_data_hib3, prop_data_hib3,      
       no_children_data_pneumo1, prop_data_pneumo1, no_children_data_pneumo2, prop_data_pneumo2, no_children_data_pneumo3, prop_data_pneumo3, no_children_data_rota1,
       prop_data_rota1, no_children_data_rota2, prop_data_rota2, no_children_data_rota3, prop_data_rota3)
    
  }
  
  # Add to previous result
  
  data_available <- rbind(data_available, result_country)
  
}

# Clean

rm(data_subset_country, data_subset_year, result_country, result_year)
rm(years, c, y , v)

# Save

write.csv(data_available, "Data_Available/NoChildren_VaxData_Country.csv", row.names = FALSE)


