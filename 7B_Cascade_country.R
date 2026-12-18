#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 7/ Zero-dose and undervacc: estimating prop of children going from one step to next
# Per country - last survey pre- and post-2020



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)
library(ggpubr)

# Create folder for results

dir.create("Results_Evol_Cascade")
dir.create("Results_Evol_Cascade/Country_Cascade")



# DATA --------------------------------------------------------------------


#### Main data ####

# Read data from previous step

analysis_main <- readRDS(file = "Data/Analysis_FinalDataset_IndividualData.Rds")

# Identify the basic demographic and socio-economic

save_basic <- names(analysis_main)[1:39]


#### Filter ####

# Subsets with data for age-group analysis: children 12-23 mos. / 24-35 mos.

analysis_main_12mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 12mo by the survey, not include
  filter(date_12 < dint) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_12,
           v12mo_bcg, v12mo_dtp1, v12mo_dtp2, v12mo_dtp3, v12mo_dtp4, v12mo_dtp_all,
           v12mo_opv0, v12mo_opv1, v12mo_opv2, v12mo_opv3, v12mo_opv4, v12mo_opv_all,
           v12mo_mcv1, v12mo_mcv2, v12mo_mcv_all,
           v12mo_no_vax_all, v12mo_zd_all, v12mo_no_vax_four, v12mo_zd_four,
           date_bcg, date_dtp1, date_mcv1, date_opv1))

analysis_main_12mo <- analysis_main_12mo %>%
  # Focus on surveys with vaccination data...
  filter(!is.na(v12mo_dtp1)) %>%
  # Get latest survey for each country
  group_by(country) %>% mutate(max_year = max(survey_year)) %>% ungroup() %>%
  # Filter countries to those with post-covid survey
  mutate(pos_covid = case_when(max_year > 2020 ~ 1,
                               max_year <= 2020 ~ 0)) %>%
  filter(pos_covid == 1) %>%
  # Get only the latest survey pre-covid (and post-covid if there were +1)
  mutate(pos_covid = case_when(survey_year > 2020 ~ 1,
                               survey_year <= 2020 ~ 0)) %>%
  group_by(country, pos_covid) %>%
  mutate(max_year = max(survey_year)) %>% ungroup() %>%
  filter(survey_year == max_year) %>%
  select(-c(max_year, pos_covid)) %>%
  # Final clean
  filter(!(country %in% c("Bangladesh", "Cameroon", "Gabon", "Guinea",
                          "India", "Liberia", "Niger"))) 

# Finally, add a unique id for each kid to later identify separately
# When doing the ggalluvial, need to uniquely identify each and cannot have repeated numbers between zero-dose and undervacc

analysis_main_12mo$kid_id <- 1:nrow(analysis_main_12mo)


## Space

rm(analysis_main)
gc()



# CASCADE ----------------------------------------------------------------


#### Tables ####

# Function to get tables of which is the first, second, tc. immunisation given
# until reaching whatever undervaccinated status or FIC

cascade_outcomes <- c(0:4)

cascade_titles <- c("Zero-dose", "Undervaccinated w/1", "Undervaccinated w/2",
                    "Undervaccinated w/3", "Fully immunised")

cascade_cleaning_vars <- list(c("vax_1", "vax_2", "vax_3", "vax_4"),
                              c("vax_2", "vax_3", "vax_4"),
                              c("vax_3", "vax_4"),
                              c("vax_4"),
                              c())

cascade_tables <- function(data, subcohort, subcohort_year) {
  
  # A list to store results
  
  result <- data.frame()
  
  # Get the vars depending on age cohort
  
  associated_vars <- paste0(subcohort, c("bcg", "dtp_all", "mcv1", "opv_all"))
  
  # Get data with info on all vaccines vars
  
  data_subset <- data[rowSums(is.na(data[associated_vars])) == 0, ]
  
  # Loop for every step in immunisation
  
  for (step in 1:length(cascade_outcomes)) {
    
    # Get the numbers of unvaccinated / undervaccinated / fully immunised
    
    denominator <- nrow(data_subset)
    
    numerator <- length(which(data_subset[[paste0(subcohort, "no_vax_four")]] == cascade_outcomes[step]))
    
    # Check
    
    if (denominator > 0) {
      
      # Get the proportion and a confidence interval
      
      proportion <- round(numerator/denominator, digits = 4)

      low <- round(prop.test(numerator, denominator)[[6]][1], digits = 4)
      upp <- round(prop.test(numerator, denominator)[[6]][2], digits = 4)

    } else {
      
      proportion <- low <- upp <- NA
      
    } 
    
    # Sum all results
    
    basics <- cbind(cascade_step = cascade_titles[step],
                    children_no = numerator, children_data = denominator,
                    proportion, low, upp)
    
    # Subset to the children in that step
    
    data_subset_step <- data_subset[data_subset[[paste0(subcohort, "no_vax_four")]] == cascade_outcomes[step],]
    
    # Get a variable for the year
    
    data_subset_step$year <- data_subset_step[[subcohort_year]]
    
    # Get the date vars
    
    associated_vars_dates <- c("date_bcg", "date_dtp1", "date_mcv1", "date_opv1")
    
    # Filter (appropriate number of date vars)
    
    data_subset_step <- data_subset_step[rowSums(!is.na(data_subset_step[associated_vars_dates])) == cascade_outcomes[step], ]
    
    # Focus on our variables of interest to pivot
    
    data_subset_step <- data_subset_step %>%
      select(c(year, kid_id, date_bcg, all_of(associated_vars_dates)))
    
    # After id each kid, pivot and sort (careful with vaccines on the same day!)
    
    data_subset_step <- data_subset_step %>%
      pivot_longer(-c(year, kid_id), names_to = "vaccine", values_to = "dates") %>%
      mutate(vaccine = gsub("date_", "", vaccine)) %>%
      # Order vaccines for each kid
      arrange(kid_id, dates, vaccine) %>%
      group_by(kid_id) %>%
      # Assign a unique event number per date
      mutate(event = dense_rank(dates)) %>%
      group_by(kid_id, event) %>%
      # Collapse all vaccines given on the same day
      mutate(vax_group = paste(sort(vaccine), collapse = ", ")) %>%
      ungroup() %>%
      # For each child, order vaccines and spread into columns
      group_by(kid_id) %>%
      mutate(vax_order = row_number()) %>%
      ungroup() %>%
      mutate(vax_label = paste0("vax_", vax_order)) %>%
      select(year, kid_id, vax_label, vax_group)
    
    # Clean, as when date missing (i.e., no vax) it fills the space!
    
    data_subset_step$vax_group[data_subset_step$vax_label %in% cascade_cleaning_vars[[step]]] <- NA
    
    # Put results together
    
    step_result <- cbind(basics, data_subset_step)
    
    ## All steps in one list
    
    result <- rbind(result, step_result)
  }
  
  return(result)
}

## Run the loop for each country

countries <- sort(unique(analysis_main_12mo$country))

# Vector to store results

result_all <- data.frame()

for (c in 1:length(countries)) {
  
  # Run the func filtering by country
  
  result_country <- cascade_tables(data = analysis_main_12mo[analysis_main_12mo$country == countries[c],],
                                   subcohort = "v12mo_", subcohort_year = "survey_year")
  
  # Add results to overall
  
  result_country$country <- paste0(countries[c])
  result_all <- rbind(result_all, result_country)
}

write.csv(result_all,
          file = "Results_Evol_Cascade/Cascade_12mo_ByCountry.csv", row.names = FALSE)
rm(c, result_country)



# PLOTS -------------------------------------------------------------------


### Get data ready ####

cascade_data <- read.csv("Results_Evol_Cascade/Cascade_12mo_ByCountry.csv")

rm(analysis_main_12mo)
gc()

# Some cleaning and separating into cascade steps

plot_data <- cascade_data  %>%
  # Better labeling
  mutate(vax_group = gsub("bcg", "BCG", vax_group)) %>%
  mutate(vax_group = gsub("dtp1", "DTP1", vax_group)) %>%
  mutate(vax_group = gsub("mcv1", "MCV1", vax_group)) %>%
  mutate(vax_group = gsub("opv1", "OPV1", vax_group)) %>%
  mutate(vax_group = gsub(", ", " with ", vax_group)) %>%
  ## Flag the number of combinations to filter those not possible
  # If ZD or U1, no = 0 (although ZD are all already NA);
  # if U2, no <= 1; if U3, no <= 2; if FI, no <= 3 
  mutate(no_combi = str_count(vax_group, pattern = fixed("with"))) %>%
  mutate(flag = case_when(cascade_step == "Undervaccinated w/1" & no_combi > 0 ~ 1,
                          cascade_step == "Undervaccinated w/2" & no_combi > 1 ~ 1,
                          cascade_step == "Undervaccinated w/3" & no_combi > 2 ~ 1,
                          TRUE ~ 0)) %>%
  group_by(kid_id, country) %>% mutate(flag = max(flag)) %>% ungroup() %>%
  filter(flag == 0) %>% select(-c(flag, no_combi)) %>%
  ## Finally, label vax_2, vax_3.. etc. as dropped for undervaccinated
  mutate(vax_group = case_when(cascade_step == "Zero-dose" & vax_label %in% paste0("vax_", 1:4) ~ "Drop",
                               cascade_step == "Undervaccinated w/1" & vax_label %in% paste0("vax_", 2:4) ~ "Drop",
                               cascade_step == "Undervaccinated w/2" & vax_label %in% paste0("vax_", 3:4) ~ "Drop",
                               cascade_step == "Undervaccinated w/3" & vax_label %in% paste0("vax_", 4) ~ "Drop",
                               TRUE ~ vax_group))

### Vars

countries <- sort(unique(plot_data$country))

vars_vax_unique <- unique(plot_data$vax_group)

vars_vax <- c("BCG", "DTP1", "MCV1", "OPV1",
              "DTP1 with OPV1", "Drop")
vars_vax <- c(vars_vax, vars_vax_unique[!(vars_vax_unique %in% vars_vax)])

vars_colors <- c("#E69F00", "#009E73", "#CC79A7", "#0072B2", 
                 "#56B4E9", "#999999",
                 "#D6E8F5", "#DCEFF9", "#D9F0EA",
                 "#F1DDEA", "#E8E8E8", "#F7EDF4",
                 "#FBE7C2", "#FFF1D9", "#EAF6FC", "#E8F6F2")

vars_x <- c("vax_1", "vax_2", "vax_3", "vax_4")
vars_x_lab <- c("First step", "Second step", "Third step", "Fully immunised")


#### Over each survey ####

library(ggalluvial)

# Loop for each country

for (c in 1:length(countries)) {
  
  # Filter data and get the years
  
  data_country <- plot_data[plot_data$country == countries[c],]
  
  years <- sort(unique(data_country$year))
  
  # An object to retrieve
  
  step_plot_list <- list()
  
  for (y in 1:length(years)) {
    
    data_subset <- data_country %>% filter(year == years[y]) %>%
      mutate(vax_group = factor(vax_group, levels = vars_vax, labels = vars_vax))
    n_id <- length(unique(data_subset$kid_id))
    
    plot <- ggplot(data = data_subset,
                   mapping = aes(x = vax_label, alluvium = kid_id,
                                 stratum = vax_group, fill = vax_group)) +
      geom_flow(stat = "alluvium", lode.guidance = "frontback") +
      geom_stratum() +
      scale_fill_manual(breaks = vars_vax, values = vars_colors) +
      scale_y_continuous(limits = c(0, n_id), breaks = seq(0, n_id, by = n_id / 4),
                         labels = scales::label_percent(scale = 100 / n_id)) +
      scale_x_discrete(breaks = vars_x, labels = vars_x_lab) +
      labs(y = "Proportion of children receiving each vaccine on each step",
           title = paste0(countries[c], " - ", years[y])) +
      theme_bw() +
      theme(legend.position = "bottom", legend.title = element_blank(),
            axis.title.x = element_blank(), plot.title = element_text(face = "bold"))
    
    step_plot_list[[length(step_plot_list) + 1]] <- plot
  }
  
  # Getting a plot for that step and that country with both timepoints
  
  step_plot <- ggarrange(plotlist = step_plot_list, nrow = 1, align = "h",
                         common.legend = TRUE, legend = "bottom")
  
  png(file = paste0("Results_Evol_Cascade/Country_Cascade/", gsub(" ", "", countries[c]), "_Cascade_AllSteps.png"),
      height = 6, width = 12, units = "in", res = 1200)
  print(step_plot)
  dev.off()

}


#### Aggregated ####

# Add a var for post-COVID

plot_data <- plot_data %>%
  mutate(pos_covid = case_when(year > 2020 ~ 1,
                               year <= 2020 ~ 0))

pos_covid_labels <- c("Pre-2020 surveys: 2010-2019",
                      "Post-2020 surveys: 2021-2024")

for (i in 1:2) {
  
  data_subset <- plot_data %>% filter(pos_covid == (i - 1)) %>%
    mutate(vax_group = factor(vax_group, levels = vars_vax, labels = vars_vax))
  n_id <- length(unique(data_subset$kid_id))
  
  plot <- ggplot(data = data_subset,
                 mapping = aes(x = vax_label, alluvium = kid_id,
                               stratum = vax_group, fill = vax_group)) +
    geom_flow(stat = "alluvium", lode.guidance = "frontback") +
    geom_stratum() +
    scale_fill_manual(breaks = vars_vax, values = vars_colors) +
    scale_y_continuous(limits = c(0, n_id), breaks = seq(0, n_id, by = n_id / 4),
                       labels = scales::label_percent(scale = 100 / n_id)) +
    scale_x_discrete(breaks = vars_x, labels = vars_x_lab) +
    labs(y = "Proportion of children receiving each vaccine on each step",
         title = paste0(pos_covid_labels[i])) +
    theme_bw() +
    theme(legend.position = "bottom", legend.title = element_blank(),
          axis.title.x = element_blank(), plot.title = element_text(face = "bold"))
  
  png(file = paste0("Results_Evol_Cascade/Country_Cascade/Aggregate_", gsub(" ", "", gsub(":", "", pos_covid_labels[i])), "_Cascade_AllSteps.png"),
      height = 6, width = 12, units = "in", res = 1200)
  print(plot)
  dev.off()
}
rm(i, plot)
