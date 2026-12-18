#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 7/ Zero-dose and undervacc: estimating prop of children going from one step to next



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)
library(ggpubr)

# Create folder for results

dir.create("Results_Evol_Cascade")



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

analysis_main_24mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 24mo by the survey, not include
  filter(date_24 < dint) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_24,
           v24mo_bcg, v24mo_dtp1, v24mo_dtp2, v24mo_dtp3, v24mo_dtp4, v24mo_dtp_all,
           v24mo_opv0, v24mo_opv1, v24mo_opv2, v24mo_opv3, v24mo_opv4, v24mo_opv_all,
           v24mo_mcv1, v24mo_mcv2, v24mo_mcv_all,
           v24mo_no_vax_all, v24mo_zd_all, v24mo_no_vax_four, v24mo_zd_four,
           date_bcg, date_dtp1, date_mcv1, date_opv1))

analysis_main_36mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 36mo by the survey, not include
  filter(date_36 < dint) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_36,
           v36mo_bcg, v36mo_dtp1, v36mo_dtp2, v36mo_dtp3, v36mo_dtp4, v36mo_dtp_all,
           v36mo_opv0, v36mo_opv1, v36mo_opv2, v36mo_opv3, v36mo_opv4, v36mo_opv_all,
           v36mo_mcv1, v36mo_mcv2, v36mo_mcv_all,
           v36mo_no_vax_all, v36mo_zd_all, v36mo_no_vax_four, v36mo_zd_four,
           date_bcg, date_dtp1, date_mcv1, date_opv1))


## Space

rm(analysis_main)
gc()


#### List ####

analysis_main_list <- list(analysis_main_12mo, analysis_main_24mo,
                           analysis_main_36mo)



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
    
    # Focus on our variables of interest to pivot
    
    data_subset_step <- data_subset_step %>%
      select(c(year, date_bcg, date_dtp1, date_mcv1, date_opv1)) %>%
      mutate(kid_id = seq(1:nrow(data_subset_step)))
    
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

## Save for the v12mo cohort only 

write.csv(cascade_tables(data = analysis_main_list[[1]],
                         subcohort = "v12mo_", subcohort_year = "year_12"),
          file = "Results_Evol_Cascade/Cascade_12mo.csv", row.names = FALSE)



# PLOTS -------------------------------------------------------------------


### Get data ready ####

cascade_data <- read.csv("Results_Evol_Cascade/Cascade_12mo.csv")

rm(analysis_main_12mo, analysis_main_24mo, analysis_main_36mo,
   analysis_main_list)

# Some cleaning and separating into cascade steps

cascade_data <- cascade_data  %>%
  mutate(flag = case_when(vax_group == "bcg, dtp1, mcv1, opv1" ~ 1,
                          vax_group != "bcg, dtp1, mcv1, opv1" ~ 0)) %>%
  group_by(kid_id) %>% mutate(flag = max(flag, na.rm = TRUE)) %>% ungroup() %>%
  filter(flag == 0 | is.na(flag)) %>% select(-flag) %>%
  mutate(vax_group = case_when(vax_group == "bcg" ~ "BCG",
                               vax_group == "dtp1" ~ "DTP1",
                               vax_group == "mcv1" ~ "MCV1",
                               vax_group == "opv1" ~ "OPV1",
                               vax_group == "dtp1, opv1" ~ "DTP1 with OPV1",
                               !(vax_group == "bcg" | vax_group == "dtp1" |
                                   vax_group == "mcv1" | vax_group == "opv1" |
                                   vax_group == "dtp1, opv1") ~ "Other combination"))

plot_1_data <- cascade_data %>%
  filter(cascade_step == "Undervaccinated w/1") %>%
  filter(vax_label == "vax_1") %>%
  filter(vax_group != "Other combination" & vax_group != "DTP1 with OPV1")

plot_2_data <- cascade_data %>%
  filter(cascade_step == "Undervaccinated w/2") %>%
  filter(vax_label == "vax_1" | vax_label == "vax_2")

plot_3_data <- cascade_data %>%
  filter(cascade_step == "Undervaccinated w/3") %>%
  filter(vax_label == "vax_1" | vax_label == "vax_2" | vax_label == "vax_3")

plot_4_data <- cascade_data %>%
  filter(cascade_step == "Fully immunised")

plots_cascade_list_data <- list(plot_1_data, plot_2_data,
                                plot_3_data, plot_4_data)

### Vars

vars_vax <- c("BCG", "DTP1", "MCV1", "OPV1", "DTP1 with OPV1",
              "Other combination")

vars_colors <- c(carto_pal(name = "OrYel")[4], carto_pal(name = "Safe")[4],
                 carto_pal(name = "Safe")[2], carto_pal(name = "Safe")[5],
                 carto_pal(name = "TealGrn")[4], "lightgrey")

vars_x <- c("vax_1", "vax_2", "vax_3", "vax_4")
vars_x_lab <- c("First step", "Second step", "Third step", "Fully immunised")

years <- c(2015, 2019, 2022)


#### Over selected years years ####

library(ggalluvial)

## Object to store

master_plot_list <- list()

## Loop through all the steps

for (step in 1:3) {
  
  # Get data for that step
  
  data <- plots_cascade_list_data[[step]]
  
  # An object to retrieve
  
  step_plot_list <- list()
  
  for (y in 1:length(years)) {
    
    data_subset <- data %>% filter(year == years[y])
    n_id <- length(unique(data_subset$kid_id))
    
    plot <- ggplot(data = data_subset,
           mapping = aes(x = vax_label, alluvium = kid_id,
                         stratum = vax_group, fill = vax_group)) +
      geom_flow(stat = "alluvium", lode.guidance = "frontback") +
      geom_stratum() +
      scale_fill_manual(breaks = vars_vax, values = vars_colors) +
      scale_y_continuous(label = scales::percent_format(scale = 100 / n_id)) +
      scale_x_discrete(breaks = vars_x, labels = vars_x_lab) +
      labs(y = "Proportion of children receiving each vaccine on each step",
           title = paste0(years[y])) +
      theme_bw() +
      theme(legend.position = "bottom", legend.title = element_blank(),
            axis.title.x = element_blank(), plot.title = element_text(face = "bold")) +
      guides(fill = guide_legend(nrow = 1))
    
    step_plot_list[[length(step_plot_list) + 1]] <- plot
  }
  
  # Getting a master plot for that step
  
  step_plot <- ggarrange(plotlist = step_plot_list, nrow = 1, align = "h",
                         common.legend = TRUE, legend = "bottom")
  
  master_plot_list[[length(master_plot_list) + 1]] <- step_plot
  
  png(file = paste0("Results_Evol_Cascade/Cascade_", step,".png"),
      height = 6, width = 12, units = "in", res = 1200)
  print(step_plot)
  dev.off()
}
