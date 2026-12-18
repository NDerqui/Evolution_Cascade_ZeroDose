#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 8/ Identification of risk factors associated with no or under vaccination
 


# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(lme4)        # logit with random effect
library(readxl)   
library(readr)       # parse_number
library(rcartocolor)
library(ggpubr)


# Create folder for results

dir.create("Results_Regress")
dir.create("Results_Regress/Tables")



# DATA --------------------------------------------------------------------


#### Import ####

analysis_main <- readRDS(file = "Data/Analysis_FinalDataset_IndividualData.Rds")

save_basic <- names(analysis_main)[1:40]

# Subsets with data for age-group analysis: children 12-23 mos. / 24-35 mos.

analysis_main_12mo <- analysis_main %>%
  mutate(dint = make_date(int_year, int_month, 15)) %>%
  # No forecasting: if children haven't reached 12mo by the survey, not include
  filter(date_12 < (dint - 60)) %>%
  # Only children with data in our vars of interest!
  filter(!is.na(v12mo_bcg) & !is.na(v12mo_dtp_any) & !is.na(v12mo_opv_any) & !is.na(v12mo_mcv1)) %>%
  # Vars of interest
  select(c(all_of(save_basic), year_12,
           v12mo_bcg, v12mo_dtp1, v12mo_dtp2, v12mo_dtp3, v12mo_dtp4, v12mo_dtp_all,
           v12mo_opv0, v12mo_opv1, v12mo_opv2, v12mo_opv3, v12mo_opv4, v12mo_opv_all,
           v12mo_ipv1, v12mo_ipv2, v12mo_mcv1, v12mo_mcv2, v12mo_mcv_all,
           v12mo_hepB0, v12mo_hepB1, v12mo_hepB2, v12mo_hepB3, v12mo_hepB_all,
           v12mo_hib1, v12mo_hib2, v12mo_hib3, v12mo_hib_all,
           v12mo_pneumo1, v12mo_pneumo2, v12mo_pneumo3, v12mo_pneumo_all,
           v12mo_rota1, v12mo_rota2, v12mo_rota3, v12mo_rota_all,
           v12mo_no_vax_all, v12mo_zd_all, v12mo_no_vax_four, v12mo_zd_four)) %>%
  ## Creating zd vars for DTP
  mutate(v12mo_zd_dtp = case_when(v12mo_dtp1 == 1 ~ 0,
                                  v12mo_dtp1 == 0 ~ 1)) %>%
  ## Creating undervaccinated vars
  mutate(v12mo_under1 = case_when(v12mo_no_vax_four == 1 ~ 1,
                                  v12mo_no_vax_four != 1 ~ 0,
                                  !is.na(v12mo_no_vax_four) ~ NA)) %>%
  mutate(v12mo_under2 = case_when(v12mo_no_vax_four == 2 ~ 1,
                                  v12mo_no_vax_four != 2 ~ 0,
                                  !is.na(v12mo_no_vax_four) ~ NA)) %>%
  mutate(v12mo_under3 = case_when(v12mo_no_vax_four == 3 ~ 1,
                                  v12mo_no_vax_four != 3 ~ 0,
                                  !is.na(v12mo_no_vax_four) ~ NA))



# CUT OFFS ----------------------------------------------------------------


outcomes <- c("v12mo_zd_dtp", "v12mo_zd_four")

files <- c("dtp1_zd", "vax4_zd")

folders <- c("DTP-Zero-dose", "Combi4-Zero-dose")


  
# REGRESS -----------------------------------------------------------------


#### Loop #### 

for (outcome in 1:length(outcomes)) {
  
  
  print(outcomes[outcome])
  
  # Create folders for each cut-off
  
  dir.create(paste0("Results_Regress/", folders[outcome]))
  
  
  #### Vars ####
  
  years <- unique(analysis_main_12mo$year_12)
  
  risk_factors <- c("geo_urban",
                    "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation",
                    "mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance",
                    "birth_order", "sex", "health_card")
  
  
  #### Loop vars ####
  
  # Vector to store all results
  
  results_all <- data.frame()
  
  # Loop
  
  for (year in 1:length(years)) {
    
    
    print(years[year])
    
    ## Subset the data for each year
    
    data_subset <- analysis_main_12mo[analysis_main_12mo$year_12 == years[year],]
    
    # Vector to concatenate results
    
    result_year <- data.frame()
    
    
    ## Loop through every variable
    
    for (var in 1:length(risk_factors)) {
      
      
      print(risk_factors[var])
      
      # Start
      
      levels <- levels(data_subset[[risk_factors[var]]])
      
      ### Checkpoint: only further analyses if +1level
      
      if (length(levels) > 1) {
        
        ## Contingency table
        
        table <- table(data_subset[[risk_factors[var]]], data_subset[[outcomes[outcome]]])
        
        ### Checkpoint: only further analyses if risk factor in country
        
        if (dim(table)[2] > 1) {
          
          if (sum(table[, 1]) > length(levels) & sum(table[, 2]) > length(levels)) {
            
            ## Univariable analyses
            
            # Logit
            
            logit <- glm(formula = as.factor(data_subset[[outcomes[outcome]]]) ~ as.factor(data_subset[[risk_factors[var]]]), data = data_subset,
                         family = "binomial")
            
            # Extract data
            
            display <- as.data.frame(logit[["xlevels"]])
            coefs <- exp(cbind(OR = coef(logit), confint(logit)))
            
            # Put together
            
            summary <- matrix(nrow = nrow(display),
                              ncol = 4, data = NA)
            
            summary[, 1] <- display[, 1]
            summary[1,2] <- 1
            
            for (i in 2:nrow(display)) {
              
              summary[i, 2] <- coefs[i, 1]
              summary[i, 3] <- coefs[i, 2]
              summary[i, 4] <- coefs[i, 3]
              
            }
            
            summary <- as.data.frame(summary)
            names(summary)[1] <- "level_labels"
            
            
            ## Put all results together
            
            # cbind
            
            result <- cbind(rep(risk_factors[var], times = length(levels)),
                            levels = c(1:length(levels)), level_labels = levels,
                            table)
            result <- as.data.frame(result)
            
            result <- left_join(result, summary)
            
            # Format as df and colnames
            
            colnames(result) <- c("characteristic", "levels", "level_labels",
                                  "number_Vax", "number_ZeroDose",
                                  "OR", "2.5%", "97.5%")
            
            ## Add to previous results
            
            result_year <- rbind(result_year, result)
            
          }
        }
      }
          
      ## All parenthesis above are checkpoints for enough levels
      ## If not enough levels, simply not add the vars
    }  
    
    ## Add year
    
    result_year <- result_year %>%
      mutate(year = years[year])
    
    
    ## Add to all results
    
    results_all <- rbind(results_all, result_year)
  }
  
  ## Save
  
  write.csv(results_all,
            file = paste0("Results_Regress/Tables/All_", files[outcome], "_regression.csv"),
            row.names = FALSE)
  
  ## Clean
  
  rm(data_subset,
     outcome, year, var, i,
     levels, table, logit, display, coefs,
     summary, result, result_year)
} 
  


# REGRESS COUNTRY --------------------------------------------------------
  

# On the by country, select only a few ones,
# and run by year of survey

countries <- c("Burkina Faso", "Cambodia", "Congo Democratic Republic",
               "Cote d'Ivoire", "Gabon", "Ghana", "India", "Jordan",
               "Kenya", "Lesotho", "Madagascar", "Mali", "Mozambique",
               "Nigeria", "Philippines", "Senegal", "Tanzania")


#### Loop #### 

for (outcome in 1:length(outcomes)) {
  
  
  print(outcomes[outcome])
  
  #### Vars ####
  
  risk_factors <- c("geo_urban",
                    "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation",
                    "mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance",
                    "birth_order", "sex", "health_card")
  
  
  #### Loop vars ####
  
  # Vector to store all results
  
  results_all <- data.frame()
  
  # Loop
  
  for (c in 1:length(countries)) {
    
    
    print(countries[c])
    
    ## Subset the data for each country
    
    data_subset <- analysis_main_12mo[analysis_main_12mo$country == countries[c],]
    
    # Get the survey years for that country
    
    years <- unique(data_subset$survey_year)
    
    # Vector to concatenate results
    
    result_country <- data.frame()
    
    
    ## Loop through every year
    
    for (year in 1:length(years)) {
      
      
      print(years[year])
      
      ## Subset data for every year
      
      data_subset_year <- data_subset[data_subset$survey_year == years[year],]
      
      # Vector to concatenate results
      
      result_year <- data.frame()
      
      
      ## Loop through every variable
      
      for (var in 1:length(risk_factors)) {
        
        levels <- levels(data_subset_year[[risk_factors[var]]])
        
        ### Checkpoint: only further analyses if +1level
        
        if (length(levels) > 1) {
          
          ## Contingency table
          
          table <- table(data_subset_year[[risk_factors[var]]], data_subset_year[[outcomes[outcome]]])
          
          ### Checkpoint: only further analyses if risk factor in country
          
          if (dim(table)[2] > 1) {
            
            if (sum(table[, 1]) > length(levels) & sum(table[, 2]) > length(levels)) {
              
              
              ## Univariable analyses
            
              # Logit
              
              logit <- glm(formula = as.factor(data_subset_year[[outcomes[outcome]]]) ~ as.factor(data_subset_year[[risk_factors[var]]]), data = data_subset_year,
                           family = "binomial")
              
              # Extract data
              
              display <- as.data.frame(logit[["xlevels"]])
              coefs <- exp(cbind(OR = coef(logit), confint(logit)))
              
              # Put together
              
              summary <- matrix(nrow = nrow(display),
                                ncol = 4, data = NA)
              
              summary[, 1] <- display[, 1]
              summary[1,2] <- 1
              
              for (i in 2:nrow(display)) {
                
                summary[i, 2] <- coefs[i, 1]
                summary[i, 3] <- coefs[i, 2]
                summary[i, 4] <- coefs[i, 3]
                
              }
              
              summary <- as.data.frame(summary)
              names(summary)[1] <- "level_labels"
              
              
              ## Put all results together
              
              # cbind
              
              result <- cbind(rep(risk_factors[var], times = length(levels)),
                              levels = c(1:length(levels)), level_labels = levels,
                              table)
              result <- as.data.frame(result)
              
              result <- left_join(result, summary)
              
              # Format as df and colnames
              
              colnames(result) <- c("characteristic", "levels", "level_labels",
                                    "number_Vax", "number_ZeroDose",
                                    "OR", "2.5%", "97.5%")
              
              
              ## Add to previous results
              
              result_year <- rbind(result_year, result)
            } 
            
          }
        }
        
        ## All parenthesis above are checkpoints for enough levels
        ## If not enough levels, simply not add the vars
      }
      
      ## Add the year to all results added
      
      result_year <- result_year %>%
        mutate(year = years[year])
      
      ## Add to all results of that country
      
      result_country <- rbind(result_country, result_year)
    }
    
    
    ## Add the country
    
    result_country <- result_country %>%
      mutate(country = countries[c])
    
    ## Add to all results
    
    results_all <- rbind(results_all, result_country)
  }
  
  ## Save
  
  write.csv(results_all,
            file = paste0("Results_Regress/Tables/Country_", files[outcome], "_regression.csv"),
            row.names = FALSE)
  
  ## Clean
  
  rm(data_subset, data_subset_year,
     outcome, year, c, var, i,
     levels, table, logit, display, coefs,
     summary, result, result_year, result_country)
  
}


# PLOTS -------------------------------------------------------------------


#### All countries ####

## Read all the folders' results

outcomes <- c("v12mo_zd_dtp", "v12mo_zd_four")

files <- c("dtp1_zd", "vax4_zd")

folders <- c("DTP-Zero-dose", "Combi4-Zero-dose")

## Vars

risk_factors <- c("geo_urban",
                  "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation",
                  "mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance",
                  "birth_order", "sex", "health_card")

risk_ids <- c("Urban vs Rural",
              "HH head", "HH wealth quintile", "HH husband occupation", "HH head occupation",
              "Mother's age", "Mother's formal education", "Mother's marital status",
              "Mother's HC knowledge", "Mother's HC permission", "Mother's HC money", "Mother's HC distance",
              "Birth order", "Sex at birth", "Health card")

risk_levels <- list(c("1", "2"),
                    c("1", "2"), c("1", "2", "3", "4", "5"),
                    c("1", "2", "3", "4", "5"), c("1", "2", "3", "4", "5"),
                    c("1", "2", "3", "4", "5", "6", "7"),
                    c("1", "2", "3", "4"), c("1", "2", "3"),
                    c("1", "2", "3"),  c("1", "2", "3"), c("1", "2", "3"), c("1", "2", "3"),
                    c("1", "2", "3", "4", "5"), c("1", "2"),
                    c("1", "2", "3"))

risk_names <- list(c("Urban", "Rural"),
                   c("Male", "Female"), c("Poorest", "Poorer", "Middle", "Richer", "Richest"),
                   c("NoWork", "Professional/Managerial/Clerical/Sales", "Agricultural", "Household/Services", "ManualWork"),
                   c("NoWork", "Professional/Managerial/Clerical/Sales", "Agricultural", "Household/Services", "ManualWork"),
                   c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49"),
                   c("None", "Primary", "Secondary", "Higher"),
                   c("NotMarried", "Married/LivingTogether", "Widow/Divorced/NotLivingTogether"),
                   c("NoProblem", "BigProblem", "NotBigProblem"),
                   c("NoProblem", "BigProblem", "NotBigProblem"),
                   c("NoProblem", "BigProblem", "NotBigProblem"),
                   c("NoProblem", "BigProblem", "NotBigProblem"),
                   c("1", "2", "3", "4", "5"), c("Male", "Female"),
                   c("No", "Yes-Seen", "Yes-NotSeen"))

## Loop through all the folders

for (k in 1:length(folders)) {
  
  
  # For each cut-off
  
  results_all <- read.csv(file = paste0("Results_Regress/Tables/All_", files[k], "_regression.csv"))
  
  plot_list <- list()
  
  
  ## Rename cols
  
  colnames(results_all) <- c("characteristic", "levels", "level_labels",
                             "number_Vax", "number_ZeroDose", "OR", "ciLow", "ciUpp", "year")
  
  ## Loop for all risk factors
    
    for (p in 1:length(risk_factors)) {
      
      plot <- ggplot(data = filter(results_all, year %in% c(2005:2023) &
                                   characteristic == risk_factors[p]),
                     mapping = aes(x = as.factor(year), y = OR, group = as.factor(levels))) +
        geom_line(mapping = aes(color = as.factor(levels))) +
        geom_ribbon(mapping = aes(fill = as.factor(levels),
                                  ymin = ciLow, ymax = ciUpp), alpha = 0.3) +
        geom_hline(data = data.frame(), mapping = aes(yintercept = 1),
                   color = carto_pal(name = "Safe")[1]) +
        scale_color_manual(breaks = risk_levels[[p]],
                           labels = risk_names[[p]],
                           values = carto_pal(name = "Safe")) +
        scale_fill_manual(breaks = risk_levels[[p]],
                          labels = risk_names[[p]],
                          values = carto_pal(name = "Safe")) +
        labs(title = paste0(risk_ids[p]), y = "Odds Ratio for being zero-dose") +
        theme_bw() +
        theme(plot.title = element_text(face = "bold"),
              axis.title.x = element_blank(),
              axis.text.x = element_text(angle = 18),
              legend.title = element_blank(),
              legend.position = "bottom")
      
      plot_list[[length(plot_list)+1]] <- plot
      
      png(filename = paste0("Results_Regress/", folders[k], "/All_risk_factors_", p, ".png"),
        height = 6, width = 9, units = "in", res = 1200)

      print(plot)

      dev.off()

      
    ## Clean
    
    rm(p, plot)
     
    }
  
  # some combined plots
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_1.png"),
      height = 12, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[1]], plot_list[[3]], ncol = 1, labels = c("A", "B")))
  dev.off()
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_2.png"),
      height = 12, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[2]], plot_list[[5]], ncol = 1, labels = c("A", "B")))
  dev.off()
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_3.png"),
      height = 12, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[7]],
                  plot_list[[6]] + coord_cartesian(ylim = c(-0.5, 5)), ncol = 1, labels = c("A", "B")))
  dev.off()
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_4.png"),
      height = 12, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[8]] + coord_cartesian(ylim = c(-0.5, 5)),
                  plot_list[[10]] + coord_cartesian(ylim = c(-0.5, 5)), ncol = 1, labels = c("A", "B")))
  dev.off()
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_5.png"),
      height = 12, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[11]] + coord_cartesian(ylim = c(-0.5, 5)),
                  plot_list[[12]] + coord_cartesian(ylim = c(-0.5, 5)), ncol = 1, labels = c("A", "B")))
  dev.off()
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_6.png"),
      height = 12, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[13]], plot_list[[14]], ncol = 1, labels = c("A", "B")))
  dev.off()
  
  png(filename = paste0("Results_Regress/", folders[k], "/Thesis_risk_factors_7.png"),
      height = 6, width = 9, units = "in", res = 1200)
  print(ggarrange(plot_list[[15]], ncol = 1))
  dev.off()
  
}  


#### By country ####

## Read all the folders' results

files <- c("dtp1_zd", "vax4_zd")

folders <- c("DTP-Zero-dose", "Combi4-Zero-dose")

for (k in 1:length(folders)) {
  
  
  # For each zero-dose definition
  
  results_all <- read.csv(file = paste0("Results_Regress/Tables/Country_", files[k], "_regression.csv")) %>%
    filter(year >= 2000)
  
  dir.create(paste0("Results_Regress/", folders[k], "/Country_detail"))
  
  
  ## Rename cols
  
  colnames(results_all) <- c("characteristic", "levels", "level_labels",
                             "number_Vax", "number_ZeroDose", "OR", "ciLow", "ciUpp", "year", "country")
  ## Vars
  
  risk_factors <- c("geo_urban",
                    "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation",
                    "mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance",
                    "birth_order", "sex", "health_card")
  
  risk_ids <- c("Urban vs Rural",
                "HH head", "HH wealth quintile", "HH husband occupation", "HH head occupation",
                "Mother's age", "Mother's formal education", "Mother's marital status",
                "Mother's HC knowledge", "Mother's HC permission", "Mother's HC money", "Mother's HC distance",
                "Birth order", "Sex at birth", "Health card")
  
  risk_levels <- list(c("1", "2"),
                      c("1", "2"), c("1", "2", "3", "4", "5"),
                      c("1", "2", "3", "4", "5"), c("1", "2", "3", "4", "5"),
                      c("1", "2", "3", "4", "5", "6", "7"),
                      c("1", "2", "3", "4"), c("1", "2", "3"),
                      c("1", "2", "3"),  c("1", "2", "3"), c("1", "2", "3"), c("1", "2", "3"),
                      c("1", "2", "3", "4", "5"), c("1", "2"),
                      c("1", "2", "3"))
  
  risk_names <- list(c("Urban (ref)", "Rural"),
                     c("Male (ref)", "Female"), c("Poorest (ref)", "Poorer", "Middle", "Richer", "Richest"),
                     c("NoWork (ref)", "Professional/Managerial/Clerical/Sales", "Agricultural", "Household/Services", "ManualWork"),
                     c("NoWork (ref)", "Professional/Managerial/Clerical/Sales", "Agricultural", "Household/Services", "ManualWork"),
                     c("15-19 (ref)", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49"),
                     c("None (ref)", "Primary", "Secondary", "Higher"),
                     c("NotMarried (ref)", "Married/LivingTogether", "Widow/Divorced/NotLivingTogether"),
                     c("NoProblem (ref)", "BigProblem", "NotBigProblem"),
                     c("NoProblem (ref)", "BigProblem", "NotBigProblem"),
                     c("NoProblem (ref)", "BigProblem", "NotBigProblem"),
                     c("NoProblem (ref)", "BigProblem", "NotBigProblem"),
                     c("1 (ref)", "2", "3", "4", "5"), c("Male (ref)", "Female"),
                     c("No (ref)", "Yes-Seen", "Yes-NotSeen"))
  
  
  ## Loop over the countries
  
  for (p in 1:length(risk_factors)) {
    
    # Subset to that risk factors and get last two surveys of each country
    
    data_subset <- results_all %>% filter(characteristic == risk_factors[p])
    
    data_subset <- data_subset %>%
      group_by(country) %>%
      filter(year %in% sort(unique(year), decreasing = TRUE)[1:2]) %>%
      ungroup() %>%
      mutate(or_value = case_when(OR == 1 ~ 0, OR != 1 ~ 1))
    
    # Plot
    
    plot <- ggplot(data = filter(data_subset),
           aes(x = year, y = OR, group = as.factor(levels), color = as.factor(levels))) +
      geom_vline(mapping = aes(xintercept = 2020), color = "firebrick", linetype = "dashed") +
      geom_line() +
      geom_hline(mapping = aes(yintercept = 1), color = carto_pal(name = "Safe")[10]) +
      geom_point(aes(shape = as.factor(levels), size = as.factor(or_value))) +
      geom_errorbar(data = filter(data_subset, OR != 1), aes(ymin = ciLow, ymax = ciUpp), width = 0.3) +
      scale_size_manual(breaks = c(0, 1), values = c(0.1, 1.3)) +
      scale_color_manual(breaks = risk_levels[[p]], labels = risk_names[[p]], name = "Levels",
                         values = carto_pal(name = "Safe")[c(10, 2, 3, 8, 4, 7, 1, 11, 5)]) +
      scale_shape_manual(breaks = risk_levels[[p]], labels = risk_names[[p]],
                         values = c(15:17, 3, 0:2, 4,11),  name = "Levels") +
      coord_cartesian(ylim = c(0, 5)) +
      labs(title = paste0(risk_ids[p]), x = "Survey year", y = "Odds Ratio for being zero-dose") +
      theme_bw() +
      theme(plot.title = element_text(face = "bold"), axis.text.x = element_text(angle = 25),
            legend.title = element_blank(), legend.position = "bottom") +
      facet_wrap(. ~ country) + guides(size = "none")
    
    ## Save
    
    png(filename = paste0("Results_Regress/", folders[k], "/Country_detail/", risk_ids[p], ".png"),
        height = 7, width = 10, units = "in", res = 1200)
    
    print(plot)
    
    dev.off()
    
    ## Clean
    
    rm(p, plot)
     
  }
}  
