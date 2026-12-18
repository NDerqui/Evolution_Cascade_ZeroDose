#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 5/ Co-coverage: How does DTP1 coverage relate to other vaccines coverage?
# Per country - chose last survey



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)
library(ggpubr)



# DATA ALL COUNTRIES -------------------------------------------------------


#### Main data ####

## Read data from previous step

analysis_main_12 <- read.csv("Results_Co_Coverage/Tables/Country_CrossVaccinationPercentage_at12mo.csv") %>%
  mutate(cohort = "At 12-23 mos.")
analysis_main_24 <- read.csv("Results_Co_Coverage/Tables/Country_CrossVaccinationPercentage_at24mo.csv") %>%
  mutate(cohort = "At 24-35 mos.")

names(analysis_main_12) <- gsub("v12mo_", "", names(analysis_main_12))
names(analysis_main_24) <- gsub("v24mo_", "", names(analysis_main_24))

analysis_main <- rbind(analysis_main_12, analysis_main_24)

# Only last survey and last estimate of each

analysis_main <- analysis_main %>%
  # Create a var for the last survey
  group_by(country, cohort) %>% mutate(max_year = max(year_estimate, na.rm = TRUE)) %>% ungroup() %>%
  # Only plot estimates for the last survey
  filter(year_estimate == max_year) %>% select(-max_year)

# Solve some inconsistencies manually

analysis_main$survey_year[analysis_main$country == "Cameroon"] <- 2019
analysis_main$survey_year[analysis_main$country == "Togo"] <- 2014
analysis_main <- analysis_main[analysis_main$country != "Pakistan",]


#### Clean ####

## Basic cleaning

plots <- analysis_main %>%
  mutate(country = case_when(country == "Gambia" ~ "The Gambia",
                             country != "Gambia" ~ country)) %>%
  mutate(country = paste0(country, " (", survey_year, ")")) %>%
  select(-c(year_estimate, survey_year))

## We want the main facet to be clear

plots <- plots %>%
  mutate(dtp1_received = case_when(dtp1_received == TRUE ~ " Received DTP1",
                                   dtp1_received == FALSE ~ "Not received DTP1"))

## Independent columns for number of children informing estimates
## No of children with data, coverage, etc.

plot_1_data <- plots %>%
  select(country, cohort, no_dtp1_data, dtp1_received, no_dtp1_outcome, dtp1_coverage) %>%
  mutate(dtp1_all_outcome = paste0(no_dtp1_outcome, " (", round(dtp1_coverage*100, 2), ")")) %>%
  mutate(dtp1_received = case_when(dtp1_received == " Received DTP1" ~ "Vaccinated children, no. (%)",
                                   dtp1_received == "Not received DTP1" ~ "Unvaccinated children, no. (%)")) %>%
  mutate(facet_status = "DTP1 coverage") %>%
  mutate(facet_all = "DTP1 data") %>%
  mutate(data_all = "Children with data, no.") %>%
  select(country, cohort, facet_all, data_all, no_dtp1_data,
         facet_status, dtp1_received, dtp1_all_outcome, dtp1_coverage) %>%
  mutate(prop_group = case_when(dtp1_coverage < 0.20 | dtp1_coverage > 0.80 ~ "clear",
                                dtp1_coverage >= 0.20 & dtp1_coverage <= 0.80 ~ "normal"))

## For the main part
## The co-coverage

plot_2_data <- plots %>%
  select(-c(no_dtp1_data, no_dtp1_outcome, dtp1_coverage)) %>%
  pivot_longer(-c(country, cohort, dtp1_received),
               names_to = "vaccine", values_to = "prop") %>%
  select(country, cohort, dtp1_received, vaccine, prop) %>%
  mutate(vaccine = gsub("received_", "", vaccine)) %>%
  mutate(prop = round(prop, digits = 3)) %>%
  mutate(prop_group = case_when(prop < 0.20 | prop > 0.80 ~ "clear",
                                prop >= 0.20 & prop <= 0.80 ~ "normal"))

# For each cohort, only interested in a bunch of vaccines

plot_2_data <- plot_2_data %>%
  filter((cohort == "At 12-23 mos." & !(vaccine %in% c("mcv1", "mcv2"))) |
           (cohort == "At 24-35 mos." & vaccine %in% c("mcv1", "mcv2")))
  
# Finally. If no data, change to NA
# Prove no data: both "received dtp" and "not received" are 0

plot_2_data <- plot_2_data %>%
  group_by(country, cohort, vaccine) %>% mutate(dummy_sum = sum(prop)) %>% ungroup() %>%
  # If prop of vaccine X is zero among both children who receive DTP1 and those who don't
  # then we do not have data -> NA
  mutate(prop = case_when(dummy_sum != 0 ~ prop,
                          dummy_sum == 0 ~ NA)) %>%
  select(-dummy_sum)



# PLOTS -------------------------------------------------------------------


#### First column ####

plot_1a <- ggplot(filter(plot_1_data, dtp1_received == "Vaccinated children, no. (%)" &
                          cohort == "At 12-23 mos."),
                  aes(x = dtp1_received, y = country,
                      fill = dtp1_coverage, label = dtp1_all_outcome)) +
  geom_tile(color = "white") +
  geom_text(aes(color = prop_group), size = 3) +
  scale_x_discrete(limits = rev, labels = function(x) str_wrap(x, width = 10)) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Co-coverage", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "none",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))

plot_1b <- ggplot(filter(plot_1_data, dtp1_received == "Unvaccinated children, no. (%)" &
                           cohort == "At 12-23 mos."),
                  aes(x = dtp1_received, y = country,
                      fill = dtp1_coverage, label = dtp1_all_outcome)) +
  geom_tile(color = "white") +
  geom_text(aes(color = prop_group), size = 3) +
  scale_x_discrete(limits = rev, labels = function(x) str_wrap(x, width = 10)) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Proportion of children \nreceiving other vaccines", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "none",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))


#### 2nd and 3rd ####

plot_2a <- ggplot(filter(plot_2_data, dtp1_received == " Received DTP1" &
                           vaccine %in% c("bcg", "mcv1", "opv1",
                                          "hepB1", "hib1", "pneumo1", "rota1")),
       aes(x = vaccine, y = country,
           fill = prop, label = prop)) +
  geom_tile(color = "white") +
  geom_text(mapping = aes(label = prop*100, color = prop_group), size = 3) +
  scale_x_discrete(breaks = c("bcg", "dtp1", "dtp3",
                              "mcv1", "mcv2", "opv1", "opv3",
                              "hepB0", "hepB1", "hepB3", "hib1", "hib3",
                              "pneumo1", "pneumo3", "rota1", "rota2",
                              "je", "menA", "rcv1", "rcv2", "yf"),
                   labels = c("BCG", "DTP1", "DTP3", "MCV1", "MCV2", "OPV1", "OPV3",
                              "HepB-BD", "HepB1", "HepB3", "Hib1", "Hib3", "PCV1", "PCV3",
                              "RV1", "RV2", "Japanese Encephalitis", "Meningitis A",
                              "RCV1", "RCV2", "Yellow Fever")) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Co-coverage", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))
  # facet_grid(dtp1_received ~ cohort)

plot_2b <- ggplot(filter(plot_2_data, dtp1_received == "Not received DTP1" &
                           vaccine %in% c("bcg", "mcv1", "opv1",
                                          "hepB1", "hib1", "pneumo1", "rota1")),
                 aes(x = vaccine, y = country,
                     fill = prop, label = prop)) +
  geom_tile(color = "white") +
  geom_text(mapping = aes(label = prop*100, color = prop_group), size = 3) +
  scale_x_discrete(breaks = c("bcg", "dtp1", "dtp3",
                              "mcv1", "mcv2", "opv1", "opv3",
                              "hepB0", "hepB1", "hepB3", "hib1", "hib3",
                              "pneumo1", "pneumo3", "rota1", "rota2"),
                   labels = c("BCG", "DTP1", "DTP3", "MCV1", "MCV2", "OPV1", "OPV3",
                              "HepB-BD", "HepB1", "HepB3", "Hib1", "Hib3", "PCV1", "PCV3",
                              "RV1", "RV2")) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Proportion of children \nreceiving other vaccines", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))
# facet_grid(dtp1_received ~ cohort)


#### All together ####

png(filename = "Results_Co_Coverage/country_heatmap1.png",
    width = 10, height = 12, res = 1200, units = "in")
ggarrange(plot_1a, plot_2a, nrow = 1, labels = c("A", "B"),
          common.legend = TRUE, legend = "bottom",
          widths = c(0.5, 1), heights = c(1, 1), align = "h")
dev.off()

png(filename = "Results_Co_Coverage/country_heatmap2.png",
    width = 10, height = 12, res = 1200, units = "in")
ggarrange(plot_1b, plot_2b, nrow = 1, labels = c("A", "B"),
          common.legend = TRUE, legend = "bottom",
          widths = c(0.5, 1), heights = c(1, 1), align = "h")
dev.off()



# DATA ONLY POST-2020 COUNTRIES ----------------------------------------------


#### Main data ####

## Read data from the one that it's per survey (directly)

analysis_main <- read.csv("Results_Co_Coverage/Tables/Country_CrossVaccinationPercentage.csv") 

# Only chose countries with a post-2020,
# and their last two surveys

analysis_main <- analysis_main %>%
  # Filter countries with post-2020
  filter(country %in% c("Burkina Faso", "Cambodia", "Congo Democratic Republic",
                        "Cote d'Ivoire", "Ghana", "Jordan", "Kenya", "Lesotho",
                        "Madagascar", "Mali", "Mozambique", "Nigeria",
                        "Philippines", "Senegal", "Tanzania")) %>%
  # Only plot estimates for the last two surveys
  group_by(country, dtp1_received) %>%
  slice_max(order_by = year, n = 2) %>% ungroup()


#### Clean ####

## Basic cleaning

plots <- analysis_main %>%
  mutate(country = paste0(country, " (", year, ")")) %>%
  select(-c(year))

## We want the main facet to be clear

plots <- plots %>%
  mutate(dtp1_received = case_when(dtp1_received == TRUE ~ " Received DTP1",
                                   dtp1_received == FALSE ~ "Not received DTP1"))

## Independent columns for number of children informing estimates
## No of children with data, coverage, etc.

plot_1_data <- plots %>%
  select(country, no_dtp1_data, dtp1_received, no_dtp1_outcome, dtp1_coverage) %>%
  mutate(dtp1_all_outcome = paste0(no_dtp1_outcome, " (", round(dtp1_coverage*100, 2), ")")) %>%
  mutate(dtp1_received = case_when(dtp1_received == " Received DTP1" ~ "Vaccinated children, no. (%)",
                                   dtp1_received == "Not received DTP1" ~ "Unvaccinated children, no. (%)")) %>%
  mutate(facet_status = "DTP1 coverage") %>%
  mutate(facet_all = "DTP1 data") %>%
  mutate(data_all = "Children with data, no.") %>%
  select(country, facet_all, data_all, no_dtp1_data,
         facet_status, dtp1_received, dtp1_all_outcome, dtp1_coverage) %>%
  mutate(prop_group = case_when(dtp1_coverage < 0.20 | dtp1_coverage > 0.80 ~ "clear",
                                dtp1_coverage >= 0.20 & dtp1_coverage <= 0.80 ~ "normal"))

## For the main part
## The co-coverage

plot_2_data <- plots %>%
  select(-c(no_dtp1_data, no_dtp1_outcome, dtp1_coverage)) %>%
  pivot_longer(-c(country, dtp1_received),
               names_to = "vaccine", values_to = "prop") %>%
  select(country, dtp1_received, vaccine, prop) %>%
  mutate(vaccine = gsub("received_", "", vaccine)) %>%
  mutate(prop = round(prop, digits = 3)) %>%
  mutate(prop_group = case_when(prop < 0.20 | prop > 0.80 ~ "clear",
                                prop >= 0.20 & prop <= 0.80 ~ "normal"))

# Finally. If no data, change to NA
# Prove no data: both "received dtp" and "not received" are 0

plot_2_data <- plot_2_data %>%
  group_by(country, vaccine) %>% mutate(dummy_sum = sum(prop)) %>% ungroup() %>%
  # If prop of vaccine X is zero among both children who receive DTP1 and those who don't
  # then we do not have data -> NA
  mutate(prop = case_when(dummy_sum != 0 ~ prop,
                          dummy_sum == 0 ~ NA)) %>%
  select(-dummy_sum)



# PLOTS -------------------------------------------------------------------


#### First column ####

plot_1a <- ggplot(filter(plot_1_data, dtp1_received == "Vaccinated children, no. (%)"),
                  aes(x = dtp1_received, y = country,
                      fill = dtp1_coverage, label = dtp1_all_outcome)) +
  geom_tile(color = "white") +
  geom_text(aes(color = prop_group), size = 3) +
  scale_x_discrete(limits = rev, labels = function(x) str_wrap(x, width = 10)) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Co-coverage", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "none",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))

plot_1b <- ggplot(filter(plot_1_data, dtp1_received == "Unvaccinated children, no. (%)"),
                  aes(x = dtp1_received, y = country,
                      fill = dtp1_coverage, label = dtp1_all_outcome)) +
  geom_tile(color = "white") +
  geom_text(aes(color = prop_group), size = 3) +
  scale_x_discrete(limits = rev, labels = function(x) str_wrap(x, width = 10)) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Proportion of children \nreceiving other vaccines", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "none",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))


#### 2nd and 3rd ####

plot_2a <- ggplot(filter(plot_2_data, dtp1_received == " Received DTP1" &
                           vaccine %in% c("bcg", "mcv1", "opv1",
                                          "hepB1", "hib1", "pneumo1", "rota1")),
       aes(x = vaccine, y = country,
           fill = prop, label = prop)) +
  geom_tile(color = "white") +
  geom_text(mapping = aes(label = prop*100, color = prop_group), size = 3) +
  scale_x_discrete(breaks = c("bcg", "dtp1", "dtp3",
                              "mcv1", "mcv2", "opv1", "opv3",
                              "hepB0", "hepB1", "hepB3", "hib1", "hib3",
                              "pneumo1", "pneumo3", "rota1", "rota2",
                              "je", "menA", "rcv1", "rcv2", "yf"),
                   labels = c("BCG", "DTP1", "DTP3", "MCV1", "MCV2", "OPV1", "OPV3",
                              "HepB-BD", "HepB1", "HepB3", "Hib1", "Hib3", "PCV1", "PCV3",
                              "RV1", "RV2", "Japanese Encephalitis", "Meningitis A",
                              "RCV1", "RCV2", "Yellow Fever")) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Co-coverage", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))
  # facet_grid(dtp1_received ~ cohort)

plot_2b <- ggplot(filter(plot_2_data, dtp1_received == "Not received DTP1" &
                           vaccine %in% c("bcg", "mcv1", "opv1",
                                          "hepB1", "hib1", "pneumo1", "rota1")),
                 aes(x = vaccine, y = country,
                     fill = prop, label = prop)) +
  geom_tile(color = "white") +
  geom_text(mapping = aes(label = prop*100, color = prop_group), size = 3) +
  scale_x_discrete(breaks = c("bcg", "dtp1", "dtp3",
                              "mcv1", "mcv2", "opv1", "opv3",
                              "hepB0", "hepB1", "hepB3", "hib1", "hib3",
                              "pneumo1", "pneumo3", "rota1", "rota2"),
                   labels = c("BCG", "DTP1", "DTP3", "MCV1", "MCV2", "OPV1", "OPV3",
                              "HepB-BD", "HepB1", "HepB3", "Hib1", "Hib3", "PCV1", "PCV3",
                              "RV1", "RV2")) +
  scale_y_discrete(limits = rev) +
  scale_color_manual(breaks = c("clear", "normal"),
                     values = c("white", "black")) +
  scale_fill_carto_c(palette = "Geyser", direction = -1, limits = c(0, 1),
                     name = "Proportion of children \nreceiving other vaccines", labels = scales::percent) +
  guides(color = "none",
         x =  guide_axis(angle = 45)) +
  theme_bw() +
  theme(axis.title = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = rel(0.7)),
        legend.title = element_text(face = "bold"),
        legend.key.height = unit(0.5,"line"),
        legend.key.width = unit(7.5, "line"),
        legend.spacing.x = unit(3, 'cm'))
# facet_grid(dtp1_received ~ cohort)


#### All together ####

png(filename = "Results_Co_Coverage/recent_country_heatmap1.png",
    width = 10, height = 9, res = 1200, units = "in")
ggarrange(plot_1a, plot_2a, nrow = 1, labels = c("A", "B"),
          common.legend = TRUE, legend = "bottom",
          widths = c(0.5, 1), heights = c(1, 1), align = "h")
dev.off()

png(filename = "Results_Co_Coverage/recent_country_heatmap2.png",
    width = 10, height = 9, res = 1200, units = "in")
ggarrange(plot_1b, plot_2b, nrow = 1, labels = c("A", "B"),
          common.legend = TRUE, legend = "bottom",
          widths = c(0.5, 1), heights = c(1, 1), align = "h")
dev.off()
