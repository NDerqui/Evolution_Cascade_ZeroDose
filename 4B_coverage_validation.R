#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 4/ Vaccination coverage validation: compare generated coverage with WUENIC



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)

# Create folder for results

dir.create("Results_Coverage/WUENIC_Validation")



# DATA PER YEAR-12 // YEAR-24 --------------------------------------------------


#### Import and prepare ####

# Coverage per two cohorts

coverage_cou_1 <- read.csv("Results_Coverage/Tables/Coverage_Country_Evolution_12mo.csv") %>%
  filter(year >= 2010) %>% rename(country = location) %>%
  select(country, year, coverage_bcg,
         coverage_dtp1, coverage_dtp3, coverage_hepB0, coverage_hepB3, coverage_hib3,
         coverage_ipv1, coverage_ipv2, coverage_mcv1, coverage_mcv2, coverage_opv3,
         coverage_pneumo1, coverage_pneumo3, coverage_rota1, coverage_yf) %>%
  pivot_longer(-c("country", "year"), names_to = "vaccine", values_to = "proportion") %>%
  mutate(source = "DHS") %>% mutate(cohort = "At 12-23 mos.")

coverage_cou_2 <- read.csv("Results_Coverage/Tables/Coverage_Country_Evolution_24mo.csv") %>%
  filter(year >= 2010) %>% rename(country = location) %>%
  select(country, year, coverage_bcg,
         coverage_dtp1, coverage_dtp3, coverage_hepB0, coverage_hepB3, coverage_hib3,
         coverage_ipv1, coverage_ipv2, coverage_mcv1, coverage_mcv2, coverage_opv3,
         coverage_pneumo1, coverage_pneumo3, coverage_rota1, coverage_yf) %>%
  pivot_longer(-c("country", "year"), names_to = "vaccine", values_to = "proportion") %>%
  mutate(source = "DHS") %>% mutate(cohort = "At 24-35 mos.")

# Add the two cohort's coverage

coverage_cou <- rbind(coverage_cou_1, coverage_cou_2)
rm(coverage_cou_1, coverage_cou_2)

coverage_cou$vaccine <- gsub("coverage_", "", coverage_cou$vaccine)

coverage_cou$vaccine <- gsub("bcg", "BCG", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("dtp1", "DTP1", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("dtp3", "DTP3", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("hepB0", "HepB-BD", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("hepB3", "HepB3", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("hib3", "Hib3", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("ipv1", "IPV1", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("ipv2", "IPV2", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("mcv1", "MCV1", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("mcv2", "MCV2", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("opv3", "OPV3", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("pneumo1", "PCV1", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("pneumo3", "PCV3", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("rota1", "RV1", coverage_cou$vaccine)
coverage_cou$vaccine <- gsub("yf", "YF", coverage_cou$vaccine)

## WUENIC

wuenic <- read.csv("Data/WUENIC_vaccination_coverage.csv") %>%
  filter(year >= 2010) %>% filter(vaccine != "RV-FD") %>%
  mutate(cohort = NA)


## Merge

table(unique(coverage_cou$country) %in% unique(wuenic$country))
unique(coverage_cou$country[!(coverage_cou$country %in% unique(wuenic$country))])
wuenic$country[wuenic$country == "Türkiye"] <- "Turkey"
table(unique(coverage_cou$country) %in% unique(wuenic$country))

wuenic <- wuenic %>%
  filter(country %in% unique(coverage_cou$country))

data_joint <- rbind(coverage_cou, wuenic)



# PLOTS -------------------------------------------------------------------


#### Over time ####

vaccines <- sort(unique(data_joint$vaccine))

cohorts <- sort(unique(data_joint$cohort))

for (coh in 1:length(cohorts)) {
  
  dir.create(paste0("Results_Coverage/WUENIC_Validation/", cohorts[coh]))
  
  for (vax in 1:length(vaccines)) {
    
    data_subset <- data_joint[data_joint$vaccine == vaccines[vax] & (data_joint$cohort == cohorts[coh] | is.na(data_joint$cohort)),]
    
    plot <- ggplot(data = data_subset,
                   mapping = aes(x = year, y = proportion,
                                 color = source, shape = source, group = source)) +
      geom_point(size = rel(0.9)) + geom_line(linewidth = rel(0.25)) +
      scale_color_manual(values = c(carto_pal(name = "Vivid")[1],
                                    carto_pal(name = "Safe")[5],
                                    carto_pal(name = "Safe")[7],
                                    carto_pal(name = "Vivid")[5]),
                         name = "source") +
      scale_shape_manual(values = c(6, 15, 1, 2), name = "source") +
      scale_y_continuous(limits = c(0,1), labels = scales::percent) +
      labs(title = paste0(vaccines[vax]), y = paste0("Coverage (", cohorts[coh], ")")) +
      theme_bw() +
      theme(legend.position = "bottom", legend.title = element_blank(),
            legend.text = element_text(size = rel(0.8)),
            axis.title.x = element_blank(),  axis.text = element_text(size = rel(0.7)),
            plot.title = element_text(face = "bold"), strip.text = element_text(size = rel(0.68))) +
      facet_wrap(. ~ country)
    
    ggsave(filename = paste0("Results_Coverage/WUENIC_Validation/", cohorts[coh], "/", vaccines[vax], "_DHS_WUENIC.png"),
           plot = plot, width = 30, height = 21, dpi = 1200, units = "cm")
    
  }
  
}

rm(plot, data_subset, vax, coh)


#### Selected countries ####

data_joint <- data_joint %>%
  filter(country %in% c("Burkina Faso", "Cambodia", "Congo Democratic Republic",
                        "Cote d'Ivoire", "Ghana", "Jordan", "Kenya", "Lesotho",
                        "Madagascar", "Mali", "Mozambique", "Nigeria",
                        "Philippines", "Senegal", "Tanzania"))

vaccines <- sort(unique(data_joint$vaccine))

cohorts <- sort(unique(data_joint$cohort))

for (coh in 1:length(cohorts)) {
  
  dir.create(paste0("Results_Coverage/WUENIC_Validation/Selected countries ", cohorts[coh]))
  
  for (vax in 1:length(vaccines)) {
    
    data_subset <- data_joint[data_joint$vaccine == vaccines[vax] & (data_joint$cohort == cohorts[coh] | is.na(data_joint$cohort)),]
    
    plot <- ggplot(data = data_subset,
                   mapping = aes(x = year, y = proportion,
                                 color = source, shape = source, group = source)) +
      geom_point(size = rel(0.9)) + geom_line(linewidth = rel(0.25)) +
      scale_color_manual(values = c(carto_pal(name = "Vivid")[1],
                                    carto_pal(name = "Safe")[5],
                                    carto_pal(name = "Safe")[7],
                                    carto_pal(name = "Vivid")[5]),
                         name = "source") +
      scale_shape_manual(values = c(6, 15, 1, 2), name = "source") +
      scale_y_continuous(limits = c(0,1), labels = scales::percent) +
      labs(title = paste0(vaccines[vax]), y = paste0("Coverage (", cohorts[coh], ")")) +
      theme_bw() +
      theme(legend.position = "bottom", legend.title = element_blank(),
            legend.text = element_text(size = rel(0.8)),
            axis.title.x = element_blank(),  axis.text = element_text(size = rel(0.7)),
            plot.title = element_text(face = "bold"), strip.text = element_text(size = rel(0.68))) +
      facet_wrap(. ~ country)
    
    ggsave(filename = paste0("Results_Coverage/WUENIC_Validation/Selected countries ", cohorts[coh], "/", vaccines[vax], "_DHS_WUENIC.png"),
           plot = plot, width = 20, height = 12, dpi = 1200, units = "cm")
    
  }
  
}

rm(plot, data_subset, vax, coh)
