#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 5/ Co-coverage: How does DTP1 coverage relate to other vaccines coverage?
# Co-coverage evolution, aggregate for all countries



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)
library(ggpubr)
library(ggcorrplot)
library(grid)
library(gridExtra)
library(ggbreak)



# DATA --------------------------------------------------------------------


#### Main data ####

## DTP coverage data

coverage <- read.csv("Results_Coverage/Tables/Coverage_General_Evolution_12mo.csv")

coverage <- coverage %>% select(year, coverage_dtp1, ci95low_dtp1, ci95upp_dtp1)

## Read data from previous step (all countries)

analysis_evo_12 <- read.csv("Results_Co_Coverage/Tables/General_CrossVaccinationPercentage_at12mo.csv") %>%
  mutate(cohort = "At 12-23 mos.")
analysis_evo_24 <- read.csv("Results_Co_Coverage/Tables/General_CrossVaccinationPercentage_at24mo.csv") %>%
  mutate(cohort = "At 24-35 mos.")

# Combine

colnames(analysis_evo_12) <- gsub("_v12mo_", "_", colnames(analysis_evo_12))
colnames(analysis_evo_24) <- gsub("_v24mo_", "_", colnames(analysis_evo_24))

analysis_evo <- rbind(analysis_evo_12, analysis_evo_24)
rm(analysis_evo_12, analysis_evo_24)


#### Clean ####

## We want the main facet to be clear

plots <- analysis_evo %>%
  mutate(dtp1_received = case_when(dtp1_received == TRUE ~ " Received DTP1",
                                   dtp1_received == FALSE ~ "Not received DTP1"))

## For the main part
## The coveraged

plots <- plots %>%
  select(-c(no_dtp1_data, no_dtp1_outcome, dtp1_coverage)) %>%
  pivot_longer(-c(dtp1_received, year, cohort),
               names_to = "vaccine", values_to = "prop") %>%
  mutate(vaccine = gsub("received_", "", vaccine)) %>%
  mutate(prop = round(prop, digits = 4))
  
# Finally. If no data, change to NA
# Prove no data: both "received dtp" and "not received" are 0

plots <- plots %>%
  group_by(vaccine, cohort, year) %>% mutate(dummy_sum = sum(prop)) %>% ungroup() %>%
  # If prop of vaccine X is zero among both children who receive DTP1 and those who don't
  # then we do not have data -> NA
  mutate(prop = case_when(dummy_sum != 0 ~ prop,
                          dummy_sum == 0 ~ NA)) %>%
  select(-dummy_sum) %>%
  # No last year
  filter(year != 2024) %>%
  # Select vaccines per age
  filter((cohort == "At 24-35 mos." & (vaccine == "mcv1" | vaccine == "mcv2")) |
           (cohort == "At 12-23 mos." & vaccine != "mcv1" & vaccine != "mcv2"))

## For the main plot

coverage <- coverage %>% mutate(coverage_dtp1 = as.numeric(coverage_dtp1))

    

# PLOTS -------------------------------------------------------------------


## Variables

selected_vars <- c("bcg", "hepB1", "hib1", "mcv1", "opv1", "pneumo1", "rota1")

selected_vars_titles <- c("BCG", "HepB1",  "Hib1",
                          "MCV1", "OPV1", "PCV1", "RV1")

selected_shapes <- c(16,2,6,15,1,3,4)

selected_vars_colors <- c(carto_pal(name = "OrYel")[4],
                          carto_pal(name = "Safe")[6], carto_pal(name = "Safe")[3],
                          carto_pal(name = "Safe")[2], carto_pal(name = "Safe")[5],
                          carto_pal(name = "Safe")[1], carto_pal(name = "Safe")[7])


#### Evolution of co-coverage general ####

plot_a <- ggplot(data = coverage, aes(x = year, y = coverage_dtp1)) +
  geom_vline(xintercept = 2020, color = "firebrick", linetype = "dashed") +
  geom_point(color = carto_pal(name = "Safe")[4], size = 2) +
  geom_line(color = carto_pal(name = "Safe")[4]) +
  scale_x_continuous(limits = c(2004, 2025)) +
  scale_y_break(breaks = c(0.01, 0.75), scales = 10) +
  scale_y_continuous(breaks = c(0, 0.75, 0.80, 0.85, 0.90, 0.95, 1),
                     labels = scales::percent, limits = c(0, 1),
                     name = "DTP1 coverage") +
  theme_bw() +
  theme(legend.position = "none", axis.title.x = element_blank(),
        axis.ticks.y.right = element_blank(), axis.text.y.right = element_blank())

plot_b <- ggplot(data = filter(plots, vaccine %in% selected_vars[1:7]),
               mapping = aes(x = year, y = prop, group = vaccine,
                             color = vaccine, shape = vaccine)) +
  geom_vline(xintercept = 2020, color = "firebrick", linetype = "dashed") +
  geom_point() + geom_line() +
  scale_color_manual(breaks = selected_vars, values = selected_vars_colors, labels = selected_vars_titles) +
  scale_shape_manual(breaks = selected_vars, values = selected_shapes, labels = selected_vars_titles) +
  scale_x_continuous(limits = c(2004, 2024)) +
  scale_y_continuous(labels = scales::percent,
                     name = "Proportion of children receiving other vaccines") +
  theme_bw() +
  theme(legend.position = "bottom", axis.title.x = element_blank(),
        legend.title = element_blank(), plot.title = element_text(face = "bold")) +
  facet_grid(dtp1_received ~ .) +
  guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))

png(filename = paste0("Results_Co_Coverage/General_Co_coverage_evolution.png"),
    height = 10, width = 8, res = 1200, units = "in")
ggarrange(print(plot_a), plot_b, ncol = 1, nrow = 2, 
          labels = c("A", "B"), heights = c(0.4, 1))
dev.off()
