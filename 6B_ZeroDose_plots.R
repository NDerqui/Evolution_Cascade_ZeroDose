#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 6/ Zero-dose and undervacc calcs: plots



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)
library(scales)
library(ggbreak)
library(ggpubr)
library(gghighlight)

# Create folder for results

dir.create("Results_Evol_ZeroDose")



# DATA --------------------------------------------------------------------


## Cohorts files ##

files_list <- c("_12mo", "_24mo", "_36mo", "")
names_list <- c("At 12-23 mos.", "At 24-35 mos.", "At 36-47 mos.")


## Get data

# Overall

zerodose_simple <- data.frame()

for (cohort in 1:3) {
  
  add <- read.csv(paste0("Results_Evol_ZeroDose/Tables/ZeroDose_General_", files_list[cohort], ".csv")) %>%
    mutate(cohort = paste0(names_list[cohort]))
  zerodose_simple <- rbind(zerodose_simple, add)
}
rm(add, cohort)

# Overall (evolution)

zerodose_all <- data.frame()

for (cohort in 1:3) {
  
  add <- read.csv(paste0("Results_Evol_ZeroDose/Tables/ZeroDose_General_Evolution", files_list[cohort], ".csv")) %>%
    mutate(cohort = paste0(names_list[cohort])) %>% filter(year >= 2010)
  zerodose_all <- rbind(zerodose_all, add)
}
rm(add, cohort)

# By country

zerodose_cou <- data.frame()

for (cohort in 1:3) {
  
  add <- read.csv(paste0("Results_Evol_ZeroDose/Tables/ZeroDose_Country_Evolution", files_list[cohort], ".csv")) %>%
    mutate(cohort = paste0(names_list[cohort]))
  zerodose_cou <- rbind(zerodose_cou, add)
}
rm(add, cohort)

zerodose_cou_survey <- data.frame()

for (cohort in 1:3) {
  
  add <- read.csv(paste0("Results_Evol_ZeroDose/Tables/ZeroDose_Country_PerSurvey", files_list[cohort], ".csv")) %>%
    mutate(cohort = paste0(names_list[cohort]))
  zerodose_cou_survey <- rbind(zerodose_cou_survey, add)
}
rm(add, cohort)


## Vax Variables ##

vaccines <- c("bcg", "dtp1", "dtp2", "dtp3", "dtp4", "opv0", "opv1", "opv2", "opv3", "opv4",
              "ipv1", "ipv2", "mcv1", "mcv2", "hepB0", "hepB1", "hepB2", "hepB3",
              "hib1", "hib2", "hib3", "pneumo1", "pneumo2", "pneumo3",
              "rota1", "rota2", "rota3")
cascade_events <- c("zd", "u1", "u2", "u3", "fi")

vars_vax <- c(paste0("zerodose_", vaccines), paste0("prop_", cascade_events))
vars_95lo <- c(paste0("ci95low_", vaccines), paste0("low_", cascade_events))
vars_95up <- c(paste0("ci95upp_", vaccines), paste0("upp_", cascade_events))



# PLOTS -------------------------------------------------------------------


#### Coverage ####

## Selected vars

selected_vars <- c("zd", "u1", "u2", "u3", "fi")

selected_vars_titles <- c("Zero-dose", "Undervaccinated w/ 1",
                          "Undervaccinated w/ 2", "Undervaccinated w/ 3",
                          "Fully Immunised")

selected_vars_colors <- c(carto_pal(name = "ag_Sunset")[1], carto_pal(name = "ag_Sunset")[4],
                          carto_pal(name = "ag_Sunset")[5], carto_pal(name = "ag_GrnYl")[6],
                          carto_pal(name = "ag_GrnYl")[4])


## Prepare data

plot1 <- zerodose_all %>%
  select(year, cohort,
         all_of(vars_vax), all_of(vars_95lo), all_of(vars_95up)) %>%
  pivot_longer(-c(year, cohort), names_sep = "\\_",
               names_to = c("parameter", ".value")) %>%
  mutate(parameter = gsub("prop", "zerodose", parameter)) %>%
  mutate(parameter = gsub("ci95", "", parameter)) %>%
  group_by(year, cohort, parameter) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  ungroup() %>%
  pivot_longer(-c(year, parameter, cohort),
               names_to = "vaccine", values_to = "estimate") %>%
  pivot_wider(names_from = "parameter", values_from = "estimate")

plot1b <- zerodose_simple %>%
  select(year, cohort,
         all_of(vars_vax), all_of(vars_95lo), all_of(vars_95up)) %>%
  pivot_longer(-c(year, cohort), names_sep = "\\_",
               names_to = c("parameter", ".value")) %>%
  mutate(parameter = gsub("prop", "zerodose", parameter)) %>%
  mutate(parameter = gsub("ci95", "", parameter)) %>%
  group_by(year, cohort, parameter) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  ungroup() %>%
  pivot_longer(-c(year, parameter, cohort),
               names_to = "vaccine", values_to = "estimate") %>%
  pivot_wider(names_from = "parameter", values_from = "estimate")

plot2 <- zerodose_cou_survey %>%
  select(location, year, cohort,
         all_of(vars_vax), all_of(vars_95lo), all_of(vars_95up)) %>%
  pivot_longer(-c(location, year, cohort), names_sep = "\\_",
               names_to = c("parameter", ".value")) %>%
  mutate(parameter = gsub("prop", "zerodose", parameter)) %>%
  mutate(parameter = gsub("ci95", "", parameter)) %>%
  group_by(year, cohort, parameter, location) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  ungroup() %>%
  pivot_longer(-c(location, year, cohort, parameter),
               names_to = "vaccine", values_to = "estimate") %>%
  pivot_wider(names_from = "parameter", values_from = "estimate")

plot3 <- zerodose_cou %>%
  select(location, year, cohort,
         all_of(vars_vax), all_of(vars_95lo), all_of(vars_95up)) %>%
  pivot_longer(-c(location, year, cohort), names_sep = "\\_",
               names_to = c("parameter", ".value")) %>%
  mutate(parameter = gsub("prop", "zerodose", parameter)) %>%
  mutate(parameter = gsub("ci95", "", parameter)) %>%
  group_by(year, cohort, parameter, location) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  ungroup() %>%
  pivot_longer(-c(location, year, cohort, parameter),
               names_to = "vaccine", values_to = "estimate") %>%
  pivot_wider(names_from = "parameter", values_from = "estimate")


#### Plots ####

# General evolution

png(filename = paste0("Results_Evol_ZeroDose/AllCoverage.png"),
    width = 9, height = 6, res = 1200, units = "in")

ggplot(data = filter(plot1, vaccine %in% selected_vars & cohort == "At 12-23 mos."),
       mapping = aes(x = year, y = zerodose,
                     color = vaccine, fill = vaccine, shape = vaccine)) +
    geom_vline(xintercept = 2020, color = "firebrick", linetype = "dashed") +
    geom_line() + geom_point() +
    geom_ribbon(mapping = aes(ymin = low, ymax = upp),
                alpha = 0.4, color = NA) +
    scale_y_break(breaks = c(0.21, 0.60), scales = 0.75) +  
    scale_y_continuous(limits = c(0,0.76), labels = scales::percent,
                       breaks = c(seq(0, 0.25, 0.05), seq(0.45, 0.70, 0.05))) +
    scale_x_continuous(limits = c(2010, 2023)) + coord_cartesian() +
    scale_shape_manual(breaks = selected_vars, values = c(5,17,6,1,15), labels = selected_vars_titles) +
    scale_fill_manual(breaks = selected_vars, values = selected_vars_colors, labels = selected_vars_titles) +
    scale_color_manual(breaks = selected_vars, values = selected_vars_colors, labels = selected_vars_titles) +
    labs(x = NULL, y = "Children on each cascade of immunisation step") +
    theme_bw() + theme(legend.position = "bottom",
                       legend.title = element_blank()) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE),
           fill = guide_legend(nrow = 1, byrow = TRUE))

dev.off()

# General evolution WITH DTP to compare

png(filename = paste0("Results_Evol_ZeroDose/AllCoverage_wDTP.png"),
    width = 9, height = 6, res = 1200, units = "in")

ggplot(data = filter(plot1, vaccine %in% c("zd", "dtp1", "dtp3") & cohort == "At 12-23 mos."),
       mapping = aes(x = year, y = zerodose,
                     color = vaccine, fill = vaccine, shape = vaccine)) +
  geom_vline(xintercept = 2020, color = "firebrick", linetype = "dashed") +
  geom_line() + geom_point() +
  geom_ribbon(mapping = aes(ymin = low, ymax = upp),
              alpha = 0.4, color = NA) +
  scale_y_continuous(limits = c(0,0.3), labels = scales::percent) +
  scale_x_continuous(limits = c(2010, 2023)) + coord_cartesian() +
  scale_shape_manual(breaks = c("zd", "dtp1", "dtp3"),
                     values = c(5,10,2),
                     labels = c("Four-vaccines-zero-dose", "DTP1-zero-dose", "DTP3-zero-dose")) +
  scale_fill_manual(breaks = c("zd", "dtp1", "dtp3"),
                    values = c(carto_pal(name = "ag_Sunset")[1], carto_pal(name = "Safe")[4], carto_pal(name = "ag_GrnYl")[5]),
                    labels = c("Four-vaccines-zero-dose", "DTP1-zero-dose", "DTP3-zero-dose")) +
  scale_color_manual(breaks = c("zd", "dtp1", "dtp3"),
                     values = c(carto_pal(name = "ag_Sunset")[1], carto_pal(name = "Safe")[4], carto_pal(name = "ag_GrnYl")[5]),
                     labels = c("Four-vaccines-zero-dose", "DTP1-zero-dose", "DTP3-zero-dose")) +
  labs(x = NULL, y = "Zero-dose children") +
  theme_bw() + theme(legend.position = "bottom",
                     legend.title = element_blank()) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE),
         fill = guide_legend(nrow = 1, byrow = TRUE))

dev.off()

# Agregate all timepoint

png(filename = paste0("Results_Evol_ZeroDose/Coverage_ByAge.png"),
    width = 10, height = 5, res = 1200, units = "in")

ggplot(data = filter(plot1b, vaccine %in% selected_vars & cohort != "At 36-47 mos."),
       mapping = aes(x = factor(vaccine, levels = selected_vars),
                     y = zerodose, color = cohort, shape = cohort)) +
  geom_errorbar(mapping = aes(ymin = low, ymax = upp),
                position = position_dodge(0.5), width = 0.2) +
  geom_point(position = position_dodge(0.5), size = 2) +
  scale_color_manual(values = c(carto_pal(name = "Safe")[7], carto_pal(name = "Safe")[9])) +
  scale_y_continuous(limits = c(0,0.8), labels = scales::percent) +
  scale_x_discrete(breaks = selected_vars,
                   labels = selected_vars_titles) +
  labs(x = NULL, y = "Children on each cascade of immunisation step") +
  theme_bw() + theme(legend.position = "bottom",
                     legend.title = element_blank()) +
  facet_wrap(. ~ year)

dev.off()

png(filename = paste0("Results_Evol_ZeroDose/Coverage_ByAge_only2010.png"),
    width = 8, height = 5, res = 1200, units = "in")

ggplot(data = filter(plot1b, vaccine %in% selected_vars & cohort != "At 36-47 mos." & year == "Since 2010"),
       mapping = aes(x = factor(vaccine, levels = selected_vars),
                     y = zerodose, color = cohort, shape = cohort)) +
  geom_errorbar(mapping = aes(ymin = low, ymax = upp),
                position = position_dodge(0.5), width = 0.2) +
  geom_point(position = position_dodge(0.5), size = 2) +
  scale_color_manual(values = c(carto_pal(name = "Safe")[7], carto_pal(name = "Safe")[9])) +
  scale_y_continuous(limits = c(0,0.8), labels = scales::percent) +
  scale_x_discrete(breaks = selected_vars,
                   labels = selected_vars_titles) +
  labs(x = NULL, y = "Children on each cascade of immunisation step") +
  theme_bw() + theme(legend.position = "bottom",
                     legend.title = element_blank()) 

dev.off()

##### cascade steps #####

# Countries: compare pre and post covid

plot2a <- plot2 %>%
  # Focus
  filter(vaccine %in% selected_vars & cohort == "At 12-23 mos.") %>% select(-cohort) %>%
  # Get latest survey for each country
  group_by(location) %>% mutate(max_year = max(year)) %>% ungroup() %>%
  # Filter countries to those with post-covid survey
  mutate(pos_covid = case_when(max_year > 2020 ~ 1,
                               max_year <= 2020 ~ 0)) %>%
  filter(pos_covid == 1) %>%
  # Remove timepoints with no data at all
  # (when coverage estimates filled years in between)
  filter(low != 0 & upp != 0 & zerodose != 0) %>%
  # Get only the latest survey pre-covid (and post-covid if there were +1)
  mutate(pos_covid = case_when(year > 2020 ~ 1,
                               year <= 2020 ~ 0)) %>%
  group_by(location, pos_covid) %>%
  mutate(max_year = max(year)) %>% ungroup() %>%
  filter(year == max_year) %>% select(-max_year) %>%
  # Get the two survey years
  group_by(location) %>% mutate(min_year = min(year)) %>%
  mutate(max_year = max(year)) %>% ungroup() %>%
  # Fancy label for countries (only to appear on the right side of plot)
  mutate(location_label = paste0(location, " (", min_year, " - ", max_year, ")")) %>%
  select(-c(min_year, max_year)) %>%
  # Create a var for the pre_ and pos_covid value (so that we can do a segment)
  group_by(location, vaccine) %>%
  mutate(pre_covid_value = case_when(pos_covid == 0 ~ zerodose,
                                     pos_covid == 1 ~ NA)) %>%
  mutate(pre_covid_value = max(pre_covid_value, na.rm = TRUE)) %>%
  mutate(pos_covid_value = case_when(pos_covid == 1 ~ zerodose,
                                     pos_covid == 0 ~ NA)) %>%
  mutate(pos_covid_value = max(pos_covid_value, na.rm = TRUE)) %>%
  ungroup() %>%
  # Final clean
  filter(!(location %in% c("Bangladesh", "Cameroon", "Gabon", "Guinea",
                           "India", "Liberia", "Niger"))) 

## Per step, with a clean horizontal line to show change

for (step in 1:length(selected_vars)) {
  
  plot <- ggplot(data = filter(plot2a, vaccine == selected_vars[step]),
         mapping = aes(x = zerodose, y = location_label, group = location)) +
    geom_segment(aes(x = pre_covid_value, xend = pos_covid_value),
                 linewidth = 1.1, color = "lightgrey",
                 lineend = "butt", linejoin = "mitre",
                 arrow = arrow(length = unit(0.3, "cm"))) +
    geom_line(linewidth = 1.1, color = "lightgrey") +
    geom_point(color = "black", size = 2.5) +
    geom_point(aes(color = year), size = 2) +
    scale_x_continuous(labels = scales::percent) +
    scale_y_discrete(limits = rev) +
    scale_color_gradientn(colors = c(carto_pal(name = "ag_GrnYl")[5:7], "white", carto_pal(name = "ag_Sunset")[c(6, 4, 2)]),
                          values = rescale(c(2010, 2015, 2019, 2020, 2021, 2023, 2025)),
                          limits = c(2010, 2025), name = "Survey year") +
    labs(y = NULL, x = paste0("Proportion of ", tolower(selected_vars_titles[step]) , " children")) +
    theme_bw() + theme(legend.position = "bottom",
                       legend.title = element_text(margin = margin(b = 0.5, r = 1.2, unit = "cm")),
                       legend.key.width  = unit(2.5, "cm"),
                       legend.key.height = unit(0.3, "cm"))
  
  png(filename = paste0("Results_Evol_ZeroDose/Country_Change_step_", step, ".png"),
      width = 9, height = 5, res = 1200, units = "in")
  print(plot)
  dev.off()
  
}
rm(step, plot)

png(filename = paste0("Results_Evol_ZeroDose/Country_Change_step_all.png"),
    width = 8, height = 10, res = 1200, units = "in")

ggplot(data = filter(plot2a, vaccine %in% selected_vars[1:3]),
               mapping = aes(x = zerodose, y = location_label, group = location)) +
  geom_segment(aes(x = pre_covid_value, xend = pos_covid_value),
               linewidth = 1.1, color = "lightgrey",
               lineend = "butt", linejoin = "mitre",
               arrow = arrow(length = unit(0.3, "cm"))) +
  geom_line(linewidth = 1.1, color = "lightgrey") +
  geom_point(color = "black", size = 2.5) +
  geom_point(aes(color = year), size = 2) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_discrete(limits = rev) +
  scale_color_gradientn(colors = c(carto_pal(name = "ag_GrnYl")[5:7], "white", carto_pal(name = "ag_Sunset")[c(6, 4, 2)]),
                        values = rescale(c(2010, 2015, 2019, 2020, 2021, 2023, 2025)),
                        limits = c(2010, 2025), name = "Survey year") +
  labs(y = NULL, x = paste0("Proportion of zero-dose or under-vaccinated children")) +
  theme_bw() + theme(legend.position = "bottom",
                     legend.title = element_text(margin = margin(b = 0.5, r = 1.2, unit = "cm")),
                     legend.key.width  = unit(2, "cm"),
                     legend.key.height = unit(0.3, "cm")) +
  facet_grid(factor(vaccine, levels = selected_vars, labels = selected_vars_titles) ~ .)

dev.off()

png(filename = paste0("Results_Evol_ZeroDose/Country_Change_step_all2.png"),
    width = 8, height = 7, res = 1200, units = "in")

ggplot(data = filter(plot2a, vaccine %in% selected_vars[4:5]),
       mapping = aes(x = zerodose, y = location_label, group = location)) +
  geom_segment(aes(x = pre_covid_value, xend = pos_covid_value),
               linewidth = 1.1, color = "lightgrey",
               lineend = "butt", linejoin = "mitre",
               arrow = arrow(length = unit(0.3, "cm"))) +
  geom_line(linewidth = 1.1, color = "lightgrey") +
  geom_point(color = "black", size = 2.5) +
  geom_point(aes(color = year), size = 2) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_discrete(limits = rev) +
  scale_color_gradientn(colors = c(carto_pal(name = "ag_GrnYl")[5:7], "white", carto_pal(name = "ag_Sunset")[c(6, 4, 2)]),
                        values = rescale(c(2010, 2015, 2019, 2020, 2021, 2023, 2025)),
                        limits = c(2010, 2025), name = "Survey year") +
  labs(y = NULL, x = paste0("Proportion of under- or fully-vaccinated children")) +
  theme_bw() + theme(legend.position = "bottom",
                     legend.title = element_text(margin = margin(b = 0.5, r = 1.2, unit = "cm")),
                     legend.key.width  = unit(2, "cm"),
                     legend.key.height = unit(0.3, "cm")) +
  facet_grid(factor(vaccine, levels = selected_vars, labels = selected_vars_titles) ~ .)

dev.off()

## Across cohorts

# Countries: compare pre and post covid

plot2b <- plot2 %>%
  # Focus
  filter(vaccine %in% selected_vars & cohort != "At 36-47 mos.") %>%
  # Get latest survey for each country
  group_by(location) %>% mutate(max_year = max(year)) %>% ungroup() %>%
  # Filter countries to those with post-covid survey
  mutate(pos_covid = case_when(max_year > 2020 ~ 1,
                               max_year <= 2020 ~ 0)) %>%
  filter(pos_covid == 1) %>%
  # Remove timepoints with no data at all
  # (when coverage estimates filled years in between)
  filter(low != 0 & upp != 0 & zerodose != 0) %>%
  # Get only the latest survey pre-covid (and post-covid if there were +1)
  mutate(pos_covid = case_when(year > 2020 ~ 1,
                               year <= 2020 ~ 0)) %>%
  group_by(location, pos_covid) %>%
  mutate(max_year = max(year)) %>% ungroup() %>%
  filter(year == max_year) %>% select(-max_year) %>%
  # Get the two survey years
  group_by(location) %>% mutate(min_year = min(year)) %>%
  mutate(max_year = max(year)) %>% ungroup() %>%
  # Fancy label for countries (only to appear on the right side of plot)
  mutate(location_label = paste0(location, " (", min_year, " - ", max_year, ")")) %>%
  select(-c(min_year, max_year)) %>%
  mutate(pos_covid = factor(pos_covid, levels = 0:1, labels = c("Pre-2020 survey", "Post-2020 survey"))) %>%
  # Create a var for the pre_ and pos_covid value (so that we can do a segment)
  group_by(location, vaccine, pos_covid) %>%
  mutate(small_kids = case_when(cohort == "At 12-23 mos." ~ zerodose,
                                cohort == "At 24-35 mos." ~ NA)) %>%
  mutate(small_kids = max(small_kids, na.rm = TRUE)) %>%
  mutate(big_kids = case_when(cohort == "At 24-35 mos." ~ zerodose,
                              cohort == "At 12-23 mos." ~ NA)) %>%
  mutate(big_kids = max(big_kids, na.rm = TRUE)) %>%
  ungroup() %>%
  # Final clean
  filter(!(location %in% c("Bangladesh", "Cameroon", "Gabon", "Guinea",
                           "India", "Liberia", "Niger"))) 

png(filename = paste0("Results_Evol_ZeroDose/Country_Change_step_cohorts.png"),
    width = 10, height = 10, res = 1200, units = "in")

ggplot(data = filter(plot2b, vaccine %in% selected_vars[1:3]),
       mapping = aes(x = zerodose, y = location_label, group = location)) +
  geom_segment(aes(x = small_kids, xend = big_kids),
               linewidth = 1.1, color = "lightgrey",
               lineend = "butt", linejoin = "mitre",
               arrow = arrow(length = unit(0.3, "cm"))) +
  geom_line(linewidth = 1.1, color = "lightgrey") +
  geom_point(color = "black", size = 2.5) +
  geom_point(aes(color = cohort), size = 2) +
  scale_x_continuous(labels = scales::percent) +
  scale_color_carto_d() +
  scale_y_discrete(limits = rev) +
  labs(y = NULL, x = paste0("Proportion of zero-dose, under- or fully-vaccinated children")) +
  theme_bw() + theme(legend.position = "bottom", legend.title = element_blank()) +
  facet_grid(factor(vaccine, levels = selected_vars, labels = selected_vars_titles) ~ pos_covid)

dev.off()

png(filename = paste0("Results_Evol_ZeroDose/Country_Change_step_cohorts2.png"),
    width = 10, height = 7, res = 1200, units = "in")

ggplot(data = filter(plot2b, vaccine %in% selected_vars[4:5]),
       mapping = aes(x = zerodose, y = location_label, group = location)) +
  geom_segment(aes(x = small_kids, xend = big_kids),
               linewidth = 1.1, color = "lightgrey",
               lineend = "butt", linejoin = "mitre",
               arrow = arrow(length = unit(0.3, "cm"))) +
  geom_line(linewidth = 1.1, color = "lightgrey") +
  geom_point(color = "black", size = 2.5) +
  geom_point(aes(color = cohort), size = 2) +
  scale_x_continuous(labels = scales::percent) +
  scale_color_carto_d() +
  scale_y_discrete(limits = rev) +
  labs(y = NULL, x = paste0("Proportion of zero-dose, under- or fully-vaccinated children")) +
  theme_bw() + theme(legend.position = "bottom", legend.title = element_blank()) +
  facet_grid(factor(vaccine, levels = selected_vars, labels = selected_vars_titles) ~ pos_covid)

dev.off()


##### zero-dose definitions #####

plot3 <- plot3 %>%
  # Get latest survey for each country
  group_by(location) %>% mutate(max_year = max(year)) %>% ungroup() %>%
  # Filter countries to those with post-covid survey
  mutate(pos_covid = case_when(max_year > 2020 ~ 1,
                               max_year <= 2020 ~ 0)) %>%
  filter(pos_covid == 1) %>%
  # Final clean
  filter(low != 0 & upp != 0 & zerodose != 0) %>%
  filter(vaccine %in% c("dtp1", "dtp3", selected_vars[1:3]) & cohort == "At 12-23 mos.") %>%
  filter(!(location %in% c("Bangladesh", "Cameroon", "Gabon", "Guinea",
                           "India", "Liberia", "Niger"))) %>%
  select(-cohort)

countries <- sort(unique(plot3$location))
x_breaks <- list(c(2010, 2019),
                 c(2014, 2019),
                 c(2016, 2021),
                 c(2011, 2019),
                 
                 c(2014, 2020),
                 c(2017, 2020),
                 c(2015, 2020),
                 
                 c(2012, 2021),
                 c(2008, 2019),
                 c(2018, 2022),
                 c(2016, 2020),
                 
                 c(2018, 2022),
                 c(2017, 2020),
                 c(2019, 2021),
                 c(2017, 2020))

x_scale <- list(c(seq(2007, 2010, 1), seq(2019, 2021, 1)),
                c(seq(2007, 2014, 1), seq(2019, 2021, 1)),
                c(seq(2010, 2016, 1), seq(2021, 2023, 1)),
                c(seq(2008, 2011, 1), seq(2019, 2021, 1)),
                
                c(seq(2011, 2014, 1), seq(2020, 2021, 1)),
                c(seq(2015, 2017, 1), seq(2020, 2022, 1)),
                c(seq(2008, 2015, 1), seq(2020, 2022, 1)),
                
                c(seq(2008, 2012, 1), seq(2021, 2022, 1)),
                c(seq(2005, 2008, 1), seq(2019, 2021, 1)),
                c(seq(2016, 2018, 1), seq(2022, 2023, 1)),
                c(seq(2014, 2016, 1), seq(2020, 2022, 1)),
                
                c(seq(2016, 2018, 1), seq(2022, 2024, 1)),
                c(seq(2015, 2017, 1), seq(2020, 2022, 1)),
                c(seq(2017, 2019, 1), seq(2021, 2023, 1)),
                c(seq(2014, 2017, 1), seq(2020, 2022, 1)))

x_limits <- list(c(2007, 2021),
                 c(2007, 2021),
                 c(2010, 2023),
                 c(2008, 2021),
                 
                 c(2011, 2021),
                 c(2015, 2022),
                 c(2008, 2022),
                 
                 c(2008, 2022),
                 c(2005, 2021),
                 c(2016, 2023),
                 c(2014, 2022),
                 
                 c(2016, 2024),
                 c(2015, 2022),
                 c(2017, 2023),
                 c(2014, 2022))

plot_list <- list()

selected_vars <- c("dtp1", "dtp3", "zd", "u1", "u2")

selected_vars_titles <- c( "DTP1-zero-dose", "DTP3-zero-dose",
                           "Zero-dose", "Undervaccinated w/ 1",
                          "Undervaccinated w/ 2")

selected_vars_colors <- c(carto_pal(name = "Safe")[4], carto_pal(name = "ag_GrnYl")[5],
                          carto_pal(name = "ag_Sunset")[1], carto_pal(name = "ag_Sunset")[4],
                          carto_pal(name = "ag_Sunset")[5])

## Without CI

for (c in 1:length(countries)) {
  
  plot <- ggplot(data = filter(plot3, location == countries[c]),
         mapping = aes(x = year, y = zerodose, color = vaccine, fill = vaccine)) +
    geom_line() + geom_point(size = 2.5) +
    # geom_ribbon(mapping = aes(ymin = low, ymax = upp),
    #             alpha = 0.4, color = NA) +
    scale_x_break(breaks = x_breaks[[c]], scales = 0.75) +
    scale_x_continuous(breaks = x_scale[[c]], limits = x_limits[[c]]) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(breaks = selected_vars, values = selected_vars_colors,
                      labels = selected_vars_titles, name = "zero-dose") +
    scale_color_manual(breaks = selected_vars, values = selected_vars_colors,
                       labels = selected_vars_titles, name = "zero-dose") +
    labs(title = paste0(countries[c]),
         x = NULL, y = "Proportion of zero-dose or under-vaccinated children") +
    theme_bw() + theme(legend.position = "bottom", legend.title = element_blank(),
                       plot.title = element_text(face = "bold"),
                       axis.text.x.top = element_blank(), axis.ticks.x.top = element_blank(),
                       axis.text.x.bottom = element_text(angle = 25)) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE),
           fill = guide_legend(nrow = 1, byrow = TRUE))
  
  plot_list[[length(plot_list) + 1]] <- plot
  
  save_lengend <- get_legend(plot)
}
rm(c, plot)

png(filename = paste0("Results_Evol_ZeroDose/ZeroDose_AllCountries.png"),
    width = 16, height = 20, res = 1200, units = "in")

ggarrange(print(plot_list[[1]]), print(plot_list[[2]]), print(plot_list[[3]]),
          print(plot_list[[4]]), print(plot_list[[5]]), print(plot_list[[6]]),
          print(plot_list[[7]]), print(plot_list[[8]]), print(plot_list[[9]]),
          print(plot_list[[10]]), print(plot_list[[11]]), print(plot_list[[12]]),
          print(plot_list[[13]]), print(plot_list[[14]]), print(plot_list[[15]]),
          common.legend = TRUE, legend = "bottom")

dev.off()

png(filename = paste0("Results_Evol_ZeroDose/ZeroDose_AllCountries1.png"),
    width = 16, height = 13, res = 1200, units = "in")
ggarrange(ggarrange(print(plot_list[[1]] + theme(legend.position = "none")),
          print(plot_list[[2]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[3]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[4]] + theme(legend.position = "none")),
          print(plot_list[[5]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[6]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[7]] + theme(legend.position = "none")),
          print(plot_list[[8]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[9]] + theme(legend.position = "none", axis.title.y = element_blank()))),
          save_lengend, ncol = 1, heights = c(1, 0.1))
dev.off()
png(filename = paste0("Results_Evol_ZeroDose/ZeroDose_AllCountries2.png"),
    width = 16, height = 10, res = 1200, units = "in")
ggarrange(ggarrange(print(plot_list[[10]] + theme(legend.position = "none")),
          print(plot_list[[11]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[12]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[13]] + theme(legend.position = "none")),
          print(plot_list[[14]] + theme(legend.position = "none", axis.title.y = element_blank())),
          print(plot_list[[15]] + theme(legend.position = "none", axis.title.y = element_blank()))),
          save_lengend, ncol = 1, heights = c(1, 0.1))
dev.off()

## With CI

plot_list <- list()

for (c in 1:length(countries)) {
  
  plot <- ggplot(data = filter(plot3, location == countries[c] & vaccine %in% selected_vars[1:3]),
                 mapping = aes(x = year, y = zerodose, color = vaccine, fill = vaccine)) +
    geom_line() + geom_point(size = 2.5) +
    geom_ribbon(mapping = aes(ymin = low, ymax = upp),
                alpha = 0.4, color = NA) +
    scale_x_break(breaks = x_breaks[[c]], scales = 0.75) +
    scale_x_continuous(breaks = x_scale[[c]], limits = x_limits[[c]]) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(breaks = selected_vars, values = selected_vars_colors,
                      labels = selected_vars_titles, name = "zero-dose") +
    scale_color_manual(breaks = selected_vars, values = selected_vars_colors,
                       labels = selected_vars_titles, name = "zero-dose") +
    labs(title = paste0(countries[c]),
         x = NULL, y = "Proportion of zero-dose or under-vaccinated children") +
    theme_bw() + theme(legend.position = "bottom", legend.title = element_blank(),
                       plot.title = element_text(face = "bold"),
                       axis.text.x.top = element_blank(), axis.ticks.x.top = element_blank(),
                       axis.text.x.bottom = element_text(angle = 25)) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE),
           fill = guide_legend(nrow = 1, byrow = TRUE))
  
  plot_list[[length(plot_list) + 1]] <- plot
  
  save_lengend <- get_legend(plot)
}
rm(c, plot)

png(filename = paste0("Results_Evol_ZeroDose/ZeroDose_AllCountries_WithCI.png"),
    width = 16, height = 20, res = 1200, units = "in")

ggarrange(print(plot_list[[1]]), print(plot_list[[2]]), print(plot_list[[3]]),
          print(plot_list[[4]]), print(plot_list[[5]]), print(plot_list[[6]]),
          print(plot_list[[7]]), print(plot_list[[8]]), print(plot_list[[9]]),
          print(plot_list[[10]]), print(plot_list[[11]]), print(plot_list[[12]]),
          print(plot_list[[13]]), print(plot_list[[14]]), print(plot_list[[15]]),
          common.legend = TRUE, legend = "bottom")

dev.off()

png(filename = paste0("Results_Evol_ZeroDose/ZeroDose_AllCountries1_WithCI.png"),
    width = 16, height = 13, res = 1200, units = "in")
ggarrange(ggarrange(print(plot_list[[1]] + theme(legend.position = "none")),
                    print(plot_list[[2]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[3]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[4]] + theme(legend.position = "none")),
                    print(plot_list[[5]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[6]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[7]] + theme(legend.position = "none")),
                    print(plot_list[[8]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[9]] + theme(legend.position = "none", axis.title.y = element_blank()))),
          save_lengend, ncol = 1, heights = c(1, 0.1))
dev.off()
png(filename = paste0("Results_Evol_ZeroDose/ZeroDose_AllCountries2_WithCI.png"),
    width = 16, height = 10, res = 1200, units = "in")
ggarrange(ggarrange(print(plot_list[[10]] + theme(legend.position = "none")),
                    print(plot_list[[11]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[12]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[13]] + theme(legend.position = "none")),
                    print(plot_list[[14]] + theme(legend.position = "none", axis.title.y = element_blank())),
                    print(plot_list[[15]] + theme(legend.position = "none", axis.title.y = element_blank()))),
          save_lengend, ncol = 1, heights = c(1, 0.1))
dev.off()
