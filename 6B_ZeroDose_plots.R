#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 6/ Zero-dose and undervacc calcs: plots



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(rcartocolor)
library(ggbreak)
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

zerodose_cou_survey <- data.frame()

for (cohort in 1:3) {
  
  add <- read.csv(paste0("Results_Evol_ZeroDose/Tables/ZeroDose_Country_PerSurvey", files_list[cohort], ".csv")) %>%
    mutate(cohort = paste0(names_list[cohort])) %>% filter(year >= 2010)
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

# Countries: compare pre and post covid

plot2 <- plot2 %>%
  # Get latest survey for each country
  group_by(location) %>% mutate(max_year = max(year)) %>% ungroup() %>%
  # Filter countries to those with post-covid survey
  mutate(pos_covid = case_when(max_year > 2020 ~ 1,
                               max_year <= 2020 ~ 0)) %>%
  filter(pos_covid == 1) %>%
  # Get only the latest survey pre-covid (and post-covid if there were +1)
  mutate(pos_covid = case_when(year > 2020 ~ 1,
                               year <= 2020 ~ 0)) %>%
  group_by(location, pos_covid) %>%
  mutate(max_year = max(year)) %>% ungroup() %>%
  filter(year == max_year) %>%
  select(-max_year) %>%
  # Fancy label for countries (only to appear on the right side of plot)
  mutate(location_label = paste0(location, " (", year, ")")) %>%
  mutate(location_label = ifelse(pos_covid == 1, location_label, NA)) %>%
  # Label countries where zero-dose increases
  group_by(location, vaccine) %>%
  mutate(zd_before = ifelse(pos_covid == 0, zerodose, NA)) %>%
  mutate(zd_after = ifelse(pos_covid == 1, zerodose, NA)) %>%
  mutate(zd_before = max(zd_before, na.rm = TRUE)) %>%
  mutate(zd_after = max(zd_after, na.rm = TRUE)) %>%
  mutate(increase = case_when(zd_after > zd_before ~ 1,
                              zd_after <= zd_before ~ 0)) %>%
  select(-c(zd_before, zd_after)) %>% ungroup() %>%
  # Final clean
  filter(vaccine %in% selected_vars[1:3] & cohort == "At 12-23 mos.")

png(filename = paste0("Results_Evol_ZeroDose/Country_Change.png"),
    width = 12, height = 7, res = 1200, units = "in")

ggplot(data = plot2,
       mapping = aes(x = pos_covid, y = zerodose, group = location)) +
  geom_line(aes(color = vaccine, fill = vaccine, shape = vaccine)) +
  geom_point(aes(color = vaccine, fill = vaccine, shape = vaccine)) +
  ggrepel::geom_text_repel(filter(plot2, increase == 1 & vaccine == "zd"),
                           mapping = aes(x = pos_covid, y = zerodose,
                                         label = location_label,color = vaccine),
                           nudge_x = 1) +
  scale_x_continuous(breaks = c(0, 1), labels = c("Pre-COVID", "Post-COVID")) +
  scale_y_continuous(limits = c(0,0.35), labels = scales::percent) +
  scale_shape_manual(breaks = selected_vars, values = c(5,17,6,1,15), labels = selected_vars_titles) +
  scale_fill_manual(breaks = selected_vars, values = selected_vars_colors, labels = selected_vars_titles) +
  scale_color_manual(breaks = selected_vars, values = selected_vars_colors, labels = selected_vars_titles) +
  labs(x = NULL, y = "Children on each cascade of immunisation step") +
  theme_bw() + theme(legend.position = "bottom", legend.title = element_blank(),
                     axis.text.x = element_text(angle = 15)) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE),
         fill = guide_legend(nrow = 1, byrow = TRUE)) +
  facet_wrap(. ~ vaccine, scales = "free", space = "free_x",
             labeller = as_labeller(c(
               "zd" = " Zero-dose",
               "u1" = "Undervaccinated w/ 1",
               "u2" = "Undervaccinated w/ 2")))
dev.off()
