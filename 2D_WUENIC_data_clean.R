#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 2/ Clean raw data: WUENIC coverage data



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(readxl)



# WHO data -----------------------------------------------------------------


#### Data #####

# Get data from WHO

bcg <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/BCG vaccination coverage.xlsx")
bcg <- bcg %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY)
colnames(bcg) <- c("year", "country", "vaccine", "proportion", "source")

dtp <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/DTP vaccination coverage.xlsx")
dtp <- dtp %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = case_when(ANTIGEN == "DTPCV3" ~ "DTP3",
                             ANTIGEN == "DTPCV1" ~ "DTP1"))
colnames(dtp) <- c("year", "country", "vaccine", "proportion", "source")

hepB <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/HepB vaccination coverage.xlsx")
hepB <- hepB %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = case_when(ANTIGEN == "HEPB3" ~ "HepB3",
                             ANTIGEN == "HEPB_BD" ~ "HepB-BD"))
colnames(hepB) <- c("year", "country", "vaccine", "proportion", "source")

hib3 <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/Hib3 vaccination coverage.xlsx")
hib3 <- hib3 %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = "Hib3")
colnames(hib3) <- c("year", "country", "vaccine", "proportion", "source")

mcv <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/MCV vaccination coverage.xlsx")
mcv <- mcv %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = case_when(ANTIGEN == "MCV1" ~ "MCV1",
                             ANTIGEN == "MCV2" ~ "MCV2"))
colnames(mcv) <- c("year", "country", "vaccine", "proportion", "source")

polio <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/Polio vaccination coverage.xlsx")
polio <- polio %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = case_when(ANTIGEN == "POL3" ~ "OPV3",
                             ANTIGEN == "IPV1" ~ "IPV1",
                             ANTIGEN == "IPV2" ~ "IPV2"))
colnames(polio) <- c("year", "country", "vaccine", "proportion", "source")

pneumo <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/PCV vaccination coverage.xlsx")
pneumo <- pneumo %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = case_when(ANTIGEN == "PCV1" ~ "PCV1",
                             ANTIGEN == "PCV3" ~ "PCV3"))
colnames(pneumo) <- c("year", "country", "vaccine", "proportion", "source")

rota <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/RV vaccination coverage.xlsx")
rota <- rota %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = case_when(ANTIGEN == "ROTA1" ~ "RV1",
                             ANTIGEN == "ROTAC" ~ "RV-FD"))
colnames(rota) <- c("year", "country", "vaccine", "proportion", "source")

yf <- read_excel("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/WHO-UNICEF/Coverage/YF vaccination coverage.xlsx")
yf <- yf %>%
  select(YEAR, NAME, ANTIGEN, COVERAGE, COVERAGE_CATEGORY) %>%
  mutate(ANTIGEN = "YF")
colnames(yf) <- c("year", "country", "vaccine", "proportion", "source")

# Merge all together

who <- rbind(bcg, dtp)
who <- rbind(who, hepB)
who <- rbind(who, hib3)
who <- rbind(who, mcv)
who <- rbind(who, polio)
who <- rbind(who, pneumo)
who <- rbind(who, rota)
who <- rbind(who, yf)
rm(bcg, dtp, hepB, hib3, mcv, polio, pneumo, rota, yf)


#### Clean ####

who <- who %>%
  mutate(proportion = proportion/100)
who$proportion[who$proportion >= 1] <- 1

who <- filter(who, year >= 2000)

who$country[who$country == "Democratic Republic of the Congo"] <- "Congo Democratic Republic"
who$country[who$country == "Côte d'Ivoire"] <- "Cote d'Ivoire"
who$country[who$country == "United Republic of Tanzania"] <- "Tanzania"
who$country[who$country == "Bolivia (Plurinational State of)"] <- "Bolivia"
who$country[who$country == "Kyrgyzstan"] <- "Kyrgyz Republic"
who$country[who$country == "Viet Nam"] <- "Vietnam"


#### Save ####

write.csv(who, file = "Data/WUENIC_vaccination_coverage.csv", row.names = FALSE)