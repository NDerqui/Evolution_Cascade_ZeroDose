#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#
# Evolution of immunisation cascade: Zero-dose and under-vaccinated children trend #
#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


# 1/ Extracting raw data from DHS files



# SET UP ------------------------------------------------------------------


rm(list = ls())

library(tidyverse)
library(foreign)    # read.dbf
library(haven)      # read_sav


# Dummy data folder for the unzipped file

dir.create("Temp folder")

# Create folder for extracted data

dir.create("Data")



# DHS VAX INFO ------------------------------------------------------------


## AIM ##

# Read all the DHS datasets
# Get information on which variables are there


#### Loop ####

# Set variables' groups

antigens <- c("BCG", "DTP", "DPT", "DT", "Td", "DTaP", "Tdap",
              "Polio", "polio", "OPV", "IPV", "Influenza", "influenza",
              "Measles", "measles", "MCV",
              "Rubella", "RCV", "rubella", "MMR", 
              "HB", "Hepatitis", "hepatitis", "HepB",
              "Hib", "Haemophilus",
              "Pneumo", "pneumo", "Rota", "rota",
              "meningococcal", "Meningococcal", "MenA", "MenACWY",
              "Typh", "typh", "TCV", "Ty21", "Vi",
              "JE", "encephalitis", "Encephalitis", 
              "Yellow", "yellow", "YF", "Penta", "Hexa")

# Set your folder

folder <- "KR_all"

# Get list of elements

list_dhs <- grep(list.files(paste0("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/DHS/Data/", folder)),
                 pattern = "^desktop\\.ini$", value = TRUE, invert = TRUE)

# Get an empty database to start loop

information <- data.frame(antigen = NA, var = NA, description = NA,
                          country_phase = NA, year = NA)

# Loop

for (i in 1:length(list_dhs)) {
  
  # Get the data
  
  unzip(zipfile = paste0("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/DHS/Data/", folder, "/", list_dhs[i]),
        files = paste0(substr(list_dhs[i], 1, 6), "FL.SAV"), exdir = "Temp folder")
  
  x <- read_sav(paste0("Temp folder/", substr(list_dhs[i], 1, 6), "FL.SAV"))
  
  # Colnames to CAP
  
  colnames(x) <- toupper(colnames(x))
  
  # Loop through every antigen

  for (j in 1:length(antigens)) {
    for (k in colnames(x)) {
      
      if (!is.null(attr(x[[k]], which = "label"))) {
        
        result <- grepl(pattern = antigens[j], x = attr(x[[k]], which = "label"),
                        fixed = TRUE)
        
      } else {
        result <- FALSE
      }
      
      if(result == TRUE) {
          information[nrow(information)+1, 1] <- antigens[j]
          information[nrow(information), 2] <- colnames(x[k])
          information[nrow(information), 3] <- attr(x[[k]], which = "label")
          information[nrow(information), 4] <- x["V000"][1,1]
          information[nrow(information), 5] <- x["V007"][1,1]
      } 
        
      
    }
  }
  
}

# All data extracted, clean environment

rm(i, j, k, result, x)
unlink("Temp folder/*")


#### Dictionary ####

# Create a Vaccination Variables' dictionary

# Get rid of NA

information <- information[complete.cases(information),]

# Cleaning

information <- information %>%
  # Signal the "standard" DHS vars
  mutate(standard = case_when(
    var %in% c("H2", "H2Y", "H2M", "H2D",
               "H0", "H0Y", "H0M", "H0D",
               "H3", "H3Y", "H3M", "H3D",
               "H4", "H4Y", "H4M", "H4D",
               "H5", "H5Y", "H5M", "H5D",
               "H6", "H6Y", "H6M", "H6D",
               "H7", "H7Y", "H7M", "H7D",
               "H8", "H8Y", "H8M", "H8D",
               "H9", "H9Y", "H9M", "H9D",
               "H9A", "H9AY", "H9AM", "H9AD",
               "H50", "H50Y", "H50M", "H50D",
               "H60", "H60Y", "H60M", "H60D",
               "H61", "H61Y", "H61M", "H61D",
               "H62", "H62Y", "H62M", "H62D",
               "H63", "H63Y", "H63M", "H63D",
               "H54", "H54Y", "H54M", "H54D",
               "H55", "H55Y", "H55M", "H55D",
               "H56", "H56Y", "H56M", "H56D",
               "H57", "H57Y", "H57M", "H57D",
               "H58", "H58Y", "H58M", "H58D",
               "H59", "H59Y", "H59M", "H59D",
               "H64", "H64Y", "H64M", "H64D",
               "H65", "H65Y", "H65M", "H65D",
               "H66", "H66Y", "H66M", "H66D",
               "H51", "H51Y", "H51M", "H51D",
               "H52", "H52Y", "H52M", "H52D",
               "H53", "H53Y", "H53M", "H53D") ~ 1)) %>%
  mutate(standard = case_when(standard == 1 ~ 1,
                             is.na(standard) ~ 0)) %>%
  select(standard, antigen, var, description, country_phase, year) %>%
  # Reduce the options of antigens
  mutate(antigen = case_when(antigen == "BCG" ~ "BCG",
                             antigen == "DTP" | antigen == "DPT" | antigen == "DT" | antigen == "Td" | antigen == "Tdap" | antigen == "DTaP" ~ "DTP",
                             antigen == "HB" | antigen == "HepB" | antigen == "Hepatitis" | antigen == "hepatitis" ~ "HepB",
                             antigen == "Hib" | antigen == "Haemophilus" ~ "Hib", 
                             antigen == "Influenza" | antigen == "influenza" ~ "Influenza",
                             antigen == "Measles" | antigen == "measles" | antigen == "MCV" ~ "MCV",
                             antigen == "MMR" ~ "MMR",
                             antigen == "Rubella" | antigen == "rubella" | antigen == "RCV"  ~ "RCV",
                             antigen == "Polio" | antigen == "polio" | antigen == "OPV" ~ "OPV",
                             antigen == "IPV" ~ "IPV",
                             antigen == "meningococcal" | antigen == "Meningococcal" | antigen == "MenA" | antigen == "MenACWY" ~ "MenA",
                             antigen == "Pneumo" | antigen == "pneumo" ~ "Pneumo",
                             antigen == "Rota" | antigen == "rota" ~ "Rota",
                             antigen == "Typh" | antigen == "typh" | antigen == "Ty21" | antigen == "Vi" | antigen == "TCV" ~ "Typh",
                             antigen == "JE" | antigen == "encephalitis" | antigen == "Encephalitis" ~ "JE",
                             antigen == "Yellow" | antigen == "yellow" | antigen == "YF" ~ "YF",
                             antigen == "Penta" ~ "Penta",
                             antigen == "Hexa" ~ "Hexa")) %>%
  arrange(standard, antigen, var)

# Unique values

information <- information %>%
  group_by(var) %>%
  filter(row_number() == 1) %>%
  ungroup()

# Extracting information from the description

information <- information %>%
  mutate(dose_0 = case_when(grepl(" 0", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("-0", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("0 ", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(dose_1 = case_when(grepl(" 1", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("-1", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("1 ", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(dose_2 = case_when(grepl(" 2", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("-2", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("2 ", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(dose_3 = case_when(grepl(" 3", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("-3", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("3 ", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(dose_4 = case_when(grepl(" 4", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("-4", description, fixed = TRUE) == TRUE ~ TRUE,
                            grepl("4 ", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(dose = case_when(dose_0 == TRUE ~ 0,
                          dose_1 == TRUE ~ 1,
                          dose_2 == TRUE ~ 2,
                          dose_3 == TRUE ~ 3,
                          dose_4 == TRUE ~ 4)) %>%
  mutate(booster = case_when(grepl("Booster", description, fixed = TRUE) == TRUE ~ 1,
                             grepl("booster", description, fixed = TRUE) == TRUE ~ 1,
                             grepl("BOOSTER", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(booster = case_when(booster == 1 ~ 1,
                             is.na(booster) ~ 0))  %>%
  mutate(date_day = case_when(grepl("day", description, fixed = TRUE) == TRUE ~ TRUE,
                              grepl("Day", description, fixed = TRUE) == TRUE ~ TRUE,
                              grepl("DAY", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(date_month = case_when(grepl("month", description, fixed = TRUE) == TRUE ~ TRUE,
                                grepl("Month", description, fixed = TRUE) == TRUE ~ TRUE,
                                grepl("MONTH", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(date_year = case_when(grepl("year", description, fixed = TRUE) == TRUE ~ TRUE,
                               grepl("Year", description, fixed = TRUE) == TRUE ~ TRUE,
                               grepl("YEAR", description, fixed = TRUE) == TRUE ~ TRUE)) %>%
  mutate(date_info = case_when(date_day == TRUE | date_month == TRUE | date_year == TRUE ~ 1,
                               is.na(date_day) & is.na(date_month) & is.na(date_year) ~ 0))

for (i in 1:length(antigens)) {
  
  result <- grepl(pattern = antigens[i], x = information$description,
                    fixed = TRUE)
  information[, paste0(antigens[i])] <- result
}

# Remove unwanted vars

unique(information$description[information$standard == 0])

##### omitting #####

# Omitting non-related stuff

omitting <- c(
  # BCG
  "BCG scar on arm or shoulder", "BCG scar", "BCG place", "Secteur BCG",
  "Last vaccine: BCG (Ne lindje)", "Shoulder where BCG is placed",
  "BCG day (Ethiopia calendar)", "BCG month (Ethiopia calendar)",
  # DTP
  "Heard or seen malaria messages in the last 6 months about intra-domiciliary DDT spraying campaign",
  "Treatment topic discussed: use of RDT",
  "DPT 1 place", "DPT 2 place", "DPT 3 place", "Last Birth - Place of DPT vaccine",
  "Last Birth - Place of second DPT vaccine", "Last Birth - Place of third DPT vaccine",
  "Secteur DTC 1", "Secteur DTC 2", "Secteur DTC 3",
  "Type of vaccination administered Combo/Penta/DPT",
  "Check card/mother Pentavalent or DPT-HepB-HiB",
  "Last vaccine: DTP-HepB-Hib - 1 (2-muajsh)",
  "Last vaccine: DTP-HepB-Hib - 2 (4-muajsh)",
  "Last vaccine: DTP-HepB-Hib - 3 (6-muajsh)",
  "Number of DPT booster vaccines", "Number of DPT vaccines",
  "Place received DPT 2",
  "ADDTL NO OF BOYS DESIRED", "ADDTL NO OF GIRLS DESIRED",
  "Amoxicillin DT tablets",
  "Cough: advice of Tdl herbalist", "Fever: advice of Tdl herbalist",
  "DPT 1 day (Ethiopia calendar)", "DPT 2 day (Ethiopia calendar)",
  "DPT 3 day (Ethiopia calendar)", "DPT-HepB-Hib 1 day (Ethiopia calendar)",
  "DPT-HepB-Hib 2 day (Ethiopia calendar)", "DPT-HepB-Hib 3 day (Ethiopia calendar)",
  "DPT 1 month (Ethiopia calendar)", "DPT 2 month (Ethiopia calendar)",
  "DPT 3 month (Ethiopia calendar)", "DPT-HepB-Hib 1 month (Ethiopia calendar)",
  "DPT-HepB-Hib 2 month (Ethiopia calendar)", "DPT-HepB-Hib 3 month (Ethiopia calendar)",
  "DPT B date", "Number of penta+DPT from mother",
  #HepB
  "Hepatitis B: día", "Hepatitis B: mes", "Hepatitis B: año",
  "Ever heard of hepatitis", "Can a person avoid getting hepatitis",
  "Hepatitis can be avoided by: safe sex", "Hepatitis can be avoided by: safe blood transfer",
  "Hepatitis can be avoided by: disposable syringe",
  "Hepatitis can be avoided by: avoid contaminated food/water",
  "Hepatitis can be avoided by: avoid contact with contaminated person",
  "Hepatitis can be avoided by: instruments of dentist properly sterilized",
  "Hepatitis can be avoided by: others", "Hepatitis can be avoided by: don't know",
  "Ever been told that you have hepatitis",
  "Type of hepatitis: A", "Type of hepatitis: B", "Type of hepatitis: C",
  "Type of hepatitis: don't know", "Currently suffering from hepatitis",
  "Ever heard of hepatitis C",
  "Source of information about hepatitis C:TV",
  "Source of information about hepatitis C:Radio",
  "Source of information about hepatitis C:Newspaper/magazine",
  "Source of information about hepatitis C:Pamphlet/brochure",
  "Source of information about hepatitis C:Poster",
  "Source of information about hepatitis C:Community meeting",
  "Source of information about hepatitis C:Home visit health wo",                          
  "Source of information about hepatitis C:Facility-based healt",                          
  "Source of information about hepatitis C:Husand",                                        
  "Source of information about hepatitis C:Other relative/frien",                          
  "Source of information about hepatitis C:Others",                                        
  "Source of information about hepatitis C:No source",                                     
  "Source of information about hepatitis C:Don't know",                                    
  "Ways hepatitis C spreads:Heterosexual sex",                                             
  "Ways hepatitis C spreads:Homosexual sex",                                               
  "Ways hepatitis C spreads:Contact with infected blood through",                          
  "Ways hepatitis C spreads:Casual physical contact",                                      
  "Ways hepatitis C spreads:Mother to child transmission",                                 
  "Ways hepatitis C spreads:Mosquitos/insect bites",                                       
  "Ways hepatitis C spreads:Smoking/cigarettes/shisa",                                     
  "Ways hepatitis C spreads:Other",                                                        
  "Ways hepatitis C spreads:Don't know",                                                   
  "Ever heard of Hepatitis B or C",                                                        
  "Can a person do something to avoid getting Hepatitis B or C",                           
  "Avoid getting hepatitis B or C: Practice safe sex",                                     
  "Avoid getting hepatitis B or C: Safe blood transfer",                                   
  "Avoid getting hepatitis B or C: Use disposable syringe",                                
  "Avoid getting hepatitis B or C: Avoid contaminated food/water",                         
  "Avoid getting hepatitis B or C: Avoid contact with infected person",                    
  "Avoid getting hepatitis B or C: Ensure instruments of dentists are properly sterilized",
  "Avoid getting hepatitis B or C: Other",                                                 
  "Avoid getting hepatitis B or C: Don't know",                                            
  "Ever been tested for Hepatitis B or C",                                                 
  "Months ago tested for Hepatitis B or C",                                                
  "Result of Thalassemia test: HB-E",                                                      
  "Result of Thalassemia test: HB-D",                                                      
  "Result of Thalassemia test: HB-C",                                                      
  "Result of Thalassemia test: HB-S",                                                      
  "Had hepatitis", "Time first told had hepatitis",
  "Number of Hepatitis B vaccines",                                                     
  "When was the first Hepatitis vaccination received?",                                    
  "How many times was the Hepatitis vaccination received?",                                
  "Received antihepatitis B0",                                                             
  "Antihepatitis B0 day", "Antihepatitis B0 month", "Antihepatitis B0 year",                                                                 
  "Received antihepatitis B1",                                                             
  "Antihepatitis B1 day", "Antihepatitis B1 month", "Antihepatitis B1 year",                                                                 
  "Received antihepatitis B2",                                                             
  "Antihepatitis B2 day", "Antihepatitis B2 month", "Antihepatitis B2 year",                                                                 
  "Received antihepatitis B3",                                                             
  "Antihepatitis B3 day", "Antihepatitis B3 month", "Antihepatitis B3 year",
  "When first hepatitis vaccine was received", "Hepatitis B", "Hepatitis A",                                                                           
  "Number of Hepatitis B vaccinations (mother's report)",
  "Number of Hepatitis B vaccine", 
  "Received Hepatitis A1", "Hepatitis A1 day" , "Hepatitis A1 month", "Hepatitis A1 year",
  "Received Hepatitis A2", "Hepatitis A2 day", "Hepatitis A2 month", "Hepatitis A2 year",
  "Antihepatitis triple viral day", "Antihepatitis triple viral month",                                                     
  "Antihepatitis triple viral year", "Last vaccine: HepB -0 (Ne lindje)",
  "Amount spent for hepatitis B injection (Peso)",
  "Hepatitis B injection cost type", "A hepatitis B vaccination",
  "Number of hepatitis B  vaccines", "Read consent statement (Hepatitis B)",
  "When hepatitis B was given",
  "Result of Hepatitis B test", "Result of measuring (Hepatitis B)",
  "Number of Hepatitis vaccines", "Number of hepatitis vaccines",
  "Ever heared about Hepatitis C",
  "From where did you last see or hear about Hepatitis C virus",
  "Ways a person can be infected with Hepatitis - Sex",
  "Ways a person can be infected with Hepatitis - Abnormal sex",
  "Ways a person can be infected with Hepatitis - Blood",
  "Ways a person can be infected with Hepatitis - Injections",
  "Ways a person can be infected with Hepatitis - Shaving machi",
  "Ways a person can be infected with Hepatitis - Food",
  "Ways a person can be infected with Hepatitis - Mother to chi",
  "Ways a person can be infected with Hepatitis - Insects",
  "Ways a person can be infected with Hepatitis - Other",
  "Heard of STD's - Hepatitis B/Jaundice", "Heard of: hepatitis",
  "Sign of STI infection:Hepatitis", "Ever heard about Hepatitis",
  "Person can avoid Hepatitis",
  "Avoid getting Hepatitis by: safe sex",
  "Avoid getting Hepatitis by: safe blood transfer",
  "Avoid getting Hepatitis by: disposable syringe",
  "Avoid getting Hepatitis by: avoid contaminated food/water",
  "Avoid getting Hepatitis by: avoid contact with infected person",
  "Avoid getting Hepatitis by: dentist instruments sterilized",
  "Avoid getting Hepatitis by: other",
  "Avoid getting Hepatitis by: no response",
  "Avoid getting Hepatitis by: don't know",
  "Can protect from hepatitis/HIV/AIDS by using new syringe/needle only",
  "Can protect from hepatitis/HIV/AIDS by testing blood before transfusion",
  "STDs heard of: hepatitis", "have you heard of hepatitis?",
  "Please tell me the name of all STI diseases you have ever heard? Hepatitis C or B",
  "Hepatitis", "Received Anti-Hepatitis", "Hepatitis subsample",
  # Hib
  # Influenza
  # MCV
  "Ever had German measles vaccin", "Had measles", "Ever had measles",
  "Measles reported by mother", "Must receive during first year: Measles",
  "Treated the measles", "Treated measles. - antibiotic", "Treated measles- liquid",
  "Treated measles - tablet", "Treated measles - injection", "Treated measles - hospital,PMI",
  "Treated measles - other", "Treated measles -  Don\"t know", "Ever Have Measles",
  "Age had measles (months)", "Measles place", "Ever ill with measles",
  "Ever have Measles", "Med cause death: measles",
  "Mother cause death: measles", "Has ever had measles",                                                
  "Last 12 months child had: measles", "Last Birth - Place of first Measles vaccine",
  "Last Birth - Place of second Measles vaccine",
  "Age for 1st vacc measles", "Already had measles", "Already had the measles",
  "Age when child had measles", "Number of measles vaccines",
  "Number of Measles vaccines", "2 wks Bef. Death: had measles",
  "Had Measles last 2 weeks", "Age when had measles",
  "Mother's report of Measles or MMR injection (number)", "Ever have measles",
  "Measles before death", "Child ever had measles?", "Age of child when had measles?",
  "Measles day (Ethiopia calendar)", "Measles month (Ethiopia calendar)",
  "CS Sample weight : Measles/tetanus sub-sample",
  # MMR
  "Place received MMR", "Number of MMR vaccines", "Months when MMR was given",
  # Rubella
  # OPV
  "Received Inactivated polio", "Type of chronic disability: Polio",
  "When first polio was given", "Polio: numero de doses", "Number of polio vaccs given",
  "When fist polio given", "Polio 1 place", "Polio 2 place", "Polio 3 place",
  "Ever have Polio", "Number of polio vaccines from NID",
  "Third polio before first birthday",
  "Number of times received polio vaccine from NID", "Number of Polio vaccines (NID)",
  "Age at first polio vaccine", "Times Polio vaccine was given", "Last 12 months child had: polio",
  "Secteur Polio 1", "Secteur Polio 2", "Secteur Polio 3",
  "Last vaccine: OPV-3 (6-muajsh)", "Last vaccine: OPV-R1 (2 vjec)",
  "Number of Polio vaccines", "Campaign 7 (Polio/Vit. A, 22-24 August, 2006)",
  "Number of Inactive Polio vaccines", "Poliomyélite",
  "Number of vaccinations against  Poliomyélite",
  "Number of times polio dose given (excluding natl immun days)",
  "Polio at birth day (Ethiopia calendar)", "Polio 1 day (Ethiopia calendar)",
  "Polio 2 day (Ethiopia calendar)", "Polio 3 day (Ethiopia calendar)",
  "Polio at birth month (Ethiopia calendar)", "Polio 1 month (Ethiopia calendar)",
  "Polio 2 month (Ethiopia calendar)", "Polio 3 month (Ethiopia calendar)",
  "Date of polio B", "Polio 0 place",
  # IPV
  # MenA
  "\"Anti-Meningococcal\"",
  # PCV
  "Other illnesses associated with TB: pneumonia",
  "In last 12 months heard about a vaccine against pneumonia and meningitis",
  "Took the child to be vaccinated against pneumonia and meningitis",
  "Med cause death: pneumonia", "Rec. pneumonia: wheezing",
  "Rec pneumonia: rapid breathing", "Rec. pneumonia: fever",
  "Rec. pneumonia:retracted chest", "Rec. pneumonia: dif. breathing",
  "Rec. pneumonia: does not eat", "Rec. pneumonia: other",
  "Rec. pneumonia: DK",
  "have you heard of pneumonia?","Pneumonia",
  # Rota
  "Number of rotavirus vaccinations",
  "2nd/ last rotavirus vaccine before 8 months of age",
  "When first rotavirus was give",
  "Rotavirus 1 day (Ethiopia calendar)", "Rotavirus 2 day (Ethiopia calendar)",
  "Rotavirus 1 month (Ethiopia calendar)", "Rotavirus 2 month (Ethiopia calendar)",
  # JE
  "Best drugs to treat malaria for children : QUININE INJECTION/IV",
  "Best drugs to treat malaria for children : ARTESUNATE (INJECTION/IV)",
  "Best drugs to treat malaria for children : INJECTION",
  "Best drugs to treat malaria for adults: QUININE INJECTION/IV",
  "Best drugs to treat malaria for adults: ARTESUNATE (INJECTION/IV)",
  "Best drugs to treat malaria for adults: INJECTION",
  "Inflation factors for project provinces (SPROJECT)",
  # YF
  "Country specific other food: Yellow Fruits",                                                                                             
  "Times gave child apricot, palm nuts, or yellow melon",
  "Last 7 days - Fruits/Yellow Vegetables",
  "Last 7 days - apricot, palm nuts, or yellow melon",
  "Symptoms indicating that should take child to health facility for treatment : Hot skin and yellowed eyes",
  "Hanging lamp (yellow with no cover) in house",                                                                                             
  "Malaria symptoms: yellow urine / dark colored urine",
  "Symptoms of malaria in a young child: red, yellow eyes",
  "Yellow milk given to child",
  "Given first yellow breastmilk",
  "Gave yellow milk to child",
  "Gave the first yellow milk",
  "Reason of not given the first yellow milk",
  "Gave child pumpkin carrots, squash (yellow or orange inside)",
  "Baby: mango, papaya, durian, jackfruit or yellow/red fruits",
  "Mother: mango, papaya, durian, jackfruit or yellow/red fruit",
  "Gave child: yellow vegetables (carrots, pumpkin)",
  "Times last day was given: yellow vegetables (carrots, pumpkin)",
  "Gave child: yellow fruits (mango, papaya, zapote, chontaduro)",
  "Times last day was given: yellow fruits (mango, papaya, zapote, chontaduro)",
  "Main Malaria symptoms: yellow urine/ eye",
  "Knows malaria symtpoms: yellow urine / eyes",
  "Mother ate: pumpkin, carrots, squash or sweet potatoes that or yellow or orange inside",
  "Mother ate: ripe mangoes, papayas, melon or any other fruit yellow or orange inside",
  "Symptoms: yellow eyes",
  "Seen/heard of yellow FP flower",
  "Woman ate: Any fruits that are dark yellow or orange inside",
  "Respondent ate: any fruits that are dark yellow or orange inside",
  "Drank/ate: Sweet red bell pepper, pumpkin or carrots that are yellow or orange inside",
  "Drank/ate: Ripe persimmons, or ripe fresh apricots, dried apricots or dried peaches or other fruits that are dark yellow or orange inside",
  "Knows malaria symptoms: eyes turn yellow or other color",
  "Knows malaria symptoms: urine turn yellow or other color",
  "Place heard of AIDS: Yellow line (MTN)",
  "Gave child pumpkin, carrots, squash (yellow or orange inside)",
  "Diarrhea: Dry/yellow skin",
  "Times gave child apricot, palm nuts, yellow melon",
  "NA - Mother had pumpkin, carrots, squash (yellow or orange inside)")
  
information <- information %>% filter(!(description %in% omitting))

# Omitting all with Typh (too unrelated things captured)

information <- information %>% filter(antigen != "Typh")

##### omitting #####


#### Save ####

write.csv(information, file = "Data/All_Vax_available.csv", row.names = FALSE)



# DHS VAX DATA ----------------------------------------------------------------


## AIM ##

# Read all the DHS databases
# Basic function: data <- read_table("AOIR71FL.DAT", col_names = FALSE)
# But we want a nice loop to read all the elements

# In this case, different phases have diff number of vars - problem
# Thus, extract specific variables
# Use "var" disctionary to do this


#### Loop All ####

# Set variables' groups

var_basic <- c("CASEID", "V000", "V001", "V002", "V005", "V006", "V007")
var_basic_names <- c("id", "country_phase", "cluster_no", "hh_no", "weight", "int_month", "int_year")

var_geo <- c("V024", "V025", "V026")
var_geo_names <- c("geo_region", "geo_urban", "geo_place")

var_hh <- c("V130", "V131", "V151", "V190", "V705", "V717")
var_hh_names <- c("hh_religion", "hh_ethnic", "hh_sex_head", "hh_wealth", "hh_husband_ocu", "hh_occupation")

var_mat <- c("V013", "V106", "V501", "V467A", "V467B", "V467C", "V467D")
var_mat_names <- c("mat_age", "mat_education", "mat_marriage", "mat_hc_know", "mat_hc_permit", "mat_hc_money", "mat_hc_distance")

var_demo <- c("V201", "BORD", "B1", "B2", "B4", "B5", "B8", "H1", "M14")
var_demo_names <- c("total_kids", "birth_order", "dob_month", "dob_year", "sex", "alive", "age", "health_card", "anc_visits")

var_vax <- c("H2", "H2Y", "H2M", "H2D",
             "H0", "H0Y", "H0M", "H0D",
             "H3", "H3Y", "H3M", "H3D",
             "H4", "H4Y", "H4M", "H4D",
             "H5", "H5Y", "H5M", "H5D",
             "H6", "H6Y", "H6M", "H6D",
             "H7", "H7Y", "H7M", "H7D",
             "H8", "H8Y", "H8M", "H8D",
             "H9", "H9Y", "H9M", "H9D",
             "H9A", "H9AY", "H9AM", "H9AD",
             "H60", "H60Y", "H60M", "H60D",
             "H50", "H50Y", "H50M", "H50D",
             "H61", "H61Y", "H61M", "H61D",
             "H62", "H62Y", "H62M", "H62D",
             "H63", "H63Y", "H63M", "H63D",
             "H54", "H54Y", "H54M", "H54D",
             "H55", "H55Y", "H55M", "H55D",
             "H56", "H56Y", "H56M", "H56D",
             "H57", "H57Y", "H57M", "H57D",
             "H58", "H58Y", "H58M", "H58D",
             "H59", "H59Y", "H59M", "H59D",
             "H64", "H64Y", "H64M", "H64D",
             "H65", "H65Y", "H65M", "H65D",
             "H66", "H66Y", "H66M", "H66D",
             "H51", "H51Y", "H51M", "H51D",
             "H52", "H52Y", "H52M", "H52D",
             "H53", "H53Y", "H53M", "H53D")
var_vax_names <- c("BCG", "BCG_y", "BCG_mo", "BCG_d",
                   "OPV0", "OPV0_y", "OPV0_m", "OPV0_d",
                   "DTP1", "DTP1_y", "DTP1_mo", "DTP1_d",
                   "OPV1", "OPV1_y", "OPV1_mo", "OPV1_d",
                   "DTP2", "DTP2_y", "DTP2_mo", "DTP2_d",
                   "OPV2", "OPV2_y", "OPV2_mo", "OPV2_d",
                   "DTP3", "DTP3_y", "DTP3_mo", "DTP3_d",
                   "OPV3", "OPV3_y", "OPV3_mo", "OPV3_d",
                   "MCV1", "MCV1_y", "MCV1_mo", "MCV1_d",
                   "MCV2", "MCV2_y", "MCV2_mo", "MCV2_d",
                   "IPV", "IPV_y", "IPV_mo", "IPV_d",
                   "HepB0", "HepB0_y", "HepB0_mo", "HepB0_d",
                   "HepB1", "HepB1_y", "HepB1_mo", "HepB1_d",
                   "HepB2", "HepB2_y", "HepB2_mo", "HepB2_d",
                   "HepB3", "HepB3_y", "HepB3_mo", "HepB3_d",
                   "Pneumo1", "Pneumo1_y", "Pneumo1_mo", "Pneumo1_d",
                   "Pneumo2", "Pneumo2_y", "Pneumo2_mo", "Pneumo2_d",
                   "Pneumo3", "Pneumo3_y", "Pneumo3_mo", "Pneumo3_d",
                   "Rota1", "Rota1_y", "Rota1_mo", "Rota1_d",
                   "Rota2", "Rota2_y", "Rota2_mo", "Rota2_d",
                   "Rota3", "Rota3_y", "Rota3_mo", "Rota3_d",
                   "Hib1", "Hib1_y", "Hib1_mo", "Hib1_d",
                   "Hib2", "Hib2_y", "Hib2_mo", "Hib2_d",
                   "Hib3", "Hib3_y", "Hib3_mo", "Hib3_d",
                   "Penta1", "Penta1_y", "Penta1_mo", "Penta1_d",
                   "Penta2", "Penta2_y", "Penta2_mo", "Penta2_d",
                   "Penta3", "Penta3_y", "Penta3_mo", "Penta3_d")

var_atypical <- unique(information$var[information$standard == 0])

# Set your folder

folder <- "KR_all"

# Get list of elements

list_dhs <- grep(list.files(paste0("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/DHS/Data/", folder)),
                 pattern = "^desktop\\.ini$", value = TRUE, invert = TRUE)

# Separate the data extraction into 6 steps

steps <- c(1:8)
steps_starters <- c(1, 51, 101, 151, 201, 251, 301, 351)
steps_ends <- c(50, 100, 150, 200, 250, 300, 350, length(list_dhs))

# Loop for every step

for (step in 1:8) {
  
  # Get an empty database to start loop
  
  data_vax <- data.frame()
  
  # Create a loop
  
  for (i in steps_starters[step]:steps_ends[step]) {
    
    unzip(zipfile = paste0("C:/Users/nd1316/OneDrive - Imperial College London/PhD/Projects/Data/DHS/Data/", folder, "/", list_dhs[i]),
          files = paste0(substr(list_dhs[i], 1, 6), "FL.SAV"), exdir = "Temp folder")
    
    x <- read_sav(paste0("Temp folder/", substr(list_dhs[i], 1, 6), "FL.SAV"))
    
    x <- as.data.frame(as.matrix(x))
    
    # Covert variables all to upper case
    
    colnames(x) <- toupper(colnames(x))
    
    # For each survey, because they span sometimes 2 years, get max
    
    x <-  x %>%
      group_by(V000) %>%
      mutate(survey_year = max(V007, na.rm = TRUE)) %>%
      ungroup()
    
    # All vax data
    
    add <- x %>%
      select(survey_year,
             any_of(c(var_basic, var_geo, var_hh, var_mat, var_demo, var_vax, var_atypical)))
    
    # All together
    
    data_vax <- merge(data_vax, add, all = TRUE)
    
  }  
  
  # All data extracted, clean environment
  
  rm(i, x, add)
  unlink("Temp folder/*")
  
  
  #### Save ####
  
  saveRDS(data_vax, file = paste0("Data/All_Raw_Vax_data_", steps[step], ".Rds"))

}