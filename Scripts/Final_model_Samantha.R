### Run this to be uniform ###

library(dbplyr)
library(ggplot2)
library(tidyverse)
library(lme4)
library(lmerTest)

Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Benthic = data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")
sites = data.frame(select(sites, c("SITE_CODE", "WATERBODY_NAME", "SITE_LATITUDE", "SITE_LONGITUDE")))

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
sampling = data.frame(select(sampling, c("SITE_CODE", "SITE_VISIT_ID", "SAMPLING_EVENT_DATE", "GEAR_TYPE", "COLLECTION_METHOD", "WATER_TEMP", "DISSOLVED_OXYGEN", "PH")))

combine <- merge(sampling, Benthic, by= "SITE_VISIT_ID")

#data frame with ph, dissolved oxygen and family counts
PH_O_FAM <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH), SITE_CODE = first(SITE_CODE.x), SAMPLING_EVENT_DATE = first(SAMPLING_EVENT_DATE), temp = first(WATER_TEMP))


##join data with site names
unique(PH_O_FAM$SITE_CODE)
sitebodies <- select(sites, 1:3)
Sites_temp <- left_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

#####

View(Sites_temp)



#### modeling ####
#Preventing row duplication when joining sites
#OBBN_Sites_with_Sampling_Events often repeats SITE_CODE for every visit
sitebodies <- sites |> 
  select(SITE_CODE, WATERBODY_NAME, SITE_LATITUDE) |> 
  distinct(SITE_CODE, .keep_all = TRUE)

Sites_temp <- left_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

#Cleaning missing values and compute non-directional fixed deviations
model_data <- Sites_temp |>
  filter(!is.na(pH), !is.na(Dissolved_Oxygen), !is.na(n_families)) |>
  mutate(pH_dev = abs(pH - 7.25),DO_dev = abs(Dissolved_Oxygen - 7.0))

#Checking how many observations and unique sites remain
nrow(model_data)
n_distinct(model_data$SITE_CODE)

#Fit Mixed-Effects Poisson Model (accounts for repeated visits per SITE_CODE,family as whole number and cant be negative, repects 0 floor, prevents negativ predictions, folds the data into a single stressor scale)
# Note: Use glmer() rather than lmer() because n_families is count data
richness_model <- glmer(
  n_families ~ pH_dev * DO_dev + (1 | SITE_CODE),
  family = poisson(link = "log"),
  data = model_data)

summary(richness_model)



