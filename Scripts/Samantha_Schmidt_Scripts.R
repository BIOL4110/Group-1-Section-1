## Samantha Scripts

library(dbplyr)
library(ggplot2)
library(tidyverse)

##isolating relivant data and viewing it

Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Benthic = data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")
sites = data.frame(select(sites, c("SITE_CODE", "WATERBODY_NAME", "SITE_LATITUDE", "SITE_LONGITUDE")))

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
sampling = data.frame(select(sampling, c("SITE_CODE", "SITE_VISIT_ID", "SAMPLING_EVENT_DATE", "GEAR_TYPE", "COLLECTION_METHOD", "WATER_TEMP", "DISSOLVED_OXYGEN", "PH")))

combine <- merge(sampling, Benthic, by= "SITE_VISIT_ID")

PH_O_FAM <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH), SITE_CODE = first(SITE_CODE.x), SAMPLING_EVENT_DATE = first(SAMPLING_EVENT_DATE))

unique(PH_O_FAM$SITE_CODE)
sitebodies <- select(sites, 1:2)
Sites2 <- left_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

site_rm_L <- Sites2 |> 
  filter(!grepl("lake", WATERBODY_NAME)) |> 
  filter(!grepl("Lake", WATERBODY_NAME)) 

View(site_rm_L)

#statistical modeling

library("lme4")
library("lmerTest")
library(performance)

# Fit the Linear Mixed Model
# looking at the joint effects of pH and Dissolved Oxygen on family richness
# using SITE_CODE as a random effect to control for repeated site visits
invert_model <- lmer(n_families ~ pH * Dissolved_Oxygen + (1 | SITE_CODE), 
                     data = site_rm_L)

# View the statistical summary
summary(invert_model)

# Diagnostic check for model assumptions
plot(invert_model)
qqnorm(residuals(invert_model)); qqline(residuals(invert_model))

# Check of model fit with performance
check_model(invert_model)
