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


## variation in macroinvertebrate family richness, CIs ##

install.packages("performance")
library(performance)

r2_nakagawa(richness_model)

# Extract 95% Wald confidence intervals
confint(richness_model,
  parm = "beta_",
  method = "Wald")

