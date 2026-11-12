library(dbplyr)
library(ggplot2)
library(tidyverse)
library(lme4)
library(lmerTest)

##ignore just having trouble installing the linear model package
tools::package_dependencies("Matrix", which = "LinkingTo", reverse = TRUE)[[1L]]
utils::install.packages("lme4", type = "source")
oo <- options(repos = "https://cran.r-project.org/")
utils::install.packages("Matrix")
utils::install.packages("lme4")
options(oo)


##organizzing and pulling out specific data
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

## table with DO below 6.5 mg/L
below = Sites_temp |> 
  filter(Dissolved_Oxygen < 6.5) |> 
  mutate(Deviation = 6.5 - Dissolved_Oxygen)


## doing plots 
ggplot(below, aes(x = Dissolved_Oxygen, y = n_families, col = temp)) +
  geom_point()


##old correlation stuff in the line
#================================================================================
##old correlation stuff
## attempting to run a regular pearsons correlation test
## going to graph the data to see how normal it is 
ggplot(site_rm_L, aes(pH, Dissolved_Oxygen)) +
  geom_point() +
  geom_smooth(data = site_rm_L, method = "lm")

#basic normal data correlation test
cor.test(site_rm_L$Dissolved_Oxygen, site_rm_L$pH, use = "complete.obs")

## testing number of outliers to see if I can run a different test
library(rstatix)

identify_outliers(
  data = site_rm_L,
  variable = "pH")

identify_outliers(
  data = site_rm_L,
  variable = "Dissolved_Oxygen")
## these show each variable has approx 100 outliers from the inter quartile range method so I'm gonna look at correlation methods that account for outliers

##spearman method
cor.test(site_rm_L$Dissolved_Oxygen, site_rm_L$pH, method = "spearman")
## this doesn't work because we have duplicate data/ties which we can't get rid of unless every stream has a different pH and dissolved o2 value

##kendalls tau 
cor.test(site_rm_L$Dissolved_Oxygen, site_rm_L$pH, method = "kendall", use = "complete.obs")

## trying to run mixed effect models 
## pH vs families with site as a random effect
lmer_pH <- lmer(pH ~ n_families + (1|SITE_CODE), data = site_rm_L)
summary(mixed.lmer)
