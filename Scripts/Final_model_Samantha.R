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

# Cleaning missing values and compute non-directional fixed deviations
model_data <- Sites_temp |>
  filter(!is.na(pH), !is.na(Dissolved_Oxygen), !is.na(n_families)) |>
  mutate(pH_dev = abs(pH - 7.25),DO_dev = abs(Dissolved_Oxygen - 7.0))

#Checking how many observations and unique sites remain
nrow(model_data)

#Fit Mixed-Effects Poisson Model (accounts for repeated visits per SITE_CODE,family as whole number and cant be negative, repects 0 floor, prevents negativ predictions, folds the data into a single stressor scale)
# Note: Use glmer() rather than lmer() because n_families is count data

richness_model <- glmer(n_families ~ pH_dev * DO_dev + (1 | SITE_CODE), family = poisson(link = "log"), data = model_data)

summary(richness_model)









## variation in macro-invertebrate family richness, CIs ##

install.packages("performance")
library(performance)

r2_nakagawa(richness_model)

# Extract 95% Wald confidence intervals
confint(richness_model,
  parm = "beta_",
  method = "Wald")

## checking raw distribution and diagnostics: 
# Check raw response variable distribution
hist(PH_O_FAM$n_families, main = "Distribution of Family Richness", xlab = "Number of Families")

# Fit lmer and check residual normality
model_lmer <- lmer(n_families ~ pH + Dissolved_Oxygen + temp + (1 | SITE_CODE), data = PH_O_FAM)
qqnorm(resid(model_lmer)); qqline(resid(model_lmer), col = "red")
shapiro.test(resid(model_lmer))

## checking over dispersion
check_overdispersion(richness_model)

# Check dispersion ratio on richness_model
pearson_resid <- residuals(richness_model, type = "pearson")
dispersion_ratio <- sum(pearson_resid^2) / df.residual(richness_model)
dispersion_ratio

## confidence intervals for general mixed effects model ##
confint(richness_model, level = 0.95)


