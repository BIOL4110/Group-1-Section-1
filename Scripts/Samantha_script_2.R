## data aknowledging basal values / departure from the provincial refeence objective

library(dbplyr)
library(ggplot2)
library(tidyverse)

library(tidyverse)
library(lubridate)
library(lme4)

Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")

Benthic = data.frame(select(Benthic, c("SITE_CODE", "SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")

sites = data.frame(select( sites, c("SITE_CODE", "WATERBODY_NAME", "SITE_LATITUDE", "SITE_LONGITUDE")))

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding = "Latin1")

sampling = data.frame(select(sampling, c("SITE_CODE", "SITE_VISIT_ID", "SAMPLING_EVENT_DATE", "GEAR_TYPE", "COLLECTION_METHOD", "WATER_TEMP", "DISSOLVED_OXYGEN", "PH")))

## combine and reorganize data
combine <- merge( sampling, Benthic, by = "SITE_VISIT_ID")

PH_O_FAM <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise( n_families = n_distinct(FAMILY), Dissolved_Oxygen = first (DISSOLVED_OXYGEN),pH = first(PH), WATER_TEMP = first(WATER_TEMP), SITE_CODE = first(SITE_CODE.x), SAMPLING_EVENT_DATE = first(SAMPLING_EVENT_DATE), .groups = "drop")

sitebodies <- sites |> 
  select(SITE_CODE,
    WATERBODY_NAME,
    SITE_LATITUDE,
    SITE_LONGITUDE)

Sites2 <- left_join(PH_O_FAM,
  sitebodies,
  by = "SITE_CODE")

site_rm_L <- Sites2 |> 
  filter(!grepl("lake", WATERBODY_NAME, ignore.case = TRUE))

analysis_data <- site_rm_L |>
  filter(!is.na(n_families),
    !is.na(pH),
    !is.na(Dissolved_Oxygen),
    !is.na(WATER_TEMP),
    !is.na(SITE_LATITUDE),
    !is.na(SITE_CODE))

analysis_data <- analysis_data |>
  mutate(pH_low_stress = pmax(6.5 - pH, 0), pH_high_stress = pmax(pH - 8.5, 0))

analysis_data <- analysis_data |>
  mutate(
    DO_threshold_cold = case_when(
      WATER_TEMP >= 0 & WATER_TEMP < 5 ~ 8,
      WATER_TEMP >= 5 & WATER_TEMP < 10 ~ 7,
      WATER_TEMP >= 10 & WATER_TEMP < 20 ~ 6,
      WATER_TEMP >= 20 & WATER_TEMP <= 25 ~ 5,
      TRUE ~ NA_real_),
    DO_threshold_warm = case_when(
      WATER_TEMP >= 0 & WATER_TEMP < 5 ~ 7,
      WATER_TEMP >= 5 & WATER_TEMP < 10 ~ 6,
      WATER_TEMP >= 10 & WATER_TEMP < 20 ~ 5,
      WATER_TEMP >= 20 & WATER_TEMP <= 25 ~ 4,
      TRUE ~ NA_real_))

analysis_data <- analysis_data |>
  mutate(DO_stress_cold = pmax(DO_threshold_cold - Dissolved_Oxygen, 0),
  DO_stress_warm = pmax(DO_threshold_warm - Dissolved_Oxygen, 0))

## create dataset for DO scenario comparisons ##
analysis_data_DO <- analysis_data |>
  filter(!is.na(DO_stress_cold), !is.na(DO_stress_warm))






## checking new datasheet ##
nrow(analysis_data_DO)

n_distinct (analysis_data_DO$SITE_CODE)

summary(analysis_data_DO$DO_stress_cold)

summary(analysis_data_DO$DO_stress_warm)

analysis_data_DO |>
  summarise(Low_DO_cold = sum(DO_stress_cold > 0), Low_DO_warm = sum(DO_stress_warm > 0))

analysis_data_DO |>
  summarise(Low_pH = sum(pH_low_stress > 0),
    High_pH = sum(pH_high_stress > 0),
    Low_DO_cold = sum(DO_stress_cold > 0),
    Low_DO_warm = sum(DO_stress_warm > 0))


## other checks ##
nrow(analysis_data)

n_distinct(analysis_data$SITE_CODE)

summary(analysis_data$WATER_TEMP)

analysis_data |>
  summarise(
    Below_0 = sum(WATER_TEMP < 0),
    Above_25 = sum(WATER_TEMP > 25),
    Within_range = sum(WATER_TEMP >= 0 & WATER_TEMP <= 25)
  )

summary(
  select(
    analysis_data,
    pH_low_stress,
    pH_high_stress,
    DO_stress_cold,
    DO_stress_warm
  )
)

analysis_data |>
  summarise(
    Low_pH = sum(pH_low_stress > 0),
    High_pH = sum(pH_high_stress > 0),
    Low_DO_cold = sum(DO_stress_cold > 0, na.rm = TRUE),
    Low_DO_warm = sum(DO_stress_warm > 0, na.rm = TRUE)
  )

#checking distribution of stressors

analysis_data_DO |>
  summarise(Sites_low_pH = n_distinct(SITE_CODE[pH_low_stress > 0]),
    Sites_high_pH = n_distinct(SITE_CODE[pH_high_stress > 0]),
    Sites_low_DO_cold = n_distinct(SITE_CODE[DO_stress_cold > 0]),
    Sites_low_DO_warm = n_distinct(SITE_CODE[DO_stress_warm > 0])) |>
  print(width = Inf)

## examining overlap  ##
analysis_data_DO |>
  summarise(
    Both_cold = sum(
      pH_high_stress > 0 & DO_stress_cold > 0
    ),
    Both_warm = sum(
      pH_high_stress > 0 & DO_stress_warm > 0
    ),
    High_pH_only_cold = sum(
      pH_high_stress > 0 & DO_stress_cold == 0
    ),
    High_pH_only_warm = sum(
      pH_high_stress > 0 & DO_stress_warm == 0
    ),
    DO_only_cold = sum(
      pH_high_stress == 0 & DO_stress_cold > 0
    ),
    DO_only_warm = sum(
      pH_high_stress == 0 & DO_stress_warm > 0)) |>
  print(width = Inf)



### trying now with diff stressors: pH and 

library(dbplyr)
library(ggplot2)
library(tidyverse)

library(tidyverse)
library(lubridate)
library(lme4)

Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")

Benthic = data.frame(select(Benthic, c(

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")

sites = data.frame(select( sites, c(

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding = "Latin1")

sampling = data.frame(select(sampling, c(
