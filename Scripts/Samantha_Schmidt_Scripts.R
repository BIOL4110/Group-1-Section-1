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

##AIC --> which model best fits the data, model comparison by AIV 
## adding it as a variable like dissolved oxygen in the above

# View the statistical summary
summary(invert_model)

# Diagnostic check for model assumptions
plot(invert_model)
qqnorm(residuals(invert_model)); qqline(residuals(invert_model))

# Check of model fit with performance
check_model(invert_model)








### including latitude as a variable ###

## Adding latitude and longitude to sampling data

sitebodies <- sites |> 
  select(SITE_CODE, WATERBODY_NAME, SITE_LATITUDE, SITE_LONGITUDE)

Sites2 <- inner_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

## Removing lakes

site_rm_L <- Sites2 |> 
  filter(!grepl("lake", WATERBODY_NAME, ignore.case = TRUE))

View(site_rm_L)

# Check the structure
glimpse(site_rm_L)

# Check the number of sampling events and sites
nrow(site_rm_L)
n_distinct(site_rm_L$SITE_CODE)

# Check missing values
colSums(is.na(site_rm_L))

# Check the range of each variable
summary(site_rm_L[, c(
  "n_families",
  "pH",
  "Dissolved_Oxygen",
  "SITE_LATITUDE"
)])

# Check the distribution of family richness
hist(site_rm_L$n_families,
     main = "Distribution of Macroinvertebrate Family Richness",
     xlab = "Number of unique families")

# Number of complete observations for the main variables
sum(complete.cases(
  site_rm_L[, c(
    "n_families",
    "pH",
    "Dissolved_Oxygen",
    "SITE_LATITUDE",
    "SITE_CODE"
  )]
))
# Missing pH and dissolved oxygen together
table(
  is.na(site_rm_L$pH),
  is.na(site_rm_L$Dissolved_Oxygen)
)

# Compare latitude between complete and incomplete observations

site_rm_L <- site_rm_L |>
  mutate(
    Complete_Data = ifelse(
      !is.na(pH) & !is.na(Dissolved_Oxygen),
      "Complete",
      "Incomplete"
    )
  )

ggplot(site_rm_L,
       aes(x = SITE_LATITUDE,
           fill = Complete_Data)) +
  geom_density(alpha = 0.4) +
  theme_classic() +
  labs(
    x = "Latitude",
    y = "Density",
    fill = "Data availability",
    title = "Geographic Distribution of Complete and Incomplete Data"
  )

ggplot(site_rm_L,
       aes(x = as.Date(SAMPLING_EVENT_DATE),
           fill = Complete_Data)) +
  geom_histogram(
    position = "identity",
    alpha = 0.4,
    bins = 30
  ) +
  theme_classic() +
  labs(
    x = "Sampling Date",
    y = "Number of Sampling Events",
    fill = "Data availability"
  )

analysis_data <- site_rm_L |>
  filter(
    !is.na(pH),
    !is.na(Dissolved_Oxygen),
    !is.na(SITE_LATITUDE)
  )
nrow(analysis_data)
n_distinct(analysis_data$SITE_CODE)

##Complete dataset contains --> 2,758 sampling events with both pH and dissolved oxygen recorded --> 1,046 unique sites represented in those sampling events

site_rm_L |>
  group_by(Complete_Data) |>
  summarise(
    n = n(),
    Mean_Latitude = mean(SITE_LATITUDE, na.rm = TRUE),
    SD_Latitude = sd(SITE_LATITUDE, na.rm = TRUE),
    Mean_Year = mean(
      as.numeric(format(as.Date(SAMPLING_EVENT_DATE), "%Y")),
      na.rm = TRUE
    ),
    Min_Year = min(
      as.numeric(format(as.Date(SAMPLING_EVENT_DATE), "%Y")),
      na.rm = TRUE
    ),
    Max_Year = max(
      as.numeric(format(as.Date(SAMPLING_EVENT_DATE), "%Y")),
      na.rm = TRUE
    )
  )

summary(analysis_data[, c(
  "n_families",
  "pH",
  "Dissolved_Oxygen",
  "SITE_LATITUDE"
)])

analysis_data |>
  count(SITE_CODE) |>
  summarise(
    Number_of_Sites = n(),
    Minimum_Events = min(n),
    Median_Events = median(n),
    Maximum_Events = max(n)
  )

analysis_data <- analysis_data |>
  mutate(
    pH_c = pH - mean(pH),
    DO_c = Dissolved_Oxygen - mean(Dissolved_Oxygen),
    Latitude_c = SITE_LATITUDE - mean(SITE_LATITUDE)
  )

combine |>
  group_by(SITE_VISIT_ID) |>
  summarise(
    Unique_pH = n_distinct(PH, na.rm = TRUE),
    Unique_DO = n_distinct(DISSOLVED_OXYGEN, na.rm = TRUE)
  ) |>
  summarise(
    Visits_with_multiple_pH = sum(Unique_pH > 1),
    Visits_with_multiple_DO = sum(Unique_DO > 1)
  ) |>
  print(width = Inf)

analysis_data <- site_rm_L |>
  filter(
    !is.na(n_families),
    !is.na(pH),
    !is.na(Dissolved_Oxygen),
    !is.na(SITE_LATITUDE),
    !is.na(SITE_CODE)
  )















##fitting the models
model1 <- glmer(
  n_families ~ pH_c + DO_c + Latitude_c +
    (1 | SITE_CODE),
  family = poisson,
  data = analysis_data
)

summary(model1)

model2 <- glmer(
  n_families ~ pH_c * DO_c + Latitude_c +
    (1 | SITE_CODE),
  family = poisson,
  data = analysis_data
)

summary(model2)

##comparing models
anova(model1, model2, test = "Chisq")

##Checking for overdispersion
library(performance)
install.packages("DHARMa")
library(DHARMa)

check_overdispersion(model1)
check_overdispersion(model2)



combine |>
  group_by(SITE_VISIT_ID) |>
  summarise(
    Unique_pH = n_distinct(PH, na.rm = TRUE),
    Unique_DO = n_distinct(DISSOLVED_OXYGEN, na.rm = TRUE)
  ) |>
  summarise(
    Visits_with_multiple_pH = sum(Unique_pH > 1),
    Visits_with_multiple_DO = sum(Unique_DO > 1)
  ) |>
  print(width = Inf)


















###working with latitudes
View(sites)

##### 
# Filter sites by latitude and retain coordinates
sitebodies <- sites |> 
  filter(SITE_LATITUDE >= 46.0,
         SITE_LATITUDE <= 48.0) |> 
  select(SITE_CODE, WATERBODY_NAME, SITE_LATITUDE, SITE_LONGITUDE)

# Join only sites within the latitude range
Sites2 <- inner_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

# Exclude lakes
site_rm_LL <- Sites2 |> 
  filter(!grepl("lake", WATERBODY_NAME, ignore.case = TRUE))

# View final dataset
View(site_rm_LL)

Linvert_model <- lmer(
  n_families ~ pH * Dissolved_Oxygen + (1 | SITE_CODE),
  data = site_rm_LL
)

summary(Linvert_model)

###now the same for low latitudes (42.5–44.5)

View(sites)

# Filter sites by latitude and retain coordinates
sitebodies_low <- sites |> 
  filter(SITE_LATITUDE >= 42.5,
         SITE_LATITUDE <= 44.5) |> 
  select(SITE_CODE, WATERBODY_NAME, SITE_LATITUDE, SITE_LONGITUDE)

# Join only sites within the latitude range
Sites2_low <- inner_join(PH_O_FAM, sitebodies_low, by = "SITE_CODE")

# Exclude lakes
site_rm_low <- Sites2_low |> 
  filter(!grepl("lake", WATERBODY_NAME, ignore.case = TRUE))

# View final dataset
View(site_rm_low)

# Fit linear mixed-effects model
Linvert_model_low <- lmer(
  n_families ~ pH * Dissolved_Oxygen + (1 | SITE_CODE),
  data = site_rm_low
)

# View statistical summary
summary(Linvert_model_low)

