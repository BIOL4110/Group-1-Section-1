library(dplyr)
library(ggplot2)
library(tidyverse)
Benthic<-read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Sample<-read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
Site<-read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding= "Latin1")

Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Benthic = data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")
sites = data.frame(select(sites, c("SITE_CODE", "WATERBODY_NAME", "SITE_LATITUDE", "SITE_LONGITUDE")))

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
sampling = data.frame(select(sampling, c("SITE_CODE", "SITE_VISIT_ID", "SAMPLING_EVENT_DATE", "GEAR_TYPE", "COLLECTION_METHOD", "WATER_TEMP", "DISSOLVED_OXYGEN", "PH")))

combine <- merge(sampling, Benthic, by= "SITE_VISIT_ID")


install.packages("plotly")
library(plotly)

PH_O_FAM<- read.csv("PH_O_FAM.csv")
View(phofam)

unique(PH_O_FAM$SITE_CODE)
sitebodies <- select(sites, 1:3)
Sites_temp <- left_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

#####

View(Sites_temp)

# Cleaning missing values and compute non-directional fixed deviations
model_data <- Sites_temp |>
  filter(!is.na(pH), !is.na(Dissolved_Oxygen), !is.na(n_families)) |>
  mutate(pH_dev = abs(pH - 7.25),DO_dev = abs(Dissolved_Oxygen - 7.0))


pal<- c("#FF0000", "#FF1F00", "#FF3D00", "#FF5C00", "#FF7A00", "#FF9900", "#FFB800", "#FFD600", "#FFF500", "#EBFF00", "#CCFF00", "#ADFF00", "#8FFF00", "#70FF00", "#52FF00", "#33FF00", "#14FF00", "#00FF0A", "#00FF29", "#00FF47", "#00FF66", "#00FF85", "#00FFA3", "#00FFC2", "#00FFE0", "#00FFFF", "#00E0FF", "#00C2FF", "#00A3FF", "#0085FF", "#0066FF", "#0047FF", "#0029FF", "#000AFF", "#1400FF", "#3300FF", "#5200FF", "#7000FF", "#8F00FF", "#AD00FF", "#CC00FF", "#EB00FF", "#FF00F5", "#FF00D6", "#FF00B8", "#FF0099", "#FF007A", "#FF005C", "#FF003D", "#FF001F")

#look at this one
plot_ly(model_data,
        x = ~pH,
        y = ~Dissolved_Oxygen,
        z = ~n_families,
        type = "histogram2dcontour",
        colorscale = 'set',
        contours = list(
          start = min(model_data$n_families),
          end = max(model_data$n_families),
          size = 1.5,
          zmin= 1,
          zmax = 49
        ),
        yaxis= list(title = 'Dissolved Oxygen mg/L'),
        xaxis = list(title ='pH')
)


