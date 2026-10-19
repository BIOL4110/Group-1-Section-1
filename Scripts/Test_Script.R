library(dbplyr)
library(ggplot2)
library(tidyverse)
Benthic<-read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Sampling<-read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
#simplifying invert data
Benthic2 <- data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))
#simplifying water quality data
Sample2 <- data.frame(select(Sampling, c("SITE_CODE", "SITE_VISIT_ID","SAMPLING_EVENT_DATE", "DISSOLVED_OXYGEN", "PH")))
#combined simplified data
combine <- merge(Sample2, Benthic2, by= "SITE_VISIT_ID")

#Dissolved oxygen vs families
ggplot(n_fam_oxy) +
       geom_point(aes( Dissolved_Oxygen, n_families))
# get the number of families per visit
#plot against the dissolved oxygen for said visit
# family entries per visit

#data frame with ph, dissolved oxygen and family counts
n_fam_oxy <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH))

#ph vs families
ggplot(n_fam_oxy) +
  geom_point(aes(pH, n_families))

#pH & Dissolved oxygen vs families
ggplot(n_fam_oxy, aes(pH, Dissolved_Oxygen, size = n_families))+
  geom_point(alpha=0.5)

