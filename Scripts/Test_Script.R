library(dbplyr)
library(ggplot2)
library(tidyverse)
Benthic<-read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Sampling<-read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")

Benthic2 <- data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY"))
)

Sample2 <- data.frame(select(Sampling, c("SITE_CODE", "SITE_VISIT_ID","SAMPLING_EVENT_DATE", "DISSOLVED_OXYGEN", "PH")))

combine <- merge(Sample2, Benthic2, by= "SITE_VISIT_ID")

count("FAMILY")

ggplot(n_fam_oxy) +
       geom_point(aes(n_families, Dissolved_Oxygen))
# get the number of families per visit
#plot against the dissolved oxygen for said visit
# family entries per visit

n_fam_oxy <- combine %>%
  group_by(SITE_VISIT_ID) %>%
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN))

?group


