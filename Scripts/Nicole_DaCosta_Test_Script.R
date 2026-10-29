library(dbplyr)
library(ggplot2)
library(tidyverse)

##organizzing and pulling out specific data
Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Benthic = data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")
sites = data.frame(select(sites, c("SITE_CODE", "WATERBODY_NAME", "SITE_LATITUDE", "SITE_LONGITUDE")))

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
sampling = data.frame(select(sampling, c("SITE_CODE", "SITE_VISIT_ID", "SAMPLING_EVENT_DATE", "GEAR_TYPE", "COLLECTION_METHOD", "WATER_TEMP", "DISSOLVED_OXYGEN", "PH")))

combine <- merge(sampling, Benthic, by= "SITE_VISIT_ID")
## havent figured out how to add site names and locations to this, no unique identifier


#data frame with ph, dissolved oxygen and family counts
PH_O_FAM <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH), SITE_CODE = first(SITE_CODE.x), SAMPLING_EVENT_DATE = first(SAMPLING_EVENT_DATE))


##join data with site names
unique(PH_O_FAM$SITE_CODE)
sitebodies <- select(sites, 1:2)
Sites2 <- left_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

site_rm_L <- Sites2 |> 
  filter(!grepl("lake", WATERBODY_NAME)) |> 
  filter(!grepl("Lake", WATERBODY_NAME)) 

unique(site_rm_L$WATERBODY_NAME)

##trying to download the data



### stuff that made the presentation data 
## re-obtain data for specific regions, and get mean no ERCA, FWENVIRO, LPRCAM because no DO/pH in those sites. These are filtered by organization, not specific sites within. need to do that
M_CRCA =PH_O_FAM |> 
  filter(grepl("CRCA", SITE_VISIT_ID)) |> 
  filter(!grepl("SCRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_CRCA$Site = "CRCA"

M_CVCA =PH_O_FAM |> 
  filter(grepl("CVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_CVCA$Site = "CVA"

M_CH =PH_O_FAM |> 
  filter(grepl("ConservationHalton", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_CH$Site = "CH"

M_DB =PH_O_FAM |> 
  filter(grepl("DeaconsBioconsulting", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_DB$Site = "DB"

M_ESp =PH_O_FAM |> 
  filter(grepl("EcoSpark", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_ESp$Site = "ESp"

M_ESu =PH_O_FAM |> 
  filter(grepl("EcoSuperior", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_ESu$Site = "ESu"

M_KC =PH_O_FAM |> 
  filter(grepl("KC", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_KC$Site = "KC"

M_LSRCA =PH_O_FAM |> 
  filter(grepl("LSRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_LSRCA$Site = "LSRCA"

M_MECP =PH_O_FAM |> 
  filter(grepl("MECP", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_MECP$Site = "MECP"

M_MVCA =PH_O_FAM |> 
  filter(grepl("MVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_MVCA$Site = "MVCA"

M_NBMCA =PH_O_FAM |> 
  filter(grepl("NBMCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_NBMCA$Site = "NBMCA"

M_NPCA =PH_O_FAM |> 
  filter(grepl("NPCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_NPCA$Site = "NPCA"

M_NVCA =PH_O_FAM |> 
  filter(grepl("NVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_NVCA$Site = "NVCA"

M_ORCA =PH_O_FAM |> 
  filter(grepl("ORCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_ORCA$Site = "ORCA"

M_RVCA =PH_O_FAM |> 
  filter(grepl("RVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_RVCA$Site = "RVCA"

M_SCRCA =PH_O_FAM |> 
  filter(grepl("SCRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_SCRCA$Site = "SCRCA"

M_SVCA =PH_O_FAM |> 
  filter(grepl("SVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_SVCA$Site = "SVCA"

M_TINP =PH_O_FAM |> 
  filter(grepl("TINP", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_TINP$Site = "TINP"

M_TRCA =PH_O_FAM |> 
  filter(grepl("TRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_TRCA$Site = "TRCA"

M_RR = M_TRCA =PH_O_FAM |> 
  filter(grepl("rare_rare", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_RR$Site = "rr"

M_GR =PH_O_FAM |> 
  filter(grepl("GrandRiver", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_GR$Site = "GR"

##put in new dataframe 
mean_sites = rbind(M_CH, M_CRCA, M_CVCA, M_ESp, M_ESu, M_GR, M_KC, 
                   M_LSRCA, M_MECP, M_MVCA, M_NBMCA, M_NPCA, M_NVCA, M_ORCA,
                   M_RVCA, M_SCRCA, M_SVCA, M_TINP, M_TRCA, M_RR)

## turn it into a graph
ggplot(mean_sites, aes(x = m_fam, y = m_DO)) +
  geom_point() +
  geom_smooth(data = mean_sites, method = "lm") +
  xlab("Mean Number of Families Per Site") +
  ylab("Mean Dissolved Oxygen Per Site")

ggplot(mean_sites, aes(x = m_fam, y = m_pH)) +
  geom_point() +
  geom_smooth(data = mean_sites, method = "lm") +
  xlab("Mean Number of Families Per Site") +
  ylab("Mean pH Per Site")

ggplot(mean_sites, aes(m_pH, m_DO, colour = m_fam))+
  geom_point(size = 3)

#End of Olivias
#Testing for correlation between pH and DO
mycombine <-  combine[, c("PH", "DISSOLVED_OXYGEN")]
res <- cor(mycombine)
round(res, 2)
