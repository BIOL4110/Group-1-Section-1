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

#data frame with ph, dissolved oxygen and family counts
n_fam_oxy <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH))


## re-obtain data for specific regions, and get mean no ERCA, FWENVIRO, LPRCAM because no DO/pH in those sites
M_CRCA = n_fam_oxy |> 
  filter(grepl("CRCA", SITE_VISIT_ID)) |> 
  filter(!grepl("SCRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_CRCA$Site = "CRCA"

M_CVCA = n_fam_oxy |> 
  filter(grepl("CVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_CVCA$Site = "CVA"

M_CH = n_fam_oxy |> 
  filter(grepl("ConservationHalton", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_CH$Site = "CH"

M_DB = n_fam_oxy |> 
  filter(grepl("DeaconsBioconsulting", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_DB$Site = "DB"

M_ESp = n_fam_oxy |> 
  filter(grepl("EcoSpark", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_ESp$Site = "ESp"

M_ESu = n_fam_oxy |> 
  filter(grepl("EcoSuperior", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_ESu$Site = "ESu"

M_KC = n_fam_oxy |> 
  filter(grepl("KC", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_KC$Site = "KC"

M_LSRCA = n_fam_oxy |> 
  filter(grepl("LSRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_LSRCA$Site = "LSRCA"

M_MECP = n_fam_oxy |> 
  filter(grepl("MECP", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_MECP$Site = "MECP"

M_MVCA = n_fam_oxy |> 
  filter(grepl("MVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_MVCA$Site = "MVCA"

M_NBMCA = n_fam_oxy |> 
  filter(grepl("NBMCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_NBMCA$Site = "NBMCA"

M_NPCA = n_fam_oxy |> 
  filter(grepl("NPCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_NPCA$Site = "NPCA"

M_NVCA = n_fam_oxy |> 
  filter(grepl("NVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_NVCA$Site = "NVCA"

M_ORCA = n_fam_oxy |> 
  filter(grepl("ORCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_ORCA$Site = "ORCA"

M_RVCA = n_fam_oxy |> 
  filter(grepl("RVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_RVCA$Site = "RVCA"

M_SCRCA = n_fam_oxy |> 
  filter(grepl("SCRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_SCRCA$Site = "SCRCA"

M_SVCA = n_fam_oxy |> 
  filter(grepl("SVCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_SVCA$Site = "SVCA"

M_TINP = n_fam_oxy |> 
  filter(grepl("TINP", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_TINP$Site = "TINP"

M_TRCA = n_fam_oxy |> 
  filter(grepl("TRCA", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_TRCA$Site = "TRCA"

M_RR = M_TRCA = n_fam_oxy |> 
  filter(grepl("rare_rare", SITE_VISIT_ID)) |> 
  summarise(m_fam = mean(n_families, na.rm = TRUE), m_pH = mean(pH, na.rm = TRUE), m_DO = mean(Dissolved_Oxygen, na.rm = TRUE))
M_RR$Site = "rr"

M_GR = n_fam_oxy |> 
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


