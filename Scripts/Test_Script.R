library(dplyr)
library(ggplot2)
library(tidyverse)
Benthic<-read.csv("Data/OBBN_Benthic.csv", fileEncoding = "Latin1")
Sample<-read.csv("Data/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
Site<-read.csv("Data/OBBN_Sites_with_Sampling_Events.csv", fileEncoding= "Latin1")

#simplifying invert data
Benthic2 <- data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))
#simplifying water quality data
Sample2 <- data.frame(select(Sample, c("SITE_CODE", "SITE_VISIT_ID","SAMPLING_EVENT_DATE", "DISSOLVED_OXYGEN", "PH")))

Site2<- data.frame(select(Site, c("SITE_CODE", "WATERBODY_NAME")))

#combined simplified data
combine <- merge(Sample2, Benthic2, by= "SITE_CODE")
combine2<- merge(combine, Site2, by= "SITE_CODE")

combine2 |> 
  group_by(SITE_VISIT_ID.y) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH), SITE_CODE = first(SITE_CODE.x), SAMPLING_EVENT_DATE = first(SAMPLING_EVENT_DATE))



n_fam_oxy <- combine |> 
  group_by(SITE_CODE) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH))

combine2<- subset(combine2, select= SITE_VISIT_ID.y)


install.packages("plotly")
library(plotly)

phofam<- read.csv("Data/PH_O_FAM.csv")
View(phofam)


?plot_ly

plot_ly(phofam, x =~pH, y =~Dissolved_Oxygen, z =~n_families,
        type = 'contour',
        colorscale= "Jet") 

#look at this one
plot_ly(phofam, x =~pH, y =~Dissolved_Oxygen, z =~n_families,
        type = 'histogram2dcontour',
        colorscale= 'Viridis',
        marker = list(
          cmin = 0,    
          cmax = 5
        )) |> 
  layout(
    xaxis= list(
      range = c(5.5, 9.25)
    )
  )

plot_ly(phofam, x =~pH, y =~Dissolved_Oxygen, z =~n_families,
        type = '',
        colorscale = "Jet"
) 

plot_ly(phofam, x=~pH, y=~n_families,
        type = "scatter")

plot_ly(phofam, x=~Dissolved_Oxygen, y=~n_families,
        type = "scatter")


phofam |> 
  ggplot(aes(x= pH, y= Dissolved_Oxygen, color = n_families))+
  geom_point()+
  scale_color_gradientn(
    colors = c("navy", "blue", "cyan", "yellow", "red"),
    limit= c(1,50)
  )

