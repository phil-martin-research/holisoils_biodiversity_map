#script for formatting data ready for analysis etc

pacman::p_load(tidyverse)

#load data
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")  
taxa<-read.csv("data/extracted/taxa_2024_01_16.csv")

#format data for heatmap of disturbance vs size class
#size class heatmap

# Define breaks as variables
breaks <- c(-1, 0, 5, 10, 25, 50, max(heat_count, na.rm = TRUE))

size_count<-fact_table%>%
  select(disturbance_type,Highest_taxonomic_resolution,Site_name)%>%
  mutate(disturbance_type=fct_recode(
    disturbance_type,
    "Multiple\ndisturbances"="insect pests and fire",
    "Multiple\ndisturbances"="insect pests and windthrow",
    "Multiple\ndisturbances"="insect pests and drought",
    "Precipitation\nchange"="drought",
    "Precipitation\nchange"="precipication increases",
    "Pests & pathogens"="insect pests",
    "Pests & pathogens"="pathogens",
    "Fire"="fire",
    "Windthrow"="windthrow"))%>%
  dplyr::left_join(taxa,by = join_by(Highest_taxonomic_resolution==highest_taxonomic_resolution))%>%
  filter(Functional_group_size!="?"&
           !is.na(Functional_group_size))%>%
  group_by(Functional_group_size,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(Functional_group_size, disturbance_type, fill = list(heat_count = 0))%>%
  mutate(countfactor=cut(heat_count,breaks=c(-1,0,5,10,25,50,max(heat_count,na.rm=TRUE)),
                         labels=c("0","1-5","6-10","11-25","26-50","50-165")))%>%
  mutate(countfactor=factor(as.character(countfactor), levels=rev(levels(countfactor))))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Precipitation\nchange",
                                      "Windthrow","Pests & pathogens","Multiple\ndisturbances"))

?fct_relevel
