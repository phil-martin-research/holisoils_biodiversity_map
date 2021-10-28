##script for exploring data sent by Helen Phillip's about changes in belowground fauna in response to global change pressures

library(tidyverse)
library(cowplot)

#load data
soil_fauna<-read.csv("data/data_from_helen.csv")
head(soil_fauna)
#barplot for different drivers
ggplot(data=soil_fauna,aes(x=driver))+geom_bar()+theme_cowplot()
#barplot for different bodysizes
ggplot(data=soil_fauna,aes(x=TaxaBodysize))+geom_bar()+theme_cowplot()
#barplot for different taxonomic groups
soil_fauna%>%group_by(TaxaGroup)%>%summarise(no_studies=length(unique(NameOfPDF)),.drop=FALSE)%>%slice_max(no_studies,n=10)%>%
ggplot(aes(x=reorder(TaxaGroup, -no_studies),y=no_studies))+geom_bar(stat = "identity")+theme_cowplot()+xlab("taxonomic group")+
  ylab("number of studies")


#heatmap of number of studies for each driver and bodysize combination
soil_fauna%>%group_by(driver,TaxaBodysize)%>%dplyr::summarise(no_studies=length(unique(NameOfPDF)),.drop=FALSE)%>%
ggplot(aes(x=driver,y=TaxaBodysize,fill=no_studies))+geom_tile()+theme_cowplot()


