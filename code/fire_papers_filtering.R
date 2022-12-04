#find studies on fire in the tropics
library(tidyverse)


studies<-read.csv("data/extracted/studies_2022_11_02.csv")
sites<-read.csv("data/extracted/sites_2022_09_28.csv")

head(sites)
head(studies)


subtopic_fire_studies<-studies%>%
  left_join(sites,by=c("Study_name"="Study_ID"))%>%
  dplyr::filter(fire==TRUE)%>%
  mutate(dec_lat=ifelse(is.na(Lat_dec_deg),Latitude_deg+(Latitude_min/60)+(Latitude_sec/3600),Lat_dec_deg),
         dec_lon=ifelse(is.na(Lon_dec_deg),Longitude_deg+(Longitude_min/60)+(Longitude_sec/3600),Lon_dec_deg))%>%
  filter_at(vars(dec_lat,dec_lon),all_vars(!is.na(.)))%>%
  filter(abs(dec_lat)<35)%>%
  distinct(Title,.keep_all = TRUE)%>%
  select(c(1:9))


topical_fire_studies<-studies%>%
  left_join(sites,by=c("Study_name"="Study_ID"))%>%
  dplyr::filter(fire==TRUE)%>%
  mutate(dec_lat=ifelse(is.na(Lat_dec_deg),Latitude_deg+(Latitude_min/60)+(Latitude_sec/3600),Lat_dec_deg),
         dec_lon=ifelse(is.na(Lon_dec_deg),Longitude_deg+(Longitude_min/60)+(Longitude_sec/3600),Lon_dec_deg))%>%
  filter_at(vars(dec_lat,dec_lon),all_vars(!is.na(.)))%>%
  filter(abs(dec_lat)<23.5)%>%
  distinct(Title,.keep_all = TRUE)%>%
  select(c(1:9))

write.csv(topical_fire_studies,"data/for_other_projects/tropical_fire_studies.csv")
write.csv(subtopic_fire_studies,"data/for_other_projects/tropical_subtropical_fire_studies.csv")
