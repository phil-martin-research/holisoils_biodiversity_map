#script to assess the bias of studies related to fire
rm(list = ls())

library(raster)
library(sf)
library(sp)
library(rgdal)
library(tidyverse)
library(dismo)
library(statip)



#stop problems with spherical geometry
sf::sf_use_s2(FALSE)

#load in fire duration data
dur_files<-list.files("data/spatial_data/fires/fire_duration/",full.names = TRUE)
fire_dur<-lapply(dur_files, raster)
fire_brick<-brick(fire_dur)

#get median fire duration
fire_dur_median<-calc(fire_brick,fun=median,na.rm=TRUE)

#load in data on ecoregions
ecoregions<-read_sf("data/spatial_data/ecoregions/Ecoregions2017.shp")
er_simple<-st_simplify(ecoregions)
fs_ecoregions<-er_simple%>%
  filter(str_detect(ECO_NAME,"forest|Forest|savanna"))%>%
  group_by(BIOME_NAME)%>%
  summarise()%>%
  ungroup()
fs_ecoregions

#turn into a raster?
forest_raster<-raster::rasterize(fs_ecoregions,fire_dur_median,field=1)

#intersect the fire duration data with the forest/savannah extent data
fire_dur_forest<-forest_raster*fire_dur_median
fire_forest_mask<-fire_dur_forest
raster::values(fire_forest_mask)[!is.na(raster::values(fire_forest_mask))]<-1

#sample random points in forest/savannah biomes
fire_stats<-data.frame(run=numeric(),fire_duration=numeric(),type=character(),map_type=character())
for (i in 1:100){
  #random sample from all forests
  rand_forest<-randomPoints(mask=forest_raster,196,prob=TRUE,lonlatCorrection = TRUE)
  #extract fire data from raster
  fire_dur_rand<-raster::extract(fire_dur_forest,rand_forest)
  fire_dur_rand<-ifelse(is.na(fire_dur_rand),0,fire_dur_rand)
  fire_stats_temp<-data.frame(run=i,fire_duration=fire_dur_rand,type="sample",map_type="All forests")
  #random sample in forests where fires have occurred
  rand_fire<-randomPoints(mask=fire_forest_mask,196,prob=TRUE,lonlatCorrection = TRUE)
  #extract fire data from raster
  fire_dur_rand2<-raster::extract(fire_dur_forest,rand_fire)
  fire_dur_rand2<-ifelse(is.na(fire_dur_rand2),0,fire_dur_rand2)
  fire_stats_temp2<-data.frame(run=i,fire_duration=fire_dur_rand2,type="sample",map_type="Burnt forests")
  fire_stats<-rbind(fire_stats,fire_stats_temp,fire_stats_temp2)
  print(paste(i/10,"% complete",sep=""))
}

#load in data from study sites
study_sites<-read.csv("data/extracted/sites_2022_09_28.csv")
fire_sites<-study_sites%>%
  filter(fire==TRUE)%>%
  mutate(dec_lat=ifelse(is.na(Lat_dec_deg),Latitude_deg+(Latitude_min/60)+(Latitude_sec/3600),Lat_dec_deg),
         dec_lon=ifelse(is.na(Lon_dec_deg),Longitude_deg+(Longitude_min/60)+(Longitude_sec/3600),Lon_dec_deg))%>%
  filter_at(vars(dec_lat,dec_lon),all_vars(!is.na(.)))
summary(fire_sites)
#extract fire duration for study sites
coordinates(fire_sites)<-~dec_lon+dec_lat
site_duration<-data.frame(run=1001,fire_duration=raster::extract(fire_dur_forest,fire_sites),type="Sites")
site_duration$fire_duration<-ifelse(is.na(site_duration$fire_duration),0,site_duration$fire_duration)
long_sites<-rbind(site_duration,site_duration)
long_sites$map_type<-base::rep(c("All forests","Burnt forests"),each=196)
sites_summary<-long_sites%>%
  group_by(map_type)%>%
  summarise(m_duration=mean(fire_duration))


fire_stats%>%
  group_by(run,map_type)%>%
  summarise(m_duration=mean(fire_duration))%>%
  ggplot(aes(x=map_type,y=m_duration))+geom_violin()+
  geom_point(data=sites_summary)
  
#should calculate both types of distribution and then produce violin plots for the two of them


#bias relative to all forests

ggplot(fire_stats,aes(x=fire_duration))+geom_histogram()+facet_wrap(~run)

fire_stats%>%
  group_by(run)%>%
  summarise(med_duration=mean(fire_duration))



hellinger(fire_dur_rand1,fire_dur_rand)

#hellinger distance
