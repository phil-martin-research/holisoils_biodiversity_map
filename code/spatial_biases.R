#script to assess the geographic biases of studies
rm(list = ls())

pacman::p_load(raster,sf,sp,rgdal,tidyverse,dismo,statip,cowplot,plotrix,plotbiomes,ggmagnify)

#stop problems with spherical geometry
sf::sf_use_s2(FALSE)


#####################################
#1 - map and biome plot##############
#####################################

#load in location data
sites<-read.csv("data/extracted/sites_2024_01_16.csv")

#convert latitude and longitude to decimal degrees
sites$lat_cal<-ifelse(is.na(sites$Lat_dec_deg),
                      sites$Latitude_deg+(sites$Latitude_min/60)+(sites$Latitude_sec/3600),
                      sites$Lat_dec_deg)
sites$lon_cal<-ifelse(is.na(sites$Lon_dec_deg),
                      sites$Longitude_deg+(sites$Longitude_min/60)+(sites$Longitude_sec/3600),
                      sites$Lon_dec_deg)

#assign disturbance type
sites$dist_type<-ifelse(sites$fire==TRUE,"Fire",
                        ifelse(sites$precip_inc==TRUE|sites$drought==TRUE,"Precipitation change",
                               ifelse(sites$windthrow==TRUE,"Windthrow",
                                      ifelse(sites$pathogen==TRUE|sites$insect_pest==TRUE,"Pest or pathogen","NA"))))

#filter data to remove duplicate coordinates
unique_sites<-sites%>%distinct(lat_cal,lon_cal,dist_type,.keep_all = TRUE)%>%
  filter(!is.na(lat_cal))%>%
  mutate(lat_1_deg=round(lat_cal/4)*4,lon_1_deg=round(lon_cal/4)*4)%>%
  group_by(lat_1_deg,lon_1_deg,dist_type)%>%
  summarise(no_sites=length(lat_1_deg),mean_lat=mean(lat_cal),mean_lon=mean(lon_cal))


#make global map
world_map <- map_data("world")
site_map<-ggplot(world_map, aes(x = long, y = lat, group = group)) +
  geom_polygon(fill="grey92",colour="grey60")+
  theme_bw()+
  geom_point(data=unique_sites,aes(size=no_sites,x=mean_lon,y=mean_lat,fill=dist_type,colour=dist_type),
             group=NA,shape=21,alpha=0.6,stroke = 0.5)+
  coord_equal(ylim = c(-80,80))+
  scale_size_continuous("Number\nof sites",labels = c(1,3,6,9,11),breaks = c(1,3,6,9,11),range = c(1,4))+
  theme(axis.title = element_text(colour="white"),
        axis.text = element_text(colour="white"),
        axis.ticks=element_blank(),
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.margin=margin(t=-30),
        text = element_text(size = 10))+
  scale_y_continuous(expand = expansion(0,5))+
  scale_x_continuous(expand = expansion(0,0))+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  guides(colour = guide_legend(override.aes = list(size=4)))+
  geom_magnify(from=c(xmin=-10,xmax=25,ymin=35,ymax=70),
               to=c(xmin=40,xmax=105,ymin=-80,ymax=-15))

site_map

#biome plot

#turn coordinates into spatial points dataframe
xy <-dplyr::select(sites,lon_cal,lat_cal)%>%filter(!is.na(lon_cal)&!is.na(lat_cal))

sites_filtered<-sites%>%
  filter(!is.na(lon_cal)&!is.na(lat_cal))

spdf <- SpatialPointsDataFrame(coords = xy, data = sites_filtered,
                               proj4string = CRS("+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0"))

# ===== Prepare raster stack
# Read temperature and precipitation as raster stack.
# Low resolution raster datasets come with 'plotbiomes' package.
path <- system.file("extdata", "temp_pp.tif", package = "plotbiomes")
temp_pp <- raster::stack(path)
names(temp_pp) <- c("temperature", "precipitation")

# ===== Extract from raster stack
# Extract temperature and precipitation values from the raster datasets
extractions <- raster::extract(temp_pp, spdf, df = TRUE)
# Adjust temperature values to normal scale because WorldClim temperature data
# has a scale factor of 10 (integer storage for saving space).
extractions$temperature <- extractions$temperature/10

#merge extractions with disturbance type
extractions$dist_type<-sites_filtered$dist_type

#create binned data on precipitation and temperature so that we can count the
#number of studies in a particular range
#1 degree and 10 mm at the moment
extractions_summary<-extractions%>%
  mutate(temperature_round=round(temperature,0),precip_round=round(precipitation,-1))%>%
  group_by(temperature_round,precip_round,dist_type)%>%
  summarise(no_sites=length(temperature_round))


#plot biome plot
biome_plot <- ggplot() +
  # add biome polygons
  geom_polygon(data = Whittaker_biomes,
               aes(x    = temp_c,
                   y    = precp_cm*10,
                   fill = biome),
               # adjust polygon borders
               colour = "gray98",
               size   = 1)+
  # fill the polygons with predefined colors
  scale_fill_manual(name   = "Whittaker biomes",
                    breaks = names(Ricklefs_colors),
                    labels = names(Ricklefs_colors),
                    values = Ricklefs_colors)
  #add site data
biome_plot_2<-biome_plot+geom_point(data = extractions_summary, 
             aes(x = temperature_round, 
                 y = precip_round,
                 colour=dist_type,
                 size=no_sites), 
             shape  = 16,
             alpha  = 0.8)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme_bw()+
  theme(text = element_text(size = 10),
        axis.text = element_text(size=10))+
  scale_y_continuous(expand = expansion(0,0))+
  scale_x_continuous(expand = expansion(0,0))+
  scale_colour_manual(values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  scale_size_continuous("Number\nof sites",labels = c(1,3,6,9,11),breaks = c(1,3,6,9,11),range = c(1,4))+
  guides(colour="none",size="none")
  
biome_plot_2

plot_grid(NULL,site_map,NULL,biome_plot_2,
          align = "hv",
          axis = "l",
          rel_heights=c(-0.2,1.6,-0.3,1),
          labels = c("(a)","(a)","","(b)"),
          nrow = 4,ncol = 1)
ggsave("figures/for_paper/map_biomes.png",width = 20,height = 20,units = "cm",dpi=300)

#####################################
#2- biases in disturbance length#####
#####################################

#load in fire duration data
dur_files<-list.files("data/spatial_data/fires/fire_duration/",full.names = TRUE)
fire_dur<-lapply(dur_files, raster)
fire_brick<-brick(fire_dur)

#get median fire duration
fire_dur_sum<-calc(fire_brick,fun=mean,na.rm=TRUE)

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
forest_raster<-raster::rasterize(fs_ecoregions,fire_dur_sum,field=1)

#intersect the fire duration data with the forest/savannah extent data
fire_dur_forest<-forest_raster*fire_dur_sum
fire_forest_mask<-fire_dur_forest
raster::values(fire_forest_mask)[!is.na(raster::values(fire_forest_mask))]<-1


#sample random points in forest/savannah biomes
fire_stats<-data.frame(run=numeric(),fire_duration=numeric(),type=character(),map_type=character())
for (i in 1:1000){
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


#calculate effect size of difference in fire duration
fire_summary<-fire_stats%>%
  filter(map_type=="Burnt forests")%>%
  group_by(run)%>%
  summarise(m_duration=mean(fire_duration))%>%
  mutate(logrr=log(mean(long_sites$fire_duration))-log(m_duration))


fire_stats%>%
  group_by(run,map_type)%>%
  summarise(m_duration=mean(fire_duration))%>%
  ggplot(aes(x=map_type,y=m_duration))+geom_violin(draw_quantiles = TRUE)+
  geom_point(data=sites_summary,size=3)+
  theme_cowplot()+
  ylab("Fire duration (days)")+
  xlab("Comparison type")
ggsave("figures/fire_biases.pdf",width = 8,height = 6,units = "in",dpi=300)
  
#should calculate both types of distribution and then produce violin plots for the two of them

study_sites%>%
  filter(fire==TRUE)%>%
  mutate(dec_lat=ifelse(is.na(Lat_dec_deg),Latitude_deg+(Latitude_min/60)+(Latitude_sec/3600),Lat_dec_deg),
         dec_lon=ifelse(is.na(Lon_dec_deg),Longitude_deg+(Longitude_min/60)+(Longitude_sec/3600),Lon_dec_deg))%>%
  filter_at(vars(dec_lat,dec_lon),all_vars(!is.na(.)))%>%
  filter(abs(dec_lat)<24)%>%
  #group_by(Study_ID)%>%
  summarise(no_site=length(Site_ID))%>%
  print(n=30)

#################################
#spei data#######################
#################################
library(ncdf4)
library(lubridate)
library(terra)

spei_raster<-brick("data/spatial_data/spei/spei06.nc",varname='spei')

#select years since 2000
length(names(spei_raster))
tail(names(spei_raster))
spei_2000<-spei_raster[[1200:1440]]

plot(spei_2000)


#intersect to only give values for forests
#intersect the fire duration data with the forest/savannah extent data
agg_forest<-aggregate(forest_raster, fact=2)
spei_forest<-agg_forest*spei_2000

#work out locations that have been un drought at least once since 2000
#drought defined as spei of <=-1

plot(spei_2000[[1]])
hist(spei_2000[[1]])

spei_add<-spei_forest[[1]]<=(-1)
for (i in 2:240){
  spei_temp<-spei_forest[[i]]<=(-1)
  spei_add<-(spei_add+spei_temp)
}

plot(spei_add)

#create mask for drought data
drought_forest_mask<-spei_add
raster::values(drought_forest_mask)[!is.na(raster::values(drought_forest_mask))]<-1
points(drought_rand)


#sample random points in forest/savannah biomes
drought_stats<-data.frame(run=numeric(),drought_duration=numeric(),type=character())
for (i in 1:1000){
  #random sample from forests where droughts have occurred
  rand_drought_forest<-randomPoints(mask=drought_forest_mask,196,prob=TRUE,lonlatCorrection = TRUE)
  #extract drought data from raster
  drought_dur_rand<-raster::extract(spei_add,rand_drought_forest)
  drought_dur_rand<-ifelse(is.na(drought_dur_rand),0,drought_dur_rand)
  drought_stats_temp<-data.frame(run=i,drought_duration=drought_dur_rand,type="sample")
  drought_stats<-rbind(drought_stats,drought_stats_temp)
  print(paste(i/10,"% complete",sep=""))
}


#calculate difference for precipitation decrease studies
precip_decrease_sites<-study_sites%>%
  filter(drought==TRUE)%>%
  mutate(dec_lat=ifelse(is.na(Lat_dec_deg),Latitude_deg+(Latitude_min/60)+(Latitude_sec/3600),Lat_dec_deg),
         dec_lon=ifelse(is.na(Lon_dec_deg),Longitude_deg+(Longitude_min/60)+(Longitude_sec/3600),Lon_dec_deg))%>%
  filter_at(vars(dec_lat,dec_lon),all_vars(!is.na(.)))
summary(precip_decrease_sites)
#extract fire duration for study sites
coordinates(precip_decrease_sites)<-~dec_lon+dec_lat
drought_site_duration<-data.frame(run=1001,drought_duration=raster::extract(spei_add,precip_decrease_sites)
                                  ,type="Sites")
drought_site_duration$drought_duration<-ifelse(is.na(drought_site_duration$drought_duration),0,drought_site_duration$drought_duration)
drought_sites_summary<-drought_site_duration%>%
  summarise(m_duration=mean(drought_duration))

#calculate effect size of difference in drought duration
drought_summary<-drought_stats%>%
  group_by(run)%>%
  summarise(m_duration=mean(drought_duration))%>%
  mutate(logrr=log(drought_sites_summary$m_duration)-log(m_duration))

#########################################################
#calculate difference for precipitation increase studies#
#########################################################

spei_add_inc<-spei_forest[[1]]>=1
for (i in 2:240){
  spei_temp<-spei_forest[[i]]>=1
  spei_add_inc<-(spei_add_inc+spei_temp)
}


#sample random points in forest/savannah biomes
precip_inc_stats<-data.frame(run=numeric(),precip_inc_duration=numeric(),type=character())
for (i in 1:1000){
  #random sample from forests where droughts have occurred
  rand_precip_forest<-randomPoints(mask=drought_forest_mask,196,prob=TRUE,lonlatCorrection = TRUE)
  #extract drought data from raster
  precip_dur_rand<-raster::extract(spei_add_inc,rand_precip_forest)
  precip_dur_rand<-ifelse(is.na(precip_dur_rand),0,precip_dur_rand)
  precip_stats_temp<-data.frame(run=i,precip_inc_duration=precip_dur_rand,type="sample")
  precip_inc_stats<-rbind(precip_inc_stats,precip_stats_temp)
  print(paste(i/10,"% complete",sep=""))
}

precip_increase_sites<-study_sites%>%
  filter(precip_inc==TRUE)%>%
  mutate(dec_lat=ifelse(is.na(Lat_dec_deg),Latitude_deg+(Latitude_min/60)+(Latitude_sec/3600),Lat_dec_deg),
         dec_lon=ifelse(is.na(Lon_dec_deg),Longitude_deg+(Longitude_min/60)+(Longitude_sec/3600),Lon_dec_deg))%>%
  filter_at(vars(dec_lat,dec_lon),all_vars(!is.na(.)))
summary(precip_increase_sites)
#extract fire duration for study sites
coordinates(precip_increase_sites)<-~dec_lon+dec_lat
precip_site_duration<-data.frame(run=1001,precip_inc_duration=raster::extract(spei_add_inc,precip_increase_sites)
                                  ,type="Sites")
precip_site_duration$precip_inc_duration<-ifelse(is.na(precip_site_duration$precip_inc_duration),0,precip_site_duration$precip_inc_duration)
precip_sites_summary<-precip_site_duration%>%
  summarise(m_duration=mean(precip_inc_duration))

#calculate effect size of difference in drought duration
precip_inc_summary<-precip_inc_stats%>%
  group_by(run)%>%
  summarise(m_duration=mean(precip_inc_duration))%>%
  mutate(logrr=log(precip_sites_summary$m_duration)-log(m_duration))
head(precip_inc_stats)



#quick graph for poster
dist_summary_comb<-rbind(fire_summary,drought_summary,precip_inc_summary)
dist_summary_comb$disturbance<-rep(c("fire","precipitation\ndecreases","precipitation\nincreases"),each=1000)

ggplot(dist_summary_comb,aes((y=exp(logrr)-1)*100,x=disturbance))+
  geom_violin(fill="#FFC055",trim = FALSE)+
  geom_hline(yintercept = 0,lty=2,size=2)+
  theme_cowplot()+
  ylab("Difference in length of disturbance \nbetween random points and study sites (%)")+
  xlab("Disturbance type")+
  theme(text=element_text(size=24),axis.text = element_text(size = 24),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0)))
ggsave(filename = "figures/for_poster/disturbance_length.png",height=19.6,width=30,dpi = 600,units = "cm")

#summary graph for presentations
ggplot(dist_summary_comb,aes((y=exp(logrr)-1)*100,x=disturbance))+
  geom_violin(fill="#0000B0",trim = FALSE,alpha=0.5)+
  geom_hline(yintercept = 0,lty=2,size=1)+
  theme_cowplot()+
  ylab("Difference in length of disturbance \nbetween random points and study sites (%)")+
  xlab("Disturbance type")+
  theme(text=element_text(size=20),axis.text = element_text(size = 20),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0)))
ggsave(filename = "figures/for_presentations/disturbance_length.png",height=18,width=25,dpi = 600,units = "cm")

#blank graph for presentations
ggplot(dist_summary_comb,aes((y=exp(logrr)-1)*100,x=disturbance))+
  geom_blank()+
  geom_hline(yintercept = 0,lty=2,size=1)+
  theme_cowplot()+
  ylab("Difference in length of disturbance \nbetween random points and study sites (%)")+
  xlab("Disturbance type")+
  theme(text=element_text(size=20),axis.text = element_text(size = 20),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0)))
ggsave(filename = "figures/for_presentations/_blank_disturbance_length.png",height=18,width=25,dpi = 600,units = "cm")


