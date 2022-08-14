#code to produce a map of site locations

rm(list = ls())

library(plotbiomes)
library(raster)
library(maptools)
library(cowplot)
library(tidyverse)
library(ggbeeswarm)

#load in location data
sites<-read.csv("data/extracted/meta_data_form_2022_08_13.csv")


sites$lat_cal<-ifelse(is.na(sites$Lat_dec_deg),
sites$Latitude_deg+(sites$Latitude_min/60)+(sites$Latitude_sec/3600),
sites$Lat_dec_deg)
sites$lon_cal<-ifelse(is.na(sites$Lon_dec_deg),
                      sites$Longitude_deg+(sites$Longitude_min/60)+(sites$Longitude_sec/3600),
                      sites$Lon_dec_deg)

#filter data to remove duplicate coordinates
unique_sites<-sites%>%distinct(lat_cal,lon_cal,.keep_all = TRUE)%>%
                      filter(!is.na(lat_cal))%>%
                      mutate(lat_1_deg=round(lat_cal/4)*4,lon_1_deg=round(lon_cal/4)*4)%>%
                      group_by(lat_1_deg,lon_1_deg)%>%
                      summarise(no_sites=length(lat_1_deg),mean_lat=mean(lat_cal),mean_lon=mean(lon_cal))


#make global map
world_map <- map_data("world")
site_map<-ggplot(world_map, aes(x = long, y = lat, group = group)) +
  geom_polygon(fill="lightgray",colour="dark grey")+
  theme_bw()+
  geom_point(data=unique_sites,aes(x=mean_lon,y=mean_lat,size=no_sites),
             group=NA,shape=16,alpha=0.4,colour="dark blue")+
  coord_equal(ylim = c(-55,80))+
  scale_size_continuous("Number\nof sites",labels = c(1,3,6,9),breaks = c(1,3,6,9))+
  theme(axis.title = element_text(size = 16,colour="white"),
        axis.text = element_text(size = 16,colour="white"),
        axis.ticks=element_blank(),
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.margin=margin(t=-45),
        text = element_text(size = 16))
site_map
ggsave("figures/all_sites.pdf",width = 12,height = 8,units = "in",dpi=300)


#turn coordinates into spatial points dataframe
xy <-dplyr::select(sites,lon_cal,lat_cal)%>%filter(!is.na(lon_cal)&!is.na(lat_cal))

sites_filtered<-sites%>%distinct(lat_cal,lon_cal,.keep_all = TRUE)%>%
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
                    values = Ricklefs_colors)+
  #add site data
 geom_point(data = extractions, 
                  aes(x = temperature, 
                      y = precipitation), 
                  size   = 3,
                  shape  = 16,
                  colour = "dark blue",
                  alpha  = 0.4)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme_bw()+
  theme(text = element_text(size = 16)) 
biome_plot
ggsave("figures/site_biomes.pdf",width = 12,height = 8,units = "in",dpi=300)

########################
#combine the two plots##
########################

combined_plot<-plot_grid(site_map,biome_plot,axis="l",align = "v",rel_widths = c(1,0.7),labels=c("(a)","(b)"))
save_plot(combined_plot,filename = "figures/combined_map_biomes.pdf",base_width = 22,base_height = 5,dpi=300)  

############################
#plots of study length######
############################

#maximum time after disturbance
#at the moment I have removed insect pests and pathogens because they 
#have very little data (4 and 3 data points respectively)
med_maximum<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(disturbance)%>%
  summarise(med_max=median((as.numeric(Max_after_disturbance)/365),na.rm = TRUE))

sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE&(as.numeric(Max_after_disturbance)/365)<100)%>%
  ggplot(aes(x=as.numeric(Max_after_disturbance)/365))+
  geom_histogram()+
  scale_x_continuous()+
  facet_wrap(~disturbance,scales = "free")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank())+
  xlab("Maximum time after disturbance (years)")+
  ylab("Number of studies")+
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))+
  geom_vline(data=med_maximum,aes(xintercept = med_max),size=2,lty=2)


#minimum time after disturbance
#at the moment I have removed insect pests and pathogens because they 
#have very little data (4 and 3 data points respectively)

med_minimum<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(disturbance)%>%
  summarise(med_min=median((as.numeric(Min_after_disturbance)/365),na.rm = TRUE))
  
names(sites)
sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE&(as.numeric(Min_after_disturbance)/365)<100)%>%
  ggplot(aes(x=as.numeric(Min_after_disturbance)/365))+
  geom_histogram()+
  scale_x_continuous()+
  facet_wrap(~disturbance,scales = "free")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank())+
  xlab("Minimum time after disturbance (years)")+
  ylab("Number of studies")+
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))+
  geom_vline(data=med_minimum,aes(xintercept = med_min),size=1,lty=2)
ggsave("figures/min_time_hist.pdf",width = 8,height = 6,units = "in",dpi=300)


#try a different version of this figure using violin plots or similar
max_min_df<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE&(as.numeric(Max_after_disturbance)/365<100))%>%
  gather(key="max_min",value="max_min_value",Max_after_disturbance,Min_after_disturbance)


  ggplot(data=max_min_df,aes(y=as.numeric(max_min_value)/365,x=as.factor(max_min),
          fill=disturbance))+
    geom_quasirandom(aes(group=as.factor(disturbance),colour=disturbance),
                     fill=NA,groupOnX = TRUE,shape=16,dodge.width = 0.75,alpha=0.4,size=1)+
  geom_quasirandom(aes(group=as.factor(disturbance),colour=disturbance),
                   fill=NA,groupOnX = TRUE,shape=21,dodge.width = 0.75,alpha=0.5,size=1,stroke=0.4)+
  geom_boxplot(alpha=0.5,size=0.25,outlier.colour = NA)+
  scale_fill_viridis_d(option = "C")+
  scale_colour_viridis_d(option="C")+
  #scale_y_continuous(trans = "log10",breaks = c(0.1,1,5,10,25,50,75))+
  #scale_y_continuous(limits = c(0,60))+
  theme_cowplot()+
  ylab("Number of years after disturbance")+
  xlab("Measurement type")
ggsave("figures/max_min_time_box.pdf",width = 6,height = 5,units = "in",dpi=300)

###########################################
#study design##############################
###########################################

#are studies experimental or observational
summary(sites)
sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  ggplot(aes(x=exp_obs))+geom_bar(position=position_dodge())+
  facet_wrap(~disturbance,scales = "free_y")+
  theme_cowplot()+
  scale_y_continuous(expand = c(0, 0))+
  ylab("Number of sites")+
  xlab("Study type")
ggsave("figures/exp_obs_histogram.pdf",width = 10,height = 6,units = "in",dpi=300)

########################################
#2 - Study methods (BA, CI, BACI etc)###
########################################

#classify different studies as BA, CI, BACI, R-CI, R-BACI, blocked CI, blocked BACI, blocked R-CI, blocked R-BACI

summary(sites)

sites$study_design<-NA
sites$study_design<-ifelse(sites$before_after==TRUE,"BA","")
sites$study_design<-ifelse(sites$controlled==TRUE,paste(sites$study_design,"CI",sep=""),sites$study_design)
sites$study_design<-ifelse(sites$randomized==TRUE,paste("R-",sites$study_design,sep=""),sites$study_design)
sites$study_design<-ifelse(sites$blocked==TRUE,paste("blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$paired==TRUE,paste("paired",sites$study_design,sep=" "),sites$study_design)


sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(study_design,disturbance)%>%
  summarise(no_studies=length(unique(Study_ID)))%>%
  mutate(design_label=as.factor(gsub("blocked ","blocked\n",study_design)))%>%
  mutate(design_label=as.factor(gsub("paired ","paired\n",design_label)))%>%
  print(n=40)%>%
  mutate(design_label2=fct_relevel(design_label,"BA","CI","paired\nCI",
                     "blocked\nCI","R-CI","blocked\nR-CI",
                     "BACI","R-BACI","blocked\nBACI","blocked\nR-BACI"))%>%
  ggplot(aes(x=design_label2,y=no_studies))+geom_bar(stat="identity")+
  facet_wrap(~disturbance,scales ="free",ncol = 2)+
  theme_cowplot()+
  xlab("Study design")+
  ylab("Number of studies")+
  theme(axis.text=element_text(size=8))

ggsave(filename = "figures/study_methods_counts.pdf",height=25,width=25,dpi = 150,units = "cm")

#alternative version showing whether studies are experimental or not
sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(study_design,disturbance,exp_obs)%>%
  summarise(no_studies=length(unique(Study_ID)))%>%
  mutate(design_label=as.factor(gsub("blocked ","blocked\n",study_design)))%>%
  mutate(design_label=as.factor(gsub("paired ","paired\n",design_label)))%>%
  print(n=40)%>%
  mutate(design_label2=fct_relevel(design_label,"BA","CI","paired\nCI",
                                   "blocked\nCI","R-CI","blocked\nR-CI",
                                   "BACI","R-BACI","blocked\nBACI","blocked\nR-BACI"))%>%
  ggplot(aes(x=design_label2,y=no_studies,fill=exp_obs))+
  geom_bar(stat="identity",position = position_dodge(),alpha=0.5)+
  facet_wrap(~disturbance,scales ="free",ncol = 2)+
  theme_cowplot()+
  xlab("Study design")+
  ylab("Number of studies")+
  theme(axis.text=element_text(size=8))+
  scale_fill_viridis_d("Study type",option = "C")
ggsave(filename = "figures/study_methods_counts_exp_obs.pdf",height=25,width=25,dpi = 150,units = "cm")
