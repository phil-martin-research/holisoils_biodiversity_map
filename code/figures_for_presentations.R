#code to produce a map of site locations

rm(list = ls())

library(plotbiomes)
library(raster)
library(maptools)
library(cowplot)
library(tidyverse)
library(ggbeeswarm)

#load in location data
sites<-read.csv("data/extracted/sites_2023_04_28.csv")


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
  scale_size_continuous("Number\nof sites",labels = c(1,3,6,9),breaks = c(1,3,6,9),range = c(2,5))+
  theme(axis.title = element_text(colour="white"),
        axis.text = element_text(colour="white"),
        axis.ticks=element_blank(),
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.margin=margin(t=-45),
        text = element_text(size = 20))
site_map
ggsave("figures/for_presentations//all_sites.png",width = 12,height = 8,units = "in",dpi=300)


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


#plot biome plot
biome_plot <- ggplot() +
  # add biome polygons
  geom_polygon(data = Whittaker_biomes,
               aes(x    = temp_c,
                   y    = precp_cm*10,
                   fill = biome),
               # adjust polygon borders
               colour = "gray98",
               linewidth   = 1)+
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
ggsave("figures/for_presentations/site_biomes.png",width = 12,height = 8,units = "in",dpi=300)


########################
#combine the two plots##
########################

combined_plot<-plot_grid(site_map,biome_plot,axis="l",align = "v",rel_widths = c(1,0.7),labels=c("(a)","(b)"))
save_plot(combined_plot,filename = "figures/combined_map_biomes.pdf",base_width = 22,base_height = 5,dpi=300)  

##################################################
#new plot facetted by disturbance#################
##################################################

extractions_all<-data.frame()
disturb<-c("fire","drought","precip_inc","windthrow","insect_pest","pathogen")
i<-1
for (i in 1:length(disturb)){
  
  #filter data to remove duplicate coordinates
  unique_sites_facet<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
    filter(value==TRUE,disturbance==disturb[i])%>%
    distinct(lat_cal,lon_cal,disturbance,.keep_all = TRUE)%>%
    filter(!is.na(lat_cal))%>%
    mutate(lat_1_deg=round(lat_cal/4)*4,lon_1_deg=round(lon_cal/4)*4)%>%
    group_by(lat_1_deg,lon_1_deg,disturbance)%>%
    summarise(no_sites=length(lat_1_deg),mean_lat=mean(lat_cal),mean_lon=mean(lon_cal))
  
  world_map <- map_data("world")
  site_map<-ggplot(world_map, aes(x = long, y = lat, group = group)) +
    geom_polygon(fill="lightgray",colour="dark grey")+
    theme_bw()+
    geom_point(data=unique_sites_facet,aes(x=mean_lon,y=mean_lat,size=no_sites),
               group=NA,shape=16,alpha=0.4,colour="dark blue")+
    coord_equal(ylim = c(-55,80))+
    scale_size_continuous("Number\nof sites",labels = c(1,3,6,9),breaks = c(1,3,6,9),range = c(2,5))+
    theme(axis.title = element_text(colour="white"),
          axis.text = element_text(colour="white"),
          axis.ticks=element_blank(),
          panel.grid.major = element_blank(), 
          panel.grid.minor = element_blank(),
          legend.position = "bottom",
          legend.margin=margin(t=-45),
          text = element_text(size = 16))+
    facet_wrap(~disturbance,ncol = 1)
  site_map  
  
  
  #turn coordinates into spatial points dataframe
  xy <-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
    filter(value==TRUE,disturbance==disturb[i])%>%
    dplyr::select(lon_cal,lat_cal)%>%filter(!is.na(lon_cal)&!is.na(lat_cal))
  
  sites_filtered<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
    filter(value==TRUE,disturbance==disturb[i])%>%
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
  extractions$disturbance<-disturb[i]
  extractions_all<-rbind(extractions_all,extractions)
}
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
  geom_point(data = extractions_all, 
             aes(x = temperature, 
                 y = precipitation), 
             size   = 3,
             shape  = 16,
             colour = "dark blue",
             alpha  = 0.4)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme_bw()+
  theme(text = element_text(size = 16))+
  facet_wrap(~disturbance,ncol = 1)
biome_plot

#combine new plots
combined_plot<-plot_grid(site_map,biome_plot,axis="l",align = "vh",rel_widths = c(1,0.7),
                         rel_heights = c(1,0.9),labels=c("(a)","(b)"))
save_plot(combined_plot,filename = "figures/combined_map_biomes_disturbance.pdf",base_width = 22,base_height = 30,dpi=300)  


############################
#plots of study length######
############################

#maximum time after disturbance
#at the moment I have removed insect pests and pathogens because they 
#have very little data (4 and 3 data points respectively)
med_maximum<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE)%>%
  summarise(med_max=median((as.numeric(Max_after_disturbance)/365),na.rm = TRUE))

sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow)%>%
  dplyr::filter(value==TRUE&(as.numeric(Max_after_disturbance)/365)<100)%>%
  ggplot(aes(x=as.numeric(Max_after_disturbance)/365))+
  geom_histogram(fill="#0000B0",alpha=0.5)+
  scale_x_continuous()+
  theme_cowplot()+
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        text = element_text(size = 20),
        axis.text = element_text(size = 20))+
  xlab("Maximum time after disturbance (years)")+
  ylab("Number of studies")+
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))+
  geom_vline(xintercept = 3.16,lty=2,size=1)
ggsave("figures/for_presentations/max_time_hist.png",width = 10,height = 7,units = "in",dpi=300)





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
ggsave("figures/for_presentations/exp_obs_histogram.png",width = 10,height = 6,units = "in",dpi=300)

########################################
#2 - Study methods (BA, CI, BACI etc)###
########################################

#classify different studies as BA, CI, BACI, R-CI, R-BACI, blocked CI, blocked BACI, blocked R-CI, blocked R-BACI

sites$study_design<-NA
sites$study_design<-ifelse(sites$before_after==TRUE,"BA","")
sites$study_design<-ifelse(sites$controlled==TRUE,paste(sites$study_design,"CI",sep=""),sites$study_design)
sites$study_design<-ifelse(sites$randomized==TRUE,paste("R-",sites$study_design,sep=""),sites$study_design)
sites$study_design<-ifelse(sites$blocked==TRUE,paste("blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$paired==TRUE,paste("paired",sites$study_design,sep=" "),sites$study_design)


sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(study_design)%>%
  summarise(no_studies=length(unique(Study_ID)))%>%
  mutate(design_label=as.factor(gsub("blocked ","blocked\n",study_design)))%>%
  mutate(design_label=as.factor(gsub("paired ","paired\n",design_label)))%>%
  print(n=40)%>%
  mutate(design_label2=fct_relevel(design_label,"BA","CI","paired\nCI",
                                   "blocked\nCI","R-CI","blocked\nR-CI",
                                   "BACI","R-BACI","blocked\nBACI","blocked\nR-BACI"))%>%
  ggplot(aes(x=design_label2,y=no_studies))+
  geom_bar(stat="identity")+
  theme_cowplot()+
  xlab("Study design")+
  ylab("Number of studies")+
  theme(axis.text=element_text(size=8))

ggsave(filename = "figures/for_presentations/study_methods_counts.png",height=25,width=25,dpi = 150,units = "cm")

#alternative version showing whether studies are experimental or not
sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(study_design,exp_obs)%>%
  summarise(no_studies=length(unique(Study_ID)))%>%
  mutate(design_label=as.factor(gsub("blocked ","blocked\n",study_design)))%>%
  mutate(design_label=as.factor(gsub("paired ","paired\n",design_label)))%>%
  print(n=40)%>%
  mutate(design_label2=fct_relevel(design_label,"BA","CI","paired\nCI",
                                   "blocked\nCI","R-CI","blocked\nR-CI",
                                   "BACI","R-BACI","blocked\nBACI","blocked\nR-BACI"))%>%
  ggplot(aes(x=design_label2,y=no_studies,fill=exp_obs))+
  geom_bar(stat="identity",position = position_dodge(),alpha=0.5)+
  theme_cowplot()+
  xlab("Study design")+
  ylab("Number of studies")+
  theme(axis.text=element_text(size=12),
        text=element_text(size=20))+
  scale_fill_viridis_d("Study type",option = "C")
ggsave(filename = "figures/for_presentations/study_methods_counts_exp_obs.png",height=6,width=10,dpi = 300,units = "in")

#alternative version showing whether studies are experimental or not
sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(study_design,exp_obs)%>%
  summarise(no_studies=length(unique(Study_ID)))%>%
  mutate(design_label=as.factor(gsub("blocked ","blocked\n",study_design)))%>%
  mutate(design_label=as.factor(gsub("paired ","paired\n",design_label)))%>%
  print(n=40)%>%
  mutate(design_label2=fct_relevel(design_label,"BA","CI","paired\nCI",
                                   "blocked\nCI","R-CI","blocked\nR-CI",
                                   "BACI","R-BACI","blocked\nBACI","blocked\nR-BACI"))%>%
  ggplot(aes(x=design_label2,y=no_studies,fill=exp_obs))+
  geom_bar(stat="identity",position = position_dodge(),alpha=0.5,fill="white")+
  theme_cowplot()+
  xlab("Study design")+
  ylab("Number of studies")+
  theme(axis.text=element_text(size=12),
        text=element_text(size=20))+
  scale_fill_viridis_d("Study type",option = "C")
ggsave(filename = "figures/for_presentations/blank_study_methods_counts_exp_obs.png",height=6,width=10,dpi = 300,units = "in")


#alternative heatmap version


sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  group_by(study_design,disturbance,exp_obs)%>%
  summarise(no_studies=length(unique(Study_ID)))%>%
  ungroup %>%
  print(n=40)%>%
  complete(study_design, disturbance,exp_obs,fill = list(no_studies = 0))%>%
  mutate(design_label=as.factor(gsub("blocked ","blocked\n",study_design)))%>%
  mutate(design_label2=fct_relevel(design_label,"BA","CI",
                                   "blocked\nCI","R-CI","blocked\nR-CI",
                                   "BACI","R-BACI","blocked\nBACI","blocked\nR-BACI"))%>%
  mutate(disturbance_type=fct_recode(disturbance,"Fire"="fire",
                                     "Precipitation\ndecreases"="drought",
                                     "Precipitation\nincreases"="precip_inc",
                                     "Windthrow"="windthrow",
                                     "Insect\npests"="insect_pest",
                                     "Pathogens"="pathogen"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Precipitation\ndecreases","Precipitation\nincreases",
                                      "Windthrow","Insect\npests","Pathogens"))%>%
  ggplot(aes(y=design_label2,x=disturbance_type,fill=no_studies))+
  geom_tile(colour="black")+
  facet_wrap(~exp_obs,ncol = 2)+
  theme_cowplot()+
  ylab("Study design")+
  xlab("Disturbance type")+
  theme(axis.text=element_text(size=8))+
  scale_fill_continuous("No. of studies",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))
  ggsave(filename = "figures/for_presentations/methods_heatmap.pdf",height=20,width=35,dpi = 300,units = "cm")


##############
#sample depth#
##############

#load in data
fact_table<-read.csv("data/extracted/fact_table_2022_08_08.csv")
#fix the sample area so that it is a number
fact_table$sample_area<-as.numeric(fact_table$sample_area)

fact_table%>%distinct(Site_name,sampling_depth,disturbance_type)%>%#give unique values
  mutate(med_depth=median(sampling_depth,na.rm = TRUE))%>%#calculate median depth
  ggplot(aes(x=sampling_depth))+#plot this as a histogram
  geom_histogram(fill="#0000B0",alpha=0.5)+
  theme_cowplot()+
  scale_y_continuous(expand = c(0, 0))+
  scale_x_continuous(expand = c(0, 0))+
  xlab("Sampling depth (cm)")+
  ylab("Number of sites")+
  geom_vline(aes(xintercept=med_depth),size=1,lty=2)+
  theme(axis.text=element_text(size=20),
        text=element_text(size=20))
ggsave(filename = "figures/for_presentations/depth_histogram.png",height=7,width=10,dpi = 300,units = "in")

#############
#sample area#
#############

fact_table%>%mutate(sample_area=as.numeric(sample_area))%>%
  distinct(Site_name,sample_area,disturbance_type)%>%
  mutate(med_area=median(sample_area,na.rm = TRUE))

sqrt(63.32)/3.14

fact_table%>%mutate(sample_area=as.numeric(sample_area))%>%
  distinct(Site_name,sample_area,disturbance_type)%>%#give unique values
  filter(sample_area<12000)%>%
  mutate(med_area=median(sample_area,na.rm = TRUE))%>%#calculate median depth
  ggplot(aes(x=sample_area))+#plot this as a histogram
  geom_histogram(binwidth = 20)+
  theme_cowplot()+
  scale_y_continuous(expand = c(0, 0),limits=c(0,20))+
  #scale_x_continuous(expand = c(0, 0),limits = c(0,12000),trans = "sqrt",
  # labels = c(1,10,100,1000,10000),breaks=c(1,10,100,1000,10000))+
  xlab("Sampling area (cm2)")+
  ylab("Number of sites")+
  scale_x_continuous(limits=c(0,2600))+
  geom_vline(aes(xintercept=med_area),size=1,lty=2)+
  theme(axis.text=element_text(size=20),
        text=element_text(size=20))
ggsave(filename = "figures/for_presentations/area_histogram.png",height=20,width=28,dpi = 300,units = "cm")

##############################
#knowledge gaps and clusters##
##############################

taxa<-read.csv("data/extracted/taxa_2022_12_01.csv")


#blank taxonomic heatmap
fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipitation\nincreases"="precipication increases","pests and\npathogens"="pathogens",
                                     "pests and\npathogens"="insect pests"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipitation\nincreases",
                                      "windthrow","pests and\npathogens","multiple\ndisturbances"))%>%
  left_join(taxa,by = "Highest_taxonomic_resolution")%>%
  filter(Functional_group_size!="?"&
           !is.na(Functional_group_size))%>%
  group_by(Functional_group_size,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  mutate(Functional_group_size=fct_relevel(Functional_group_size,"megafauna"))%>%
  complete(Functional_group_size, disturbance_type, fill = list(heat_count = 0))%>%
  ggplot(aes(x=disturbance_type,y=reorder(Functional_group_size ,desc(Functional_group_size)),
             fill=heat_count))+
  geom_tile(colour = "black",fill="white")+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=16),axis.text = element_text(size = 16))+
  ylab("Faunal size class")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  xlab("Disturbance type")
ggsave(filename = "figures/for_presentations/blank_size_disturbance_heatmap.png",height=15,width=27,dpi = 300,units = "cm")

names(fact_table)
#taxonomic heatmap
fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipitation\nincreases"="precipication increases","pests and\npathogens"="pathogens",
                                     "pests and\npathogens"="insect pests"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipitation\nincreases",
                                      "windthrow","pests and\npathogens","multiple\ndisturbances"))%>%
  left_join(taxa,by = "Highest_taxonomic_resolution")%>%
  filter(Functional_group_size!="?"&
           !is.na(Functional_group_size))%>%
  group_by(Functional_group_size,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  mutate(Functional_group_size=fct_relevel(Functional_group_size,"megafauna"))%>%
  complete(Functional_group_size, disturbance_type, fill = list(heat_count = 0))%>%
  ggplot(aes(x=disturbance_type,y=reorder(Functional_group_size ,desc(Functional_group_size)),
             fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=16),axis.text = element_text(size = 16))+
  ylab("Faunal size class")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  xlab("Disturbance type")+
  theme(legend.key.height = unit(1,"cm"))
ggsave(filename = "figures/for_presentations/size_disturbance_heatmap.png",height=15,width=30,dpi = 300,units = "cm")


#detailed taxonomic heatmap
names(fact_table)

fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipitation\nincreases"="precipication increases","pests and\npathogens"="pathogens",
                                     "pests and\npathogens"="insect pests"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipitation\nincreases",
                                      "windthrow","pests and\npathogens","multiple\ndisturbances"))%>%
  left_join(taxa,by = "Highest_taxonomic_resolution")%>%
  filter(!is.na(taxon_to_use))%>%
  group_by(taxon_to_use,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(taxon_to_use, disturbance_type, fill = list(heat_count = 0))%>%
  ggplot(aes(x=disturbance_type,y=reorder(taxon_to_use ,desc(taxon_to_use)),
             fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=12),axis.text = element_text(size = 12))+
  ylab("Faunal taxonomic group")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  xlab("Disturbance type")+
  theme(legend.key.height = unit(1,"cm"))
ggsave(filename = "figures/for_presentations/taxa_disturbance_heatmap.png",height=20,width=25,dpi = 300,units = "cm")


#outcome vs disturbance heatmap
table_check<-fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipitation\nincreases"="precipication increases","pests and\npathogens"="pathogens",
                                     "pests and\npathogens"="insect pests"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipitation\nincreases",
                                      "windthrow","pests and\npathogens","multiple\ndisturbances"))%>%
  group_by(disturbance_type,outcome,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(outcome, disturbance_type, fill = list(heat_count = 0))
  ggplot(data=table_check,aes(x=disturbance_type,y=reorder(outcome,desc(outcome)),
                              fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=12),axis.text = element_text(size = 12))+
  ylab("Outcome")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  xlab("Disturbance type")+
  theme(axis.text=element_text(size=16),
        text=element_text(size=16))+
  theme(legend.key.height = unit(1,"cm"))
ggsave(filename = "figures/for_presentations/outcome_disturbance_heatmap.png",height=17,width=30,dpi = 300,units = "cm")



