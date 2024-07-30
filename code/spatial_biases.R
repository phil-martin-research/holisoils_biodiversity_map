#script to assess the geographic biases of studies
rm(list = ls())

pacman::p_load(raster,sf,sp,rgdal,tidyverse,dismo,statip,cowplot,plotrix,plotbiomes,ggmagnify,rnaturalearth)

#stop problems with spherical geometry
sf::sf_use_s2(FALSE)

#colour palette for figures
#"#ff615d","#72aedf",#f1e137",#a07aff"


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
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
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
               size   = 1,
               colour="black",
               linewidth=0.2)+
  # fill the polygons with predefined colors
  scale_fill_manual(name   = "Whittaker biomes",
                    breaks = names(Ricklefs_colors),
                    labels = names(Ricklefs_colors),
                    values = Ricklefs_colors)
  #add site data
biome_plot_2<-biome_plot+geom_point(data = extractions_summary%>%
                                      arrange(-no_sites), 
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
  scale_colour_manual(values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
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

##############################################################
#2 - test to combine sites and raster data for disturbances###
##############################################################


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

#filter to only include studies of fire
unique_no_pest<-unique_sites%>%filter(!dist_type=="Pest or pathogen")


#import data on fire distributions
fire_distribution<-raster("data/spatial_data/fires/fires_forest_biomes.tif")

#convert this to a dataframe
fire_spdf<-as(fire_distribution,"SpatialPixelsDataFrame")
fire_df<-as.data.frame(fire_spdf)
fire_df$dist_present<-ifelse(fire_df$fires_forest_biomes>0.05,1,NA)
#filter data so that there's only data where fires occurred
fire_df_filter<-fire_df%>%filter(dist_present==1)
fire_df_filter$dist_type<-"Fire"
#remove first column
fire_df_filter2<-subset(fire_df_filter,select=-fires_forest_biomes)

#import data on wind damage
wind_distribution<-raster("data/spatial_data/wind/wind_damage_forest_biomes.tif")
#convert this to a dataframe
wind_spdf<-as(wind_distribution,"SpatialPixelsDataFrame")
wind_df<-as.data.frame(wind_spdf)
wind_df$dist_present<-wind_df$wind_damage_forest_biomes
#filter data so that there's only data where fires occurred
wind_df_filter<-wind_df%>%filter(dist_present==1)
wind_df_filter$dist_type<-"Windthrow"
#remove first column
wind_df_filter2<-subset(wind_df_filter,select=-wind_damage_forest_biomes)

#import data on precipitation change
precip_distribution<-raster("data/spatial_data/spei/precipitation_change_forest_biomes.tif")
#convert this to a dataframe
precip_spdf<-as(precip_distribution,"SpatialPixelsDataFrame")
precip_df<-as.data.frame(precip_spdf)
precip_df$dist_present<-precip_df$precipitation_change_forest_biomes
#filter so there's only data where extreme precipitation occurred
precip_df_filter<-precip_df%>%filter(dist_present==1)
precip_df_filter$dist_type<-"Precipitation change"
#remove first column
precip_df_filter2<-subset(precip_df_filter,select=-precipitation_change_forest_biomes)

#stick all the raster data togther
dist_combined<-rbind(fire_df_filter2,wind_df_filter2,precip_df_filter2)


coast <- ne_coastline(scale = "small", returnclass = "sf")

world_map <- map_data("world",fill=FALSE,plot=TRUE,interior=FALSE)

ggplot(dist_combined,aes(x=x,y=y,fill=dist_present))+
  geom_raster()+
  facet_wrap(~dist_type)+
  geom_polygon(data=world_map, aes(x = long, y = lat, group = group),fill=NA,colour="grey60")+
  geom_point(data=unique_no_pest,aes(size=no_sites,x=mean_lon,y=mean_lat),
             group=NA,shape=16,alpha=0.6,stroke = 0.5,colour="red",inherit.aes = FALSE)+
  theme_bw()+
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
  geom_magnify(from=c(xmin=-10,xmax=25,ymin=35,ymax=70),
               to=c(xmin=40,xmax=105,ymin=-80,ymax=-15))


#using sf
ggplot(dist_combined,aes(x=x,y=y,fill=dist_present))+
  geom_raster(fill="grey60")+
  facet_wrap(~dist_type)+
  geom_sf(data=coast,fill=NA,colour="grey60",inherit.aes = FALSE)+
  geom_point(data=unique_no_pest,aes(size=no_sites,x=mean_lon,y=mean_lat),
             group=NA,shape=16,alpha=0.6,stroke = 0.5,colour="red",inherit.aes = FALSE)+
  theme_bw()+
  coord_sf(ylim = c(-80,80))+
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
  scale_x_continuous(expand = expansion(0,0))

?scale_fill_manual

  
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  guides(colour = guide_legend(override.aes = list(size=4)))+
  geom_magnify(from=c(xmin=-10,xmax=25,ymin=35,ymax=70),
               to=c(xmin=40,xmax=105,ymin=-80,ymax=-15))

site_map