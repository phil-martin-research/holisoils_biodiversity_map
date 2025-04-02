#script to assess the geographic biases of studies
rm(list = ls())

pacman::p_load(raster,sf,sp,rgdal,tidyverse,dismo,statip,cowplot,plotrix,plotbiomes,ggmagnify,rnaturalearth,nflplotR,ggnewscale,patchwork)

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


site_biome_plots<-plot_grid(NULL,site_map,NULL,biome_plot_2,
          align = "hv",
          axis = "l",
          rel_heights=c(-0.2,1.6,-0.3,1),
          labels = c("(a)","(a)","","(b)"),
          nrow = 4,ncol = 1)

ggpreview(site_biome_plots,width = 20,height = 20,units = "cm",dpi=300)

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
fire_distribution<-raster("data/spatial_data/fires/combined_mosaic_fire_data.tif")

#convert this to a dataframe
fire_spdf<-as(fire_distribution,"SpatialPixelsDataFrame")
fire_df<-as.data.frame(fire_spdf)
fire_df$dist_present<-ifelse(fire_df$AFR_fire_forest_loss_2001.23_annual_01_01==1,1,NA)
#filter data so that there's only data where fires occurred
fire_df_filter<-fire_df%>%filter(dist_present==1)
fire_df_filter$dist_type<-"Fire"
#remove first column
fire_df_filter2<-subset(fire_df_filter,select=-AFR_fire_forest_loss_2001.23_annual_01_01)

#import data on wind damage
wind_distribution<-raster("data/spatial_data/wind/wind_damage_forest_cover.tif")
#convert this to a dataframe
wind_spdf<-as(wind_distribution,"SpatialPixelsDataFrame")
wind_df<-as.data.frame(wind_spdf)
wind_df$dist_present<-wind_df$wind_damage_forest_cover
#filter data so that there's only data where fires occurred
wind_df_filter<-wind_df%>%filter(dist_present==1)
wind_df_filter$dist_type<-"Windthrow"
#remove first column
wind_df_filter2<-subset(wind_df_filter,select=-wind_damage_forest_cover)

#import data on precipitation change
precip_distribution<-raster("data/spatial_data/spei/precipitation_change_forest.tif")
#convert this to a dataframe
precip_spdf<-as(precip_distribution,"SpatialPixelsDataFrame")
precip_df<-as.data.frame(precip_spdf)
precip_df$dist_present<-precip_df$precipitation_change_forest
#filter so there's only data where extreme precipitation occurred
precip_df_filter<-precip_df%>%filter(dist_present==1)
precip_df_filter$dist_type<-"Precipitation change"
#remove first column
precip_df_filter2<-subset(precip_df_filter,select=-precipitation_change_forest)

#import data on insect damage
insect_distribution<-raster("data/spatial_data/insect_damage/insect_damage_forests_global.tif")
#convert this to a dataframe
insect_spdf<-as(insect_distribution,"SpatialPixelsDataFrame")
insect_df<-as.data.frame(insect_spdf)
insect_df$dist_present<-insect_df$layer
#filter so there's only data where extreme precipitation occurred
insect_df_filter<-insect_df%>%filter(dist_present==1)
insect_df_filter$dist_type<-"Pest or pathogen"
#remove first column
insect_df_filter2<-subset(insect_df_filter,select=-layer)

#stick all the raster data together
dist_combined<-rbind(fire_df_filter2,wind_df_filter2,precip_df_filter2,insect_df_filter2)


coast <- ne_coastline(scale = "small", returnclass = "sf")

?map_data

world_map <- map_data("world")

sites_dist_plot<-ggplot(dist_combined,aes(x=x,y=y,fill=dist_present))+
  geom_raster(fill="grey40")+
  facet_wrap(~dist_type,ncol=1)+
  geom_polygon(data=world_map, aes(x = long, y = lat, group = group),fill=NA,colour="grey60",linewidth=0.2)+
  geom_point(data=unique_sites,aes(size=no_sites,x=mean_lon,y=mean_lat,fill=dist_type),
             group=NA,shape=21,alpha=0.3,stroke =0.5,inherit.aes = FALSE)+
  theme_bw()+
  coord_equal(ylim = c(-65,80))+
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
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#ffac1e","#3f76f2","#9a6cff"))+
  guides(fill = "none")+
  theme(plot.margin = unit(c(0,0,0,0), "cm"))+
  theme(legend.position = "none")

#3 - Test to produce facetted biome plot for each disturbance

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


#create four copies of the Whittaker_biomes data

Whittaker_biomes_new<-do.call("rbind", replicate(4, Whittaker_biomes, simplify = FALSE))

Whittaker_biomes_new$dist_type<-rep(c("Fire","Precipitation change","Windthrow","Pest or pathogen"),each=775)


#plot biome plot
biome_plot <- ggplot() +
  # add biome polygons
  geom_polygon(data = Whittaker_biomes_new,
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
                    values = Ricklefs_colors)+
  #facet plots by disturbance type
  facet_wrap(~dist_type,ncol=1)
#add site data
biome_plot_2<-biome_plot+
              new_scale_fill()+
              geom_point(data = extractions_summary%>%
                                      arrange(-no_sites), 
                                    aes(x = temperature_round, 
                                        y = precip_round,
                                        fill=dist_type,
                                        size=no_sites), 
                                    shape  = 21,
                                    alpha  = 0.6,
                                    stroke=0.5,
                                    inherit.aes = FALSE,show.legend = FALSE)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme_bw()+
  theme(text = element_text(size = 8),
        axis.text = element_text(size=8))+
  scale_y_continuous(expand = expansion(0,0))+
  scale_x_continuous(expand = expansion(0,0))+
  scale_fill_manual(values = c("#ff615d","#ffac1e","#3f76f2","#9a6cff"))+
  scale_size_continuous("Number\nof sites",labels = c(1,3,6,9,11),breaks = c(1,3,6,9,11),range = c(1,4))+
  theme(plot.margin = unit(c(0,0,0,0), "cm"))+
  theme(legend.position = "none",legend.title = element_text(size = 8), 
        legend.text = element_text(size = 8))+
  guides(colour="none",size="none",fill = guide_legend(ncol=3,bycol=TRUE))


#try a new version of the biome plot with density data for different disturbances
dist_combined

#turn coordinates into spatial points dataframe
xy_dist<-dplyr::select(dist_combined,x,y)%>%filter(!is.na(x)&!is.na(y))

dist_filtered<-dist_combined%>%
  filter(!is.na(x)&!is.na(y))

dist_spdf <- SpatialPointsDataFrame(coords = xy_dist, data = dist_filtered,
                               proj4string = CRS("+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0"))

# ===== Prepare raster stack
# Read temperature and precipitation as raster stack.
# Low resolution raster datasets come with 'plotbiomes' package.
path <- system.file("extdata", "temp_pp.tif", package = "plotbiomes")
temp_pp <- raster::stack(path)
names(temp_pp) <- c("temperature", "precipitation")

# ===== Extract from raster stack
# Extract temperature and precipitation values from the raster datasets
dist_extractions <- raster::extract(temp_pp, dist_spdf, df = TRUE)
# Adjust temperature values to normal scale because WorldClim temperature data
# has a scale factor of 10 (integer storage for saving space).
dist_extractions$temperature <- dist_extractions$temperature/10

#merge extractions with disturbance type
dist_extractions$dist_type<-dist_filtered$dist_type

#create binned data on precipitation and temperature so that we can count the
#number of studies in a particular range
#1 degree and 10 mm at the moment
dist_extractions_summary<-dist_extractions%>%
  mutate(temperature_round=round(temperature,0),precip_round=round(precipitation,-2))%>%
  group_by(temperature_round,precip_round,dist_type)%>%
  summarise(no_sites=length(temperature_round))

#plot biome plot
climate_plot<- ggplot() +
  # add biome polygons
  geom_raster(data = dist_extractions_summary,
               aes(x    = temperature_round,
                   y    = precip_round,
                   fill = no_sites))+
  #facet plots by disturbance type
  facet_wrap(~dist_type,ncol=1)+
  scale_y_continuous(limits = c(0,4500),expand = expansion(0,0))+
  theme_bw()+
  scale_fill_gradient("Pixel density",low = "grey90",high="grey20",trans="sqrt")

#add site data
climate_plot2<-climate_plot+
  new_scale_fill()+
  geom_point(data = extractions_summary%>%
               arrange(-no_sites), 
             aes(x = temperature_round, 
                 y = precip_round,
                 fill=dist_type,
                 size=no_sites), 
             shape  = 21,
             alpha  = 0.3,
             stroke=0.5,
             inherit.aes = FALSE,show.legend = FALSE)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme(text = element_text(size = 8),
        axis.text = element_text(size=8))+
  scale_x_continuous(expand = expansion(0,0))+
  scale_fill_manual(values = c("#ff615d","#ffac1e","#3f76f2","#9a6cff"))+
  scale_size_continuous("Number\nof sites",labels = c(1,3,6,9,11),breaks = c(1,3,6,9,11),range = c(1,4))+
  theme(plot.margin = unit(c(0,0,0,0), "cm"))+
  theme(legend.position = "bottom",legend.title = element_text(size = 8), 
        legend.text = element_text(size = 6))+
  guides(colour="none",size="none",fill = guide_legend(ncol=3,bycol=TRUE))

#arrange into one plot

site_biome_plots_new<-plot_grid(sites_dist_plot,biome_plot_2,
                            align = "vh",
                            axis = "l",
                            rel_widths =c(2,1),
                            labels = c("(a)","(b)"),
                            nrow = 1)




site_biome_plots_new_patchwork<-plot_spacer()+sites_dist_plot+plot_spacer()+climate_plot2+
                                plot_layout(widths=c(-0.9,3.5,-0.6,1))
ggpreview(site_biome_plots_new_patchwork,width = 20,height = 20,units = "cm",dpi=300)

ggsave("figures/for_paper/map_biome_plot.png",site_biome_plots_new_patchwork,width = 20,height = 20,units = "cm",dpi=300)
