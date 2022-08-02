#code to produce a map of site locations

rm(list = ls())

library(plotbiomes)
library(raster)
library(maptools)
library(cowplot)
library(tidyverse)

#load in location data
sites<-read.csv("data/extracted/sites_2022_08_01.csv")

sites$lat_cal<-ifelse(is.na(sites$Lat_dec_deg),
sites$Latitude_deg+(sites$Latitude_min/60)+(sites$Latitude_sec/3600),
sites$Lat_dec_deg)
sites$lon_cal<-ifelse(is.na(sites$Lon_dec_deg),
                      sites$Longitude_deg+(sites$Longitude_min/60)+(sites$Longitude_sec/3600),
                      sites$Lon_dec_deg)

#make global map
world_map <- map_data("world")
site_map<-ggplot(world_map, aes(x = long, y = lat, group = group)) +
  geom_polygon(fill="lightgray")+
  theme_bw()+
  geom_point(data=sites,aes(x=lon_cal,y=lat_cal),group=NA,shape=1,size=3)+
  coord_equal(ylim = c(-55,80))+
  theme(axis.title=element_blank(),
        axis.text=element_blank(),
        axis.ticks=element_blank())
site_map
ggsave("figures/drought_sites.png",width = 12,height = 8,units = "in",dpi=300)


#turn coordinates into spatial points dataframe
xy <-dplyr::select(sites,lon_cal,lat_cal)%>%filter(!is.na(lon_cal))

sites_filtered<-sites%>%filter(!is.na(lon_cal))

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
                  shape  = 21,
                  colour = "gray95", 
                  fill   = "black",
                  stroke = 1,
                  alpha  = 0.5)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme_bw()+
  theme(text = element_text(size = 16)) 
biome_plot
ggsave("figures/drought_site_biomes.png",width = 12,height = 8,units = "in",dpi=300)

########################
#combine the two plots##
########################

combined_plot<-plot_grid(site_map,biome_plot,align = "v",axis="l")
save_plot(combined_plot,filename = "figures/combined_map_biomes.png",base_width = 20,base_height = 5,dpi=300)  

######################
#figures for helsinki#
######################

holi_sites<-read.csv("data/extracted/holisoils_sites.csv")

holi_sites$lat_cal<-ifelse(is.na(holi_sites$Lat_dec_deg),
                           holi_sites$Latitude_deg+(holi_sites$Latitude_min/60)+(holi_sites$Latitude_sec/3600),
                           holi_sites$Lat_dec_deg)
holi_sites$lon_cal<-ifelse(is.na(holi_sites$Lon_dec_deg),
                           holi_sites$Longitude_deg+(holi_sites$Longitude_min/60)+(holi_sites$Longitude_sec/3600),
                           holi_sites$Lon_dec_deg)

#map of only Europe with new sites added
site_map+coord_equal(ylim=c(35,70),xlim=c(-10,40))+
   geom_point(data=holi_sites,aes(x=lon_cal,y=lat_cal),size=7,group=NA,colour="black",alpha=0.7)
ggsave("figures/drought_sites_holisoils.png",width = 12,height = 8,units = "in",dpi=300)

##turn holisoils site coordinates into spatial points dataframe
xy <- holi_sites[,c(11,10)]

spdf <- SpatialPointsDataFrame(coords = xy, data = holi_sites,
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

biome_plot+
  geom_point(data = extractions, 
             aes(x = temperature, 
                 y = precipitation), 
             size   = 7,
             shape  = 21,
             colour = "gray95", 
             fill   = "black",
             stroke = 1,
             alpha  = 0.7)
ggsave("figures/drought_site_biomes_holisoils.png",width = 12,height = 8,units = "in",dpi=300)


#length of studies
names(sites)
sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE&(as.numeric(Max_after_disturbance)/365)<300)%>%
  ggplot(aes(x=as.numeric(Max_after_disturbance)/365))+
  geom_histogram()+
  scale_x_continuous()+
  facet_wrap(~disturbance,scales = "free")


