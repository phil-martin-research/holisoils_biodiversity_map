#script to produce some descriptive statistics
rm(list = ls())

#load packages

pacman::p_load(tidyverse,cowplot,ggbiome,raster,sf,sp,rgdal,plotbiomes,raster,sfheaders,mapview,plotrix,ggbeeswarm,scales)


#load data
studies<-read.csv("data/extracted/studies_2024_01_16.csv")
sites<-read.csv("data/extracted/sites_2024_03_27.csv")
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")

#############################################################
#0 - clean data##############################################
#############################################################

fact_table<-fact_table%>%mutate(disturbance_type=fct_recode(
  disturbance_type,
  "Multiple\ndisturbances"="insect pests and fire",
  "Multiple\ndisturbances"="insect pests and windthrow",
  "Multiple\ndisturbances"="insect pests and drought",
  "Precipitation\nchange"="drought",
  "Precipitation\nchange"="precipication increases",
  "Pests &\npathogens"="insect pests",
  "Pests &\npathogens"="pathogens",
  "Fire"="fire",
  "Windthrow"="windthrow"))


##############################################################
#1 - statistics on countries##################################
##############################################################

sites%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Site_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on precipitation change
sites%>%
  filter(drought==TRUE|precip_inc==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on windthrow
sites%>%
  filter(windthrow==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on pests and pathogens
sites%>%
  filter(insect_pest==TRUE|pathogen==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on fire
sites%>%
  filter(fire==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))


####################################################
#2 - statistics on biomes###########################
####################################################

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
extractions$precipitation <- extractions$precipitation/10

#merge extractions with disturbance type
extractions$dist_type<-sites_filtered$dist_type

#extractions filtered
extractions_filtered<-extractions%>%filter(!is.na(temperature)&!is.na(precipitation))

#turn extracted data into spatialpointsdataframe
temp_precip<-dplyr::select(extractions_filtered,temperature,precipitation)%>%
  filter(!is.na(temperature)&!is.na(precipitation))

spdf_temp_precip<-SpatialPointsDataFrame(coords = temp_precip, data = extractions_filtered)

plot(spdf_temp_precip)

#convert whittaker biome data to sf
Whittaker_biomes_sf<-st_as_sf(Whittaker_biomes_poly)
#convert sites to sf
sites_sf<-st_as_sf(spdf_temp_precip)

#extract data from polygons
biome_point_intersect<-st_intersection(Whittaker_biomes_sf,sites_sf)

n_sites<-length(biome_point_intersect$biome_id)

biome_count<-biome_point_intersect%>%
  group_by(biome,dist_type)%>%
  summarise(no_sites=length(ID))%>%
  arrange(desc(no_sites))%>%
  mutate(perc_sites=(no_sites/n_sites)*100)%>%
  st_drop_geometry()


#calculate the number of studies per area of biome

biomes<-stack("data/spatial_data/Biome_Inventory_RasterStack.tif")

whittaker_biomes<-biomes@layers[[30]]

area(whittaker_biomes)

#turn this into a dataframe
whittaker_df<-data.frame(rasterToPoints(whittaker_biomes))

head(whittaker_df)

#count number of cells for each biome
Whittaker_count<-whittaker_df%>%
  filter(Biome_Inventory_layer_30=="1"|Biome_Inventory_layer_30=="2"|Biome_Inventory_layer_30=="4"|
           Biome_Inventory_layer_30=="5"|Biome_Inventory_layer_30=="7"|Biome_Inventory_layer_30=="8"|
           Biome_Inventory_layer_30=="10")%>%
  mutate(biome=if_else(Biome_Inventory_layer_30=="1","Tropical rain forest",
                            if_else(Biome_Inventory_layer_30=="2"|Biome_Inventory_layer_30=="4","Tropical seasonal forest/savanna",
                                    if_else(Biome_Inventory_layer_30=="5"|Biome_Inventory_layer_30=="7","Woodland/shrubland",
                                            if_else(Biome_Inventory_layer_30=="8","Temperate seasonal forest",
                                                    if_else(Biome_Inventory_layer_30=="10","Boreal forest",NA))))))%>%
  group_by(biome)%>%
  summarise(cell_count=length(x),
            area=cell_count*100)

#join study data to biome data
biome_count%>%left_join(Whittaker_count,by = "biome")%>%
  mutate(studies_per_area=(no_sites/area)*1000000)

#import raster data on different forest disturbances
#import data on fire distributions
fire_distribution<-raster("data/spatial_data/fires/combined_mosaic_fire_data.tif")
#import data on wind damage
wind_distribution<-raster("data/spatial_data/wind/wind_damage_forest_cover.tif")
#import data on precipitation change
precip_distribution<-raster("data/spatial_data/spei/precipitation_change_forest.tif")
#import data on insect damage
insect_distribution<-raster("data/spatial_data/insect_damage/insect_damage_forests_global.tif")
#calculate the area of each biome affected by these different disturbances
fire_area<-raster::extract(fire_distribution,Whittaker_biomes)


######################################################
#3 - disturbance types################################
######################################################

sites%>%
  group_by(dist_type)%>%
  summarise(no_sites=length(dist_type),
            perc_sites=(no_sites/n_sites)*100)%>%
arrange(desc(no_sites))

#########################################################
#4 - elements of study design############################
#########################################################

fact_table%>%
  filter(!duplicated(paste0(pmax(Site_name, outcome,sampling_method), pmin(Site_name, outcome,sampling_method))))%>%
  summarise(mean_sample_area=median(as.numeric(sample_area),na.rm=TRUE),
            sample_area_IQR=IQR(sample_area,na.rm=TRUE),
            mean_depth=median(sampling_depth,na.rm=TRUE),
            depth_IQR=IQR(sample_area,na.rm=TRUE),
            number_measures=length(sample_area))

fact_table%>%
  filter(!duplicated(paste0(pmax(Site_name, outcome,sampling_method), pmin(Site_name, outcome,sampling_method))))%>%
  group_by(disturbance_type)%>%
  summarise(mean_sample_area=median(as.numeric(sample_area),na.rm=TRUE),
            sample_area_IQR=IQR(sample_area,na.rm=TRUE),
            mean_depth=median(sampling_depth,na.rm=TRUE),
            depth_IQR=IQR(sample_area,na.rm=TRUE),
            number_measures=length(sample_area))


#plot sampling depth

fact_table%>%
  filter(!duplicated(paste0(pmax(Site_name, outcome,sampling_method), pmin(Site_name, outcome,sampling_method))))%>%
  filter(disturbance_type!="Multiple\ndisturbances")%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Precipitation\nchange",
                                      "Windthrow","Pests &\npathogens"))%>%
ggplot(aes(disturbance_type,sampling_depth,group=disturbance_type,colour=disturbance_type,fill=disturbance_type))+
  geom_quasirandom(alpha=0.3,size=3)+
  geom_violin(alpha=0.5,draw_quantiles = c(0.5),size = 0.5,colour="black")+
  theme_cowplot()+
  scale_colour_manual(values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  scale_fill_manual(values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  guides(colour="none",fill="none",size="none")+
  xlab("Disturbance type")+
  ylab("Sampling depth (cm)")+
  scale_y_log10()
ggsave("figures/sampling_depth_by_disturbance.png",width = 16,height=12,units = "cm",dpi = 400)


#plot area

sites%>%
  summarise(m_plot=median(as.numeric(plot_area),na.rm=TRUE))

sites%>%
  group_by(dist_type)%>%
  summarise(m_plot=median(as.numeric(plot_area),na.rm=TRUE))


unique(sites$dist_type)

sites%>%
  mutate(disturbance_type=fct_recode(
    dist_type,
  "Precipitation\nchange"="Precipitation change",
  "Pests &\npathogens"="Pest or pathogen"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Pests &\npathogens","Precipitation\nchange",
                                      "Windthrow"))%>%
  ggplot(aes(disturbance_type,as.numeric(plot_area),group=disturbance_type,colour=disturbance_type,fill=disturbance_type))+
  geom_quasirandom(alpha=0.3,size=3)+
  geom_violin(alpha=0.5,draw_quantiles = c(0.5),size = 0.5,colour="black")+
  theme_cowplot()+
  scale_colour_manual(values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  scale_fill_manual(values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  guides(colour="none",fill="none",size="none")+
  xlab("Disturbance type")+
  ylab(bquote("Plot area " (m^2)))+
  scale_y_log10(labels = label_comma())
ggsave("figures/for_paper/plot_area_by_disturbance.png",width = 16,height=12,units = "cm",dpi = 400)
