#script to produce some descriptive statistics
rm(list = ls())

#load packages

pacman::p_load(tidyverse,cowplot,ggbiome,raster,sf,sp,rgdal,plotbiomes,raster,sfheaders,mapview,plotrix,ggbeeswarm,scales,terra)


#load data
studies<-read.csv("data/extracted/studies_2024_01_16.csv")
sites<-read.csv("data/extracted/sites_2024_03_27.csv")
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")

#############################################################
#0 - Clean data##############################################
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
# 1 - Statistics on countries##################################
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
# 2 - Statistics on biomes###########################
####################################################

#import raster data on different forest disturbances
#import data on fire distributions
fire_distribution<-rast("data/spatial_data/fires/combined_mosaic_fire_data.tif")
#import data on wind damage
wind_distribution<-rast("data/spatial_data/wind/wind_damage_forest_cover.tif")
#import data on precipitation change
precip_distribution<-rast("data/spatial_data/spei/precipitation_change_forest.tif")
#import data on insect damage
insect_distribution<-rast("data/spatial_data/insect_damage/insect_damage_forests_global.tif")

# Convert latitude and longitude to decimal degrees if needed
sites$lat_cal <- ifelse(is.na(sites$Lat_dec_deg),
                        sites$Latitude_deg + (sites$Latitude_min / 60) + (sites$Latitude_sec / 3600),
                        sites$Lat_dec_deg)

sites$lon_cal <- ifelse(is.na(sites$Lon_dec_deg),
                        sites$Longitude_deg + (sites$Longitude_min / 60) + (sites$Longitude_sec / 3600),
                        sites$Lon_dec_deg)

# Filter sites with valid coordinates
sites_filtered <- sites %>% filter(!is.na(lon_cal) & !is.na(lat_cal))

# Assign disturbance type to sites
sites_filtered$dist_type <- case_when(
  sites_filtered$fire == TRUE ~ "Fire",
  sites_filtered$precip_inc == TRUE | sites_filtered$drought == TRUE ~ "Precipitation change",
  sites_filtered$windthrow == TRUE ~ "Windthrow",
  sites_filtered$pathogen == TRUE | sites_filtered$insect_pest == TRUE ~ "Pest or pathogen",
  TRUE ~ "NA"
)

#load spatial data for biomes
biomes <- stack("data/spatial_data/Biome_Inventory_RasterStack.tif")
whittaker_biomes <- biomes@layers[[30]]
#convert to SpatRaster
whittaker_biomes <- terra::rast(whittaker_biomes)

# Biome classifications
biome_labels <- tibble(
  biome_id = c(1, 2, 4, 5, 7, 8, 10),
  biome_name = c("Tropical rain forest",
                 "Tropical seasonal forest/savanna", "Tropical seasonal forest/savanna",
                 "Woodland/shrubland", "Woodland/shrubland",
                 "Temperate forest", "Boreal forest")
)


##########################################################
# Disturbance area calculations###########################
##########################################################

# List of disturbances and corresponding raster layers
disturbances <- list(
  "Fire" = fire_distribution,
  "Windthrow" = wind_distribution,
  "`Precipitation change`" = precip_distribution,
  "`Pest or pathogen`" = insect_distribution
)

# Process disturbance data function
process_disturbance <- function(disturbance_name, disturbance_raster) {
  # Resample and project disturbance raster
  
  disturbance_raster <-disturbances[["Fire"]]
  
  #set CRS as the same for disturbance and biome data
  disturbance_raster_crs<-terra::project(disturbance_raster,whittaker_biomes)

  #then the extent and resolution
  disturbance_raster_resample<-terra::resample(disturbance_raster_crs,whittaker_biomes)
  
  #Mask fire raster to keep only disturbed areas (fire pixels == 1)
  disturbed_only <- disturbance_raster_resample == 1
  
  disturbance_raster <- terra::resample(disturbance_raster, whittaker_biomes)
  
  plot(disturbance_raster)
  
  # Extract biome data for affected pixels (where disturbance_raster == 1)
  affected_cells <- which(values(disturbance_raster) == 1, arr.ind = TRUE)
  if (length(affected_cells) == 0) {
    return(tibble(biome_name = character(), area_km2 = numeric(), study_site_count = numeric(), study_site_density = numeric(), disturbance = character()))
  }
  
  # Get biome values for affected pixels
  disturbance_biomes <- terra::extract(whittaker_biomes, affected_cells)
  
  # Count affected pixels per biome
  biome_counts <- disturbance_biomes %>%
    filter(!is.na(biome_id)) %>%
    count(biome_id, name = "cell_count") %>%
    mutate(area_km2 = cell_count * 100) %>%
    left_join(biome_labels, by = "biome_id") %>%
    select(biome_name, area_km2)
  
  return(biome_counts)
}

# Process each disturbance
disturbance_results <- lapply(names(disturbances), function(name) {
  process_disturbance(name, disturbances[[name]])
})


?readAll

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
