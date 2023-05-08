#code to produce a map of site locations

rm(list = ls())

library(plotbiomes)
library(raster)
library(maptools)
library(cowplot)
library(tidyverse)

#load in location data
sites<-read.csv("data/extracted/sites_2022_09_28.csv")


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
             size   = 6,
             shape  = 16,
             colour = "black",
             alpha  = 0.2)+
  ylab("Mean annual precipitation (mm)")+
  xlab("Mean annual temperature (°C)")+
  theme_bw()+
  theme(text = element_text(size = 24),axis.text = element_text(size=24)) 
biome_plot
ggsave("figures/for_poster/biome_plot.png",width = 35,height = 20,units = "cm",dpi=600)


########################################
#1 - Study methods (BA, CI, BACI etc)###
########################################

#classify different studies as BA, CI, BACI, R-CI, R-BACI, blocked CI, blocked BACI, blocked R-CI, blocked R-BACI

sites$study_design<-NA
sites$study_design<-ifelse(sites$before_after==TRUE,"BA","")
sites$study_design<-ifelse(sites$controlled==TRUE,paste(sites$study_design,"CI",sep=""),sites$study_design)
sites$study_design<-ifelse(sites$randomized==TRUE,paste("R-",sites$study_design,sep=""),sites$study_design)
sites$study_design<-ifelse(sites$blocked==TRUE,paste("blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$paired==TRUE,paste("paired",sites$study_design,sep=" "),sites$study_design)

sites$study_design_score<-NA
sites$study_design_score<-ifelse(sites$before_after==TRUE,1,0)
sites$study_design_score<-ifelse(sites$controlled==TRUE,sites$study_design_score+1,sites$study_design_score)
sites$study_design_score<-ifelse(sites$randomized==TRUE,sites$study_design_score+1,sites$study_design_score)
sites$study_design_score<-ifelse(sites$blocked==TRUE,sites$study_design_score+1,sites$study_design_score)
sites$study_design_score<-ifelse(sites$paired==TRUE,sites$study_design_score+1,sites$study_design_score)
sites$study_design_score<-ifelse(sites$exp_obs=="experimental",sites$study_design_score+1,sites$study_design_score)


#histogram version
dist_study_design<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  mutate(disturbance_type=fct_recode(disturbance,"precipitation\ndecreases"="drought",
                                     "precipication\nincreases"="precip_inc","insect pests"="insect_pest",
                                     "pathogens"="pathogen"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipication\nincreases",
                                      "windthrow","pathogens","insect pests"))


ggplot(dist_study_design,aes(x=study_design_score))+
  geom_bar(fill="#FFDFAA")+
  facet_wrap(~disturbance_type,scales = "free_y")+
  theme_cowplot()+
  scale_x_continuous(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  xlab("Study design score")+
  ylab("Number of studies")+
  theme(text=element_text(size=24),axis.text = element_text(size=24),
        strip.background =element_rect(fill="#FFA100"))
ggsave(filename = "figures/for_poster/methods_histogram.png",height=20,width=30,dpi = 600,units = "cm")


##############################
#knowledge gaps and clusters##
##############################

fact_table<-read.csv("data/extracted/fact_table_2022_08_08.csv")  
taxa<-read.csv("data/extracted/taxa_2022_12_01.csv")

#taxonomic heatmap
fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipication\nincreases"="precipication increases"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipication\nincreases",
                                      "windthrow","pathogens","insect pests","multiple\ndisturbances"))%>%
  left_join(taxa,by = "Highest_taxonomic_resolution")%>%
  filter(Functional_group_size!="?"&
           !is.na(Functional_group_size))%>%
  group_by(Functional_group_size,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  mutate(Functional_group_size=fct_relevel(Functional_group_size,"megafauna"))%>%
  complete(Functional_group_size, disturbance_type, fill = list(heat_count = 0))%>%
  mutate(countfactor=cut(heat_count,breaks=c(-1,0,5,10,25,max(heat_count,na.rm=TRUE)),
                         labels=c("0","1-5","6-10","11-25","26-120")))%>%
  mutate(countfactor=factor(as.character(countfactor), levels=rev(levels(countfactor))))%>%
  ggplot(aes(y=reorder(disturbance_type ,desc(disturbance_type)),x=Functional_group_size,
             fill=countfactor))+
  geom_tile(colour = "white",size=3)+
  theme_cowplot()+
  scale_fill_manual("No. of sites",values=rev(c("#FFFFFF","#FFE7BF","#FFD07F","#FFB83F","#FFA100")), na.value = "grey90")+
  xlab("Faunal size class")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  ylab("Disturbance type")+
  theme(text=element_text(size=24),axis.text = element_text(size = 24),
        legend.key.height= unit(2, 'cm'),legend.key.width=unit(2,'cm'),
        legend.text=element_text(face="bold"),
        plot.background=element_blank(),
        panel.border=element_blank(),
        axis.line=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x = element_text(margin = margin(t = 100, r = 0, b = 0, l = 0)))
ggsave(filename = "figures/for_poster/size_class_heatmap.png",height=20,width=30,dpi = 600,units = "cm")
ggsave(filename = "figures/for_poster/size_class_heatmap.svg",height=20,width=30,dpi = 600,units = "cm")


#circles representing screened papers


#create a colour ramp
colfunc <- colorRampPalette(c("white", "#FFA100"))
colfunc(4)
colfunc(5)

screening<-data.frame(stage=c("Title and abstract","Full-text","Data extracted"),total_screened=c(19305,1024,309),axis=c(1,1,1))

ggplot(screening,aes(x=1,y=axis,size=total_screened,colour=stage))+
  geom_point(shape=16)+
  scale_size_area(max_size = 150)+
  scale_x_continuous(expand = c(0,0)) + 
  scale_y_continuous(expand = c(0,0)) +
  theme_void()+
  theme(legend.position = "none")+
  scale_colour_manual(values=c("#FFA100","#FFC055","#FFDFAA"))
ggsave(filename = "figures/for_poster/screened_papers.png",height=15,width=15,dpi = 600,units = "cm")



