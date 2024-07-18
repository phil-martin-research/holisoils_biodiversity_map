pacman::p_load(sf,ncdf4,raster,rgdal,tidyverse)


ld_file<-st_read("data/spatial_data/Lecina-Diaz_et_al_2024_GCB.gpkg")

#play around with wind speed data from CRU
CRU_data<-nc_open("data/spatial_data/wind/crujra.v2.4.5d.ugrd.2000.365d.noc.nc")
CRU_data2<-nc_open("data/spatial_data/wind/crujra.v2.4.5d.vgrd.2000.365d.noc.nc")

east_west_wind<-ncvar_get(CRU_data,"ugrd")
north_south_wind<-ncvar_get(CRU_data2,"vgrd")

#remove fill values
fill_value_ew<-ncatt_get(CRU_data, "ugrd", "_FillValue")
east_west_wind[east_west_wind==fill_value_ew$value]<-NA

fill_value_ns<-ncatt_get(CRU_data2, "vgrd", "_FillValue")
north_south_wind[north_south_wind==fill_value_ns$value]<-NA

#work out overall wind speed
wind_speed<-sqrt(east_west_wind^2+north_south_wind^2)

#get one day of the wind speed data and plot it
wind_speed_slice<-wind_speed[, , 1]

#extract longitude
lon<-ncvar_get(CRU_data,"lon")
#extract latitude
lat<-ncvar_get(CRU_data,"lat")*
#extract time
t<-ncvar_get(CRU_data,"time")

#turn this into a raster
r<-raster(t(wind_speed_slice),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))

#produce a loop to work out the maximum wind speed value over a year for a given pixel
n_time<-length(unique(t))

wind_speed_slice_1<-wind_speed[, , i]
r_new<-raster(t(wind_speed_slice_1),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))

for (i in 2:n_time){
  wind_speed_slice_temp<-wind_speed[, , i]
  r_temp<-raster(t(wind_speed_slice_temp),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))
  r_new<-overlay(r_new,r_temp,fun="max")
  print(paste("Percent complete = ",((i/n_time)*100)))
}


r2<-terra::flip(r_new,direction="y")

plot(r2)




#create a loop to do all of this

#create a list of ncdf files
wind_list<-grep(list.files("data/spatial_data/wind/"),pattern = ".gz",invert=TRUE,value=TRUE)

#create raster with values from first year of data
r_new<-raster(t(wind_speed_slice_1),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))
for (i in 2000:2020){
  wind_files_temp<-grep(wind_list,pattern=i,value=TRUE)
  wind_files_ew_temp<-grep(wind_files_temp,pattern="ugrd",value=TRUE)
  wind_files_ns_temp<-grep(wind_files_temp,pattern="vgrd",value=TRUE)
  #import files
  ew_data<-nc_open(paste("data/spatial_data/wind/",wind_files_ew_temp,sep=""))
  ns_data<-nc_open(paste("data/spatial_data/wind/",wind_files_ns_temp,sep=""))
  #extract longitude
  lon<-ncvar_get(ew_data,"lon")
  #extract latitude
  lat<-ncvar_get(ew_data,"lat")
  #extract time
  t<-ncvar_get(ew_data,"time")
  #extract east-west wind
  east_west_wind<-ncvar_get(ew_data,"ugrd")
  #extract north-south wind
  north_south_wind<-ncvar_get(ns_data,"vgrd")
  #remove fill values
  fill_value_ew<-ncatt_get(ew_data, "ugrd", "_FillValue")
  east_west_wind[east_west_wind==fill_value_ew$value]<-NA
  fill_value_ns<-ncatt_get(ns_data, "vgrd", "_FillValue")
  north_south_wind[north_south_wind==fill_value_ns$value]<-NA
  #work out overall wind speed
  wind_speed<-sqrt(east_west_wind^2+north_south_wind^2)
  
  #work out how many time steps there are for the files
  n_time<-length(unique(t))
  
  for (k in 2:n_time){
    wind_speed_slice_temp<-wind_speed[, , k]
    r_temp<-raster(t(wind_speed_slice_temp),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))
    r_new<-overlay(r_new,r_temp,fun="max")
    iter<-i-1999+k
    total_iter<-(n_time-1)*20
    print(paste("Percent complete = ",round(((iter/total_iter)*100),2)))
  }
}

r2<-terra::flip(r_new,direction="y")

plot(r2)


writeRaster(r2,filename = "data/spatial_data/wind/max_wind_speed.tif",format="GTiff")


#open raster
wind_speed_max<-raster("data/spatial_data/wind/max_wind_speed.tif")

#reclassify the raster

rclmat<-matrix(c(0,13,0,13,50,1),ncol=3,byrow=TRUE)

wind_speed_max_damage<-reclassify(wind_speed_max,rclmat)
plot(wind_speed_max_damage)

#import biome data
biomes<-stack("data/spatial_data/Biome_Inventory_RasterStack.tif")

whittaker_biomes<-biomes@layers[[30]]

plot(whittaker_biomes)

#reproject biome data
whittaker_biomes_WGS84<-projectRaster(whittaker_biomes,crs=crs(wind_speed_max_damage),res=0.5,method = "ngb")
extent(whittaker_biomes_WGS84)<-extent(wind_speed_max_damage)

# Resample biome raster to match wind speed raster
whittaker_biomes_resampled <- resample(whittaker_biomes_WGS84, wind_speed_max_damage, method = "ngb")

# Check dimensions and extent
print(dim(wind_speed_max_damage))
print(dim(whittaker_biomes_resampled))
print(extent(wind_speed_max_damage))
print(extent(whittaker_biomes_resampled))

#reclassify biome raster
rclmatrix_biomes<-matrix(c(1,2,1,
                           2,3,NA,
                           3,5,1,
                           5,6,NA,
                           6,8,1,
                           8,9,NA,
                           9,10,1,
                           10,96,NA),ncol=3,byrow=TRUE)

forest_biome_mask<-reclassify(whittaker_biomes_resampled,rclmatrix_biomes)

#mask wind damage raster

masked_wind_damage <- mask(wind_speed_max_damage,forest_biome_mask)
res(wind_speed_max_damage)<-0.5


#code generated by chatGPT
library(raster)

# Open wind speed raster
wind_speed_max <- raster("data/spatial_data/wind/max_wind_speed.tif")

# Reclassify the wind speed raster
rclmat <- matrix(c(0, 13, 0, 13, 50, 1), ncol = 3, byrow = TRUE)
wind_speed_max_damage <- reclassify(wind_speed_max, rclmat)
plot(wind_speed_max_damage, main="Wind Speed Max Damage")

# Import biome data
biomes <- stack("data/spatial_data/Biome_Inventory_RasterStack.tif")
whittaker_biomes <- biomes@layers[[30]]
plot(whittaker_biomes, main="Whittaker Biomes")

# Reproject biome data
whittaker_biomes_WGS84 <- projectRaster(whittaker_biomes, crs = crs(wind_speed_max_damage), method = "ngb")

# Resample biome raster to match wind speed raster
whittaker_biomes_resampled <- resample(whittaker_biomes_WGS84, wind_speed_max_damage, method = "ngb")

# Check dimensions and extent
print(dim(wind_speed_max_damage))
print(dim(whittaker_biomes_resampled))
print(extent(wind_speed_max_damage))
print(extent(whittaker_biomes_resampled))

# Reclassify biome raster
rclmatrix_biomes <- matrix(c(
  1, 2, 1,
  2, 3, NA,
  3, 5, 1,
  5, 6, NA,
  6, 8, 1,
  8, 9, NA,
  9, 10, 1,
  10, 96, NA
), ncol = 3, byrow = TRUE)

forest_biome_mask <- reclassify(whittaker_biomes_resampled, rclmatrix_biomes)
plot(forest_biome_mask, main="Forest Biome Mask")

# Ensure the extents are exactly the same
extent(forest_biome_mask) <- extent(wind_speed_max_damage)

# Mask wind damage raster
masked_wind_damage <- mask(wind_speed_max_damage, forest_biome_mask)
plot(masked_wind_damage, main="Masked Wind Damage")

freq(forest_biome_mask==1)
freq(masked_wind_damage)

(8345/35540)*100

###################################
#precipitation change analyses#####
###################################

#load SPEI data
spei_6_data<-nc_open("data/spatial_data/spei/spei06.nc")

#extract data on spei
spei_6<-ncvar_get(spei_6_data,"spei")

#remove fill values
fill_value_spei<-ncatt_get(spei_6_data, "spei", "_FillValue")
spei_6[spei_6==fill_value_spei$value]<-NA

#extract longitude
lon_spei<-ncvar_get(spei_6_data,"lon")
#extract latitude
lat_spei<-ncvar_get(spei_6_data,"lat")
#extract time
t_spei<-ncvar_get(spei_6_data,"time")

#extract one month of the spei data
spei_slice<-spei_6[, , 1189]

# Convert the extracted slice into a raster
r_spei<-raster(t(spei_slice),xmn=min(lon_spei), xmx=max(lon_spei), ymn=min(lat_spei), ymx=max(lat_spei))

# Flip the raster in the y direction
r_spei_2<-terra::flip(r_spei,direction="y")
plot(r_spei_2)

# Reclassify SPEI values: set to 1 if they are < -1 or > 1, set to 0 otherwise, keeping NAs as NAs
spei_6_reclass <- ifelse(is.na(spei_6), NA, ifelse(spei_6 < (-1.5) | spei_6 > 1.5, 1, 0))

#get one month of the spei data and plot it
spei_slice_reclass<-spei_6_reclass[, , 1189]

#turn this into a raster
r_spei_reclass<-raster(t(spei_slice_reclass),xmn=min(lon_spei), xmx=max(lon_spei), ymn=min(lat_spei), ymx=max(lat_spei))

r_spei_reclass_2<-terra::flip(r_spei_reclass,direction="y")

plot(r_spei_reclass_2)

#create a loop to identify areas that have had a SPEI value of <-1 or >1 in the last 20 years

for (i in 1190:length(t_spei)){
  spei_slice_temp_<-spei_6_reclass[, , i]
  r_spei_temp<-raster(t(spei_slice_temp_),xmn=min(lon_spei), xmx=max(lon_spei), ymn=min(lat_spei), ymx=max(lat_spei))
  r_spei_reclass<-overlay(r_spei_reclass,r_spei_temp,fun="max")
  iter<-i-1189
  total_iter<-length(t_spei)
  print(paste("Percent done = ",round((iter/total_iter)*100,2),"%",sep=""))
}


r_spei_reclass_2<-terra::flip(r_spei_reclass,direction="y")

plot(r_spei_reclass_2)

# Mask spei raster
masked_spei_reclass <- mask(r_spei_reclass_2, forest_biome_mask)
plot(masked_spei_reclass)


freq(forest_biome_mask==1)
freq(masked_spei_reclass)

(34198/35540)*100
