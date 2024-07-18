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
lat<-ncvar_get(CRU_data,"lat")*-1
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
