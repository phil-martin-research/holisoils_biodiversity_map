#this script
# 1 - Processes spatial data for different natural disturbances
# 2 - Calculates the proportional area of forest biomes affected by the different disturbances
# 3 - Calculated the proportion of each forest biome affected by different disturbances

#load packages
pacman::p_load(sf,ncdf4,raster,rgdal,tidyverse)


####################################
#1 - windthrow damage###############
####################################

####################################
#1.1 - data processing##############
####################################

#import CRU wind speed data for the year 2000
CRU_data<-nc_open("data/spatial_data/wind/crujra.v2.4.5d.ugrd.2000.365d.noc.nc")
CRU_data2<-nc_open("data/spatial_data/wind/crujra.v2.4.5d.vgrd.2000.365d.noc.nc")

# Extract data on east-west winds
east_west_wind<-ncvar_get(CRU_data,"ugrd")
# Extract data on north-south winds
north_south_wind<-ncvar_get(CRU_data2,"vgrd")

# Remove fill values and replace with NA
fill_value_ew<-ncatt_get(CRU_data, "ugrd", "_FillValue")
east_west_wind[east_west_wind==fill_value_ew$value]<-NA
fill_value_ns<-ncatt_get(CRU_data2, "vgrd", "_FillValue")
north_south_wind[north_south_wind==fill_value_ns$value]<-NA

# Work out overall wind speed
wind_speed<-sqrt(east_west_wind^2+north_south_wind^2)

# Extract wind speed for first 6 hour period
wind_speed_slice<-wind_speed[, , 1]

# Extract longitude
lon<-ncvar_get(CRU_data,"lon")

# Extract latitude
lat<-ncvar_get(CRU_data,"lat")*

# Extract time
t<-ncvar_get(CRU_data,"time")

# Turn this into a raster
r<-raster(t(wind_speed_slice),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))

# Create a list of ncdf files for wind speed taken from Climate Research Unit
wind_list<-grep(list.files("data/spatial_data/wind/"),pattern = ".gz",invert=TRUE,value=TRUE)

# Create a raster using the values from the first year's data
r_new<-raster(t(wind_speed_slice_1),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))
for (i in 2000:2020){
  # Filter the list of wind files for the current year
  wind_files_temp<-grep(wind_list,pattern=i,value=TRUE)
  # Further filter for east-west wind files
  wind_files_ew_temp<-grep(wind_files_temp,pattern="ugrd",value=TRUE)
  # Further filter for north-south wind files
  wind_files_ns_temp<-grep(wind_files_temp,pattern="vgrd",value=TRUE)
  # Import east-west wind data from the NetCDF file
  ew_data<-nc_open(paste("data/spatial_data/wind/",wind_files_ew_temp,sep=""))
  # Import north-south wind data from the NetCDF file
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
  # Remove fill values (missing data) for east-west wind speed
  fill_value_ew<-ncatt_get(ew_data, "ugrd", "_FillValue")
  east_west_wind[east_west_wind==fill_value_ew$value]<-NA
  # Remove fill values (missing data) for north-south wind speed
  fill_value_ns<-ncatt_get(ns_data, "vgrd", "_FillValue")
  north_south_wind[north_south_wind==fill_value_ns$value]<-NA
  # Calculate overall wind speed by combining east-west and north-south components
  wind_speed<-sqrt(east_west_wind^2+north_south_wind^2)
  
  # Determine the number of time steps in the data
  n_time<-length(unique(t))
  
  # Loop through each time step, starting from the second one
  for (k in 2:n_time){
    # Extract a slice of wind speed data for the current time step
    wind_speed_slice_temp<-wind_speed[, , k]
    # Create a raster for the current time step
    r_temp<-raster(t(wind_speed_slice_temp),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))
    # Update the main raster by keeping the maximum value at each cell
    r_new<-overlay(r_new,r_temp,fun="max")
    # Calculate and print the percentage of completion
    iter<-i-1999+k
    total_iter<-(n_time-1)*20
    print(paste("Percent complete = ",round(((iter/total_iter)*100),2)))
  }
}

# Flip the coordinates of the raster dataset
r2<-terra::flip(r_new,direction="y")

# Plot results to check that they make sense
plot(r2)

#save the processed raster file
writeRaster(r2,filename = "data/spatial_data/wind/max_wind_speed.tif",format="GTiff")

###################################
#1.2 - Analysis####################
###################################

# Open wind speed raster
wind_speed_max <- raster("data/spatial_data/wind/max_wind_speed.tif")

# Reclassify the wind speed raster using 13 m/s as a threshold for when damage is caused to forests - (what is the ref for this?)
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

#plot raster to check that it makes sense
plot(forest_biome_mask, main="Forest Biome Mask")

# Ensure the extents are exactly the same
extent(forest_biome_mask) <- extent(wind_speed_max_damage)

# Mask wind damage raster
masked_wind_damage <- mask(wind_speed_max_damage, forest_biome_mask)
#plot to check that it makes sense
plot(masked_wind_damage, main="Masked Wind Damage")

#check how many cells are part of a forest biome
cellStats(forest_biome_mask,function(x) sum(x==1,na.rm=TRUE))

# Create a function to check if the cell value is 1
count_ones <- function(x) {
  return(sum(x == 1, na.rm = TRUE))
}

# Use calc to apply the function to each cell of the forest biome mask
num_cells_equal_to_1 <- calc(forest_biome_mask, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest <- sum(num_cells_equal_to_1[], na.rm = TRUE)

# Use calc to apply the function to each cell of the masked wind damage data
num_cells_wind_damage <- calc(masked_wind_damage, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest_wind_damage <- sum(num_cells_wind_damage[], na.rm = TRUE)

# Work out the percentage of area of forest biomes affected by wind damage
(total_forest_wind_damage/total_forest)*100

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

##################################
#insect pests and pathogens#######
##################################
