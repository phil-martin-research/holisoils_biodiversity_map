#this script
# 1 - Processes spatial data for different natural disturbances
# 2 - Calculates the proportional area of forest biomes affected by the different disturbances
# 3 - Calculated the proportion of each forest biome affected by different disturbances

#load packages
pacman::p_load(sf,ncdf4,raster,rgdal,tidyverse,terra,stars,tools)


####################################
#1- create a mask of forest biomes##
#where there is some tree cover#####
####################################

# Open raster on deciduous broadleaf
decid_broadleaf <- raster("data/spatial_data/forest_cover/consensus_full_class_decid_broadleaf.tif")
# Open raster on evergreen broadleaf
evergreen_broadleaf <- raster("data/spatial_data/forest_cover/consensus_full_class_evergreen_broadleaf.tif")
# Open raster on needleleaf
needleleaf <- raster("data/spatial_data/forest_cover/consensus_full_class_needleleaf.tif")

# Tree cover
tree_cover<-decid_broadleaf+evergreen_broadleaf+needleleaf

# Get raster values
values <- getValues(tree_cover)

# Set values of <20 to NA
values[values< 30] <- 0
# Set values of >20 to 1
values[values>= 30] <- 1

# Create a new raster with the modified values
tree_cover_reclassified<- setValues(tree_cover, values)

#plot this to verify raster
plot(tree_cover_reclassified)

# Open wind speed raster
wind_speed_max <- raster("data/spatial_data/wind/max_wind_speed.tif")

# Resample tree cover data so the resolution is 0.5 degrees, 
# the same a other data to be used in analyses
tree_cover_resampled<-terra::resample(tree_cover_reclassified, wind_speed_max, method = "bilinear",threads=TRUE)

plot(tree_cover_resampled)

# Get raster values
values <- getValues(tree_cover_resampled)

# Set values of <20 to NA
values[values<=.1] <- NA
# Set values of >20 to 1
values[values>0.1] <- 1

# Create a new raster with the modified values
tree_cover_resample_reclass <- setValues(tree_cover_resampled, values)

# Plot the result to verify
plot(tree_cover_resample_reclass)

#save this result
writeRaster(tree_cover_resample_reclass,"data/spatial_data/forest_cover/forest_cover_half_deg.tif")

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
# Open forest cover raster
tree_cover_resample_reclass<-raster("data/spatial_data/forest_cover/forest_cover_half_deg.tif")

# Reclassify the wind speed raster using 13 m/s 
# as a threshold for when damage is caused to forests - (what is the ref for this?)
rclmat <- matrix(c(0, 13, 0, 13, 50, 1), ncol = 3, byrow = TRUE)
wind_speed_max_damage <- reclassify(wind_speed_max, rclmat)
plot(wind_speed_max_damage, main="Wind Speed Max Damage")
#resample raster to match that of tree cover
wind_speed_resampled <- resample(wind_speed_max_damage, tree_cover_resample_reclass, method = "ngb")

crs(wind_speed_resampled)
crs(tree_cover_resample_reclass)

# Ensure the coordinates systems and extents are exactly the same
compareCRS(wind_speed_resampled,tree_cover_resample_reclass)
extent(wind_speed_resampled)==extent(tree_cover_resample_reclass)

# Mask wind damage raster
masked_wind_damage <- mask(wind_speed_resampled, tree_cover_resample_reclass)
#plot to check that it makes sense
plot(masked_wind_damage, main="Masked Wind Damage")

# Create a function to check if the cell value is 1
count_ones <- function(x) {
  return(sum(x == 1, na.rm = TRUE))
}

# Use calc to apply the function to each cell of the forest biome mask
num_cells_equal_to_1 <- calc(tree_cover_resample_reclass, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest <- sum(num_cells_equal_to_1[], na.rm = TRUE)

# Use calc to apply the function to each cell of the masked wind damage data
num_cells_wind_damage <- calc(masked_wind_damage, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest_wind_damage <- sum(num_cells_wind_damage[], na.rm = TRUE)

# Work out the percentage of area of forest biomes affected by wind damage
(total_forest_wind_damage/total_forest)*100

#save masked wind damage raster
writeRaster(masked_wind_damage,filename = "data/spatial_data/wind/wind_damage_forest_cover.tif",format="GTiff")

###################################
#2 - Precipitation changes#########
###################################

##################################
#2.1 - Data processing############
##################################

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

# Reclassify SPEI values: set to 1 if they are < -2 or > 2, set to 0 otherwise, keeping NAs as NAs
spei_6_reclass <- ifelse(is.na(spei_6), NA, ifelse(spei_6 < (-2) | spei_6 > 2, 1, 0))

# Create a slice of the SPEI data for January 2000
spei_slice_reclass<-spei_6_reclass[, , 1189]

#turn this into a raster
r_spei_reclass<-raster(t(spei_slice_reclass),xmn=min(lon_spei), xmx=max(lon_spei), ymn=min(lat_spei), ymx=max(lat_spei))

#create a loop to identify areas that have had a SPEI value of <-1.5 or >1.5 in the period 2000 - 2020
for (i in 1190:length(t_spei)){
  #create slide for corresponding month
  spei_slice_temp_<-spei_6_reclass[, , i]
  #create a raster for this
  r_spei_temp<-raster(t(spei_slice_temp_),xmn=min(lon_spei), 
                      xmx=max(lon_spei), ymn=min(lat_spei), ymx=max(lat_spei))
  #calculate maximum value for a given cell
  r_spei_reclass<-overlay(r_spei_reclass,r_spei_temp,fun="max")
  iter<-i-1189
  total_iter<-length(t_spei)-1189
  print(paste("Percent done = ",round((iter/total_iter)*100,2),"%",sep=""))
}

#flip coordinates
r_spei_reclass_2<-terra::flip(r_spei_reclass,direction="y")

#plot to check that it makes sense
plot(r_spei_reclass_2)

#save the raster output
writeRaster(r_spei_reclass_2,"data/spatial_data/spei/precipitation_extremes_2000_2020.tif",format="GTiff")

################################
#2.2 - Analysis#################
################################

# Mask spei raster with forest biome data
masked_spei_reclass <- mask(r_spei_reclass_2, tree_cover_resample_reclass)
#plot to check that resulting raster makes sense
plot(masked_spei_reclass)

#save masked wind damage raster
writeRaster(masked_spei_reclass,filename = "data/spatial_data/spei/precipitation_change_forest.tif",format="GTiff")

# Use calc to apply the function to each cell of the forest biome mask
num_cells_equal_to_1 <- calc(tree_cover_resample_reclass, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest <- sum(num_cells_equal_to_1[], na.rm = TRUE)

# Use calc to apply the function to each cell of the masked wind damage data
num_cells_precip_change <- calc(masked_spei_reclass, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest_precip_change <- sum(num_cells_precip_change[], na.rm = TRUE)

# Work out the percentage of area of forest biomes affected by moderate precipitation change
(total_forest_precip_change/total_forest)*100

############################################
#3 - Fire#################################
############################################

############################################
#3.1 - Data processing######################
############################################


#import fire data for 2002
#load SPEI data
fire_data_2002<-nc_open("data/spatial_data/fires/monthly_fires/monthly/GFED5_Beta_monthly_2002.nc")

#extract data on fire
fire_data_2002_area<-ncvar_get(fire_data_2002,"burned_area")

#extract longitude
lon_fire<-ncvar_get(fire_data_2002,"lon")
#extract latitude
lat_fire<-ncvar_get(fire_data_2002,"lat")
#extract time
t_fire<-ncvar_get(fire_data_2002,"time")


# Create a slice of the fire data for January 2002
fire_slice_1<-fire_data_2002_area[, , 1]

#turn this into a raster
r_fire<-raster(t(fire_slice_1),xmn=min(lon_fire), xmx=max(lon_fire), ymn=min(lat_fire), ymx=max(lat_fire))

#plot this
plot(r_fire)

crs(r_fire)<-"+proj=longlat +datum=WGS84"

# Create a list of ncdf files for wind speed taken from Climate Research Unit
fire_list<-grep(list.files("data/spatial_data/fires/monthly_fires/monthly/"),pattern = ".nc",value=TRUE)

# Create a raster using the values from the first year's data
r_fire_new<-r_fire
iter<-0
values(r_fire_new)<-0
for (i in 2002:2020){
  # Filter the list of fire files for the current year
  fire_files_temp<-grep(fire_list,pattern=i,value=TRUE)
  # Import fire data from the NetCDF file
  fire_data_temp<-nc_open(paste("data/spatial_data/fires/monthly_fires/monthly/",fire_files_temp,sep=""))
  #extract longitude
  lon<-ncvar_get(fire_data_temp,"lon")
  #extract latitude
  lat<-ncvar_get(fire_data_temp,"lat")
  #extract time
  t<-ncvar_get(fire_data_temp,"time")
  #extract fire area data
  fire_data_area_temp<-ncvar_get(fire_data_temp,"burned_area")
  
  # Determine the number of time steps in the data
  n_time<-length(unique(t))
  
  # Loop through each time step, starting from the first one
  for (k in 1:n_time){
    # Extract a slice of wind speed data for the current time step
    fire_slice_temp<-fire_data_area_temp[, , k]
    # Create a raster for the current time step
    r_temp<-raster(t(fire_slice_temp),xmn=min(lon), xmx=max(lon), ymn=min(lat), ymx=max(lat))
    # Update the main raster by keeping the maximum value at each cell
    r_fire_new<-overlay(r_fire_new,r_temp,fun="max")
    # Calculate and print the percentage of completion
    iter<-iter+1
    total_iter<-(n_time)*18
    
    print(paste("Percent complete = ",round(((iter/total_iter)*100),2)))
  }
}

plot(r_fire_new)


#reproject so that the raster has the same projection as other disturbances
r_fire_new_WGS84 <- projectRaster(r_fire_new, crs = crs(tree_cover_resample_reclass), method = "bilinear")

#resample fire data so the resolution is the same as other datasets
r_fire_new_WGS84<-terra::resample(r_fire_new_WGS84, tree_cover_resample_reclass, method = "bilinear",threads=TRUE)

# Ensure the extents are exactly the same
compareCRS(tree_cover_resample_reclass,r_fire_new_WGS84)
extent(tree_cover_resample_reclass)==extent(r_fire_new_WGS84)

#set the extent for fire raster as the same as forest raster
extent(r_fire_new)<-extent(tree_cover_resample_reclass)

# Mask fire raster
masked_fire <- mask(r_fire_new_WGS84, tree_cover_resample_reclass)
#plot to check that it makes sense
plot(masked_fire, main="Masked Fire")

#reclassify data so that areas with any fire are classed as 1 and areas without are classed as 0
# Get raster values
fire_values <- getValues(masked_fire)

# Set values of 0.2 to NA
fire_values[fire_values<=0.2] <- NA
# Set values of >20 to 1
fire_values[fire_values>0.2] <- 1

# Create a new raster with the modified values
fire_reclass <- setValues(masked_fire, fire_values)

plot(fire_reclass)

#save masked fire raster
writeRaster(fire_reclass,filename = "data/spatial_data/fires/fires_forests.tif",format="GTiff",overwrite=TRUE)

# Create a function to check if the cell value is 1
count_ones <- function(x) {
  return(sum(x == 1, na.rm = TRUE))
}

# Use calc to apply the function to each cell of the forest biome mask
num_cells_equal_to_1 <- calc(tree_cover_resample_reclass, fun = count_ones)

# Sum the result to get the total number of cells that are found in a forest biome
total_forest <- sum(num_cells_equal_to_1[], na.rm = TRUE)

# Use calc to apply the function to each cell of the masked wind damage data
total_area_burnt<-cellStats(as(fire_reclass, "Raster"), "sum", na.rm = TRUE)


# Work out the percentage of area of forest biomes affected by wind damage
(total_area_burnt/total_forest)*100


######################################
#4. Insect pests and pathogens########
######################################

#import data
insect_damage_europe_layers<-st_layers("data/spatial_data/insect_damage/defid2.gpkg")

#import point data
insect_damage_points<-st_read("data/spatial_data/insect_damage/defid2.gpkg",layer = "substitute_point")

#insect extra column for impact
insect_damage_points$impact<-1

# Rasterise this data
insect_damage_raster<-st_rasterize(insect_damage_points %>% dplyr::select(impact, geometry))

st_as_raster <- function(rstars){
  rext <- st_bbox(rstars)
  raster(t(rstars[[1]]), xmn = rext[1], xmx = rext[3],
         ymn = rext[2], ymx=rext[4],
         crs = st_crs(rstars)$proj4string)
}

insect_damage_raster2<-st_as_raster(insect_damage_raster)

#set values equal to NA to zero
#reclassify data so that areas with any fire are classed as 1 and areas without are classed as 0
# Get raster values
insect_values <- getValues(insect_damage_raster2)

# Set values of NA to 0
insect_values[is.na(insect_values)] <- 0

# Create a new raster with the modified values
insect_damage_raster_reclass <- setValues(insect_damage_raster2, insect_values)

#reproject so that the raster has the same projection as other disturbances
insect_damage_reproject <- projectRaster(insect_damage_raster_reclass, crs = crs(tree_cover_resample_reclass), method = "ngb",extent=extent(insect_damage_raster_reclass))

#set values equal to NA to zero
#reclassify data so that areas with any fire are classed as 1 and areas without are classed as 0
# Get raster values
insect_values <- getValues(insect_damage_reproject)

# Set values of NA to 0
insect_values[is.na(insect_values)] <- 0

# Create a new raster with the modified values
insect_damage_reproject_reclass <- setValues(insect_damage_reproject, insect_values)

summary(insect_damage_reproject_reclass)

res(tree_cover_resample_reclass)

#resample insect data so the resolution is the same as other datasets
insect_damage_resample<-resample(insect_damage_reproject_reclass, tree_cover_resample_reclass, method = "bilinear")

#set values below or equal to 0 to zero
#reclassify data so that areas with any fire are classed as 1 and areas without are classed as 0
# Get raster values
insect_values <- getValues(insect_damage_resample)

# Set values of NA to 0
insect_values[is.na(insect_values)] <-0
insect_values[insect_values<=0] <-0
insect_values[insect_values>0] <-1

# Create a new raster with the modified values
insect_damage_resample_reclass <- setValues(insect_damage_resample, insect_values)

summary(insect_damage_resample_reclass)

plot(insect_damage_resample_reclass)

#save European insect damage raster
writeRaster(insect_damage_resample_reclass,filename = "data/spatial_data/insect_damage/insect_damage_europe.tif",format="GTiff",overwrite=TRUE)

#do the same with data from the western USA
# Create a list of raster files for bark beetle damage
beetle_list<-grep("^(?!.*_sd).*beetle.*$", 
                  list.files("data/spatial_data/insect_damage/Tree_Mortality_Western_US_1512/data/",full.names = TRUE),
                  perl=TRUE, value=TRUE)

#turn these files into a brick
beetle_brick <- stack(beetle_list)

#sum values of all the rasters
beetle_sum <- calc(beetle_brick, sum)

#plot this for verification
plot(beetle_sum)

#reclassify data so that areas with any beetle damage are classed as 1 and areas without are classed as 0
# Get raster values
beetle_values <- getValues(beetle_sum)

# Set values of NA to 0
beetle_values[is.na(beetle_values)] <-0
beetle_values[beetle_values<=0] <-0
beetle_values[beetle_values>0] <-1

# Create a new raster with the modified values
beetle_sum_reclass <- setValues(beetle_sum, beetle_values)


plot(beetle_sum_reclass)

#reproject this data so it is the same as all other data

beetles_reproject <- projectRaster(beetle_sum_reclass, crs = crs(tree_cover_resample_reclass), method = "ngb",extent=extent(beetle_sum_reclass))


#resample beetle data so the resolution is the same as other datasets
beetles_resample<-resample(beetles_reproject, tree_cover_resample_reclass, method = "bilinear")

#reclassify data so that areas with any beetle damage are classed as 1 and areas without are classed as 0
# Get raster values
beetle_values <- getValues(beetles_resample)

# Set values of NA to 0
beetle_values[is.na(beetle_values)] <-0
beetle_values[beetle_values<=0] <-0
beetle_values[beetle_values>0] <-1

# Create a new raster with the modified values
beetle_sum_reclass <- setValues(beetles_resample, beetle_values)

combined_insects<-beetle_sum_reclass+insect_damage_resample_reclass

plot(combined_insects)

#mask with forest cover data
masked_insects <- mask(combined_insects, tree_cover_resample_reclass)
#plot to check that it makes sense
plot(masked_insects, main="Masked Insects")

writeRaster(masked_insects,filename = "data/spatial_data/insect_damage/insect_damage_forests.tif",format="GTiff",overwrite=TRUE)
