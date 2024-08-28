#this script
# 1 - Processes spatial data for different natural disturbances
# 2 - Calculates the proportional area of forest biomes affected by the different disturbances
# 3 - Calculated the proportion of each forest biome affected by different disturbances

#load packages
pacman::p_load(sf, terra, stars, tools, lwgeom, doParallel, foreach,lubridate,plotly,gpkg,pbapply,doSNOW,exactextractr)

# Detect the number of cores
num_cores <- detectCores() - 1

# Register parallel backend
cl <- makeCluster(num_cores)
registerDoParallel(cl)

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

# Load raster data using `terra`
decid_broadleaf <- rast("data/spatial_data/forest_cover/consensus_full_class_decid_broadleaf.tif")
evergreen_broadleaf <- rast("data/spatial_data/forest_cover/consensus_full_class_evergreen_broadleaf.tif")
needleleaf <- rast("data/spatial_data/forest_cover/consensus_full_class_needleleaf.tif")

# Combine tree cover rasters
tree_cover<-decid_broadleaf+evergreen_broadleaf+needleleaf

# Reclassify the tree cover raster so that values of <30 equal 0 and those >30 equal 1
tree_cover_reclassified <- classify(tree_cover, matrix(c(0,30,0,30,Inf,1),ncol = 3,byrow=TRUE), include.lowest=TRUE)

plot(tree_cover_reclassified)

summary(tree_cover_reclassified)

# Open wind speed raster
wind_speed_max <- rast("data/spatial_data/wind/max_wind_speed.tif")

# Resample tree cover data so the resolution is 0.5 degrees, 
# the same a other data to be used in analyses
tree_cover_resampled<-terra::resample(tree_cover_reclassified, wind_speed_max, method = "bilinear",threads = TRUE)

plot(tree_cover_resampled)

# Reclassify the tree cover raster so that values of <0.1 equal 0 and those >0.1 equal 1
tree_cover_final <- classify(tree_cover_resampled, matrix(c(0,0.1,0,0.1,1,1),ncol = 3,byrow=TRUE),include.lowest=TRUE)

# Plot the result to verify
plot(tree_cover_final)

#save this result
writeRaster(tree_cover_final,"data/spatial_data/forest_cover/forest_cover_half_deg.tif",overwrite=TRUE)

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

# Import polygon data
insect_damage_polygons <- st_read("data/spatial_data/insect_damage/defid2.gpkg", layer = "exact_polygons")

# Open forest cover raster
tree_cover_resample_reclass<-rast("data/spatial_data/forest_cover/forest_cover_half_deg.tif")

# Add the impact column
insect_damage_polygons$impact <- 1

# Filter data so that we only use one day where there isn't much data as a test
insect_damage_test <- insect_damage_polygons %>%
  filter(survey_date>"2000-01-01")

# Fix invalid geometries and filter out any remaining invalid ones
insect_damage_test <- st_make_valid(insect_damage_test)
insect_damage_test <- insect_damage_test[st_is_valid(insect_damage_test), ]

# Split data into chunks for parallel processing
split_polygons <- split(insect_damage_test, cut(seq(1, nrow(insect_damage_test)), num_cores, labels = FALSE))

# Further split each chunk into smaller sub-chunks
split_polygons_fine <- lapply(split_polygons, function(chunk) {
  # Split each chunk into smaller sub-chunks
  split(chunk, cut(seq(1, nrow(chunk)), ceiling(nrow(chunk) / (num_cores * 10)), labels = FALSE))
})

# Flatten the list of lists into a single list of sub-chunks
flat_split_polygons <- do.call(c, split_polygons_fine)

# Define a function to process each chunk
process_chunk <- function(chunk, index) {
  # Error handling block
  tryCatch({
    # Dissolve geometries
    dissolved <- st_union(chunk)
    
    # Create a data frame with the dissolved geometry and the impact value
    dissolved_df <- st_sf(impact = 1, geometry = dissolved)
    
    # Convert to SpatVector for terra
    dissolved_vect <- vect(dissolved_df)
    
    # Create a raster template with appropriate resolution and extent
    template_raster <- rast(
      nrows = 1000, ncols = 1000, 
      xmin = st_bbox(dissolved)[1], xmax = st_bbox(dissolved)[3], 
      ymin = st_bbox(dissolved)[2], ymax = st_bbox(dissolved)[4], 
      crs = st_crs(dissolved)$wkt
    )
    
    # Rasterize the dissolved geometries
    rasterized <- rasterize(dissolved_vect, template_raster, field = "impact", fun = 'sum')
    
    # Save the raster to a temporary file
    temp_file <- paste0("temp_raster_", index, ".tif")
    writeRaster(rasterized, filename = temp_file, overwrite = TRUE)
    
    return(temp_file)
  }, error = function(e) {
    message("Error in processing chunk ", index, ": ", e)
    return(NA) # Return NA if an error occurs
  })
}

# Parallel processing using foreach

registerDoSNOW(cl)
iterations<-length(split_polygons)
pb <- txtProgressBar(max = iterations, style = 3)
progress <- function(n) setTxtProgressBar(pb, n)
opts <- list(progress = progress)

raster_files <- foreach(i = 1:length(split_polygons), .packages = c('sf', 'terra')) %dopar% {
  process_chunk(split_polygons[[i]], i)
}

close(pb)


#chatGPT code here

# Define a function to process each chunk
process_chunk <- function(chunk, index) {
  tryCatch({
    # Dissolve geometries
    dissolved <- st_union(chunk)
    
    # Create a data frame with the dissolved geometry and the impact value
    dissolved_df <- st_sf(impact = 1, geometry = dissolved)
    
    # Convert to SpatVector for terra
    dissolved_vect <- vect(dissolved_df)
    
    # Create a raster template with appropriate resolution and extent
    template_raster <- rast(
      nrows = 1000, ncols = 1000, 
      xmin = st_bbox(dissolved)[1], xmax = st_bbox(dissolved)[3], 
      ymin = st_bbox(dissolved)[2], ymax = st_bbox(dissolved)[4], 
      crs = st_crs(dissolved)$wkt
    )
    
    # Rasterize the dissolved geometries
    rasterized <- rasterize(dissolved_vect, template_raster, field = "impact", fun = 'sum')
    
    # Save the raster to a temporary file
    temp_file <- paste0("temp_raster_", index, ".tif")
    writeRaster(rasterized, filename = temp_file, overwrite = TRUE)
    
    return(temp_file)
  }, error = function(e) {
    message("Error in processing chunk ", index, ": ", e)
    return(NA) # Return NA if an error occurs
  })
}

# Register the parallel backend
cl <- makeCluster(num_cores)
registerDoSNOW(cl)

# Set up the progress bar
iterations <- length(flat_split_polygons)
pb <- txtProgressBar(max = iterations, style = 3)
progress <- function(n) setTxtProgressBar(pb, n)
opts <- list(progress = progress)

# Parallel processing using foreach with progress bar
raster_files <- foreach(i = 1:iterations, .packages = c('sf', 'terra'), .options.snow = opts) %dopar% {
  process_chunk(flat_split_polygons[[i]], i)
}

# Stop the cluster and close the progress bar
close(pb)
stopCluster(cl)


# Filter out NA values from raster files
raster_files <- raster_files[!is.na(raster_files)]

# Ensure all raster files are valid and load them
raster_list <- pblapply(raster_files, function(file) {
  if (file.exists(file)) {
    return(rast(file))
  } else {
    message("File not found: ", file)
    return(NULL)
  }
})


# Step 1: Define a target resolution and CRS based on your template raster
target_resolution <- c(0.5, 0.5) # adjust as needed
target_crs <- crs(tree_cover_resample_reclass) # use the CRS of your reference raster

# Step 2: Create a template raster using the extent of one of your rasters
template_raster <- rast(
  ext(-7,30,41,70), 
  resolution = target_resolution,
  crs = target_crs
)

test_resample<-terra::resample(raster_list[[1]], template_raster, method = "max")

plot(test_resample)


exact_test<-exact_resample(raster_list[[1]], tree_cover_resample_reclass, fun = "max")

# Step 3: Resample all rasters in the list to match the template raster
raster_list_resampled <- pblapply(raster_list, function(raster) {
  # Project the raster to the target CRS if necessary
  if (!identical(crs(raster), target_crs)) {
    raster <- project(raster, target_crs)
  }
  
  # Resample the raster to match the template raster
  resampled_raster <- exact_resample(raster, tree_cover_resample_reclass, fun = "max")
  
  return(resampled_raster)
})

# Step 4: Incremental merging with progress bar and intermediate saving
if (length(raster_list_resampled) > 0 && all(sapply(raster_list_resampled, inherits, "SpatRaster"))) {
  combined_raster <- raster_list_resampled[[1]]
  
  # Initialize progress bar
  pb <- txtProgressBar(min = 1, max = length(raster_list_resampled) - 1, style = 3)
  
  for (i in 2:length(raster_list_resampled)) {
    combined_raster <- tryCatch({
      temp_raster <- terra::merge(combined_raster, raster_list_resampled[[i]])
      
      # Write the intermediate combined raster to disk to free up memory
      temp_file <- paste0("temp_combined_raster_", i, ".tif")
      writeRaster(temp_raster, temp_file, overwrite = TRUE)
      
      # Read back the saved raster to continue merging
      rast(temp_file)
    }, error = function(e) {
      message("Error merging raster ", i, ": ", e)
      return(combined_raster)
    })
    
    # Update progress bar
    setTxtProgressBar(pb, i - 1)
  }
  
  # Close progress bar
  close(pb)
  
  # Save the final combined raster to disk
  final_file <- "final_combined_insect_damage_raster.tif"
  writeRaster(combined_raster, final_file, overwrite = TRUE)
  
  # Step 5: Plot the combined raster to check
  plot(combined_raster, main = "Combined Insect Damage Raster")
} else {
  message("No valid rasters to combine or some list elements are not SpatRasters.")
}


summary(raster_list_resampled)

summary(combined_raster)

#crop forest data so that the extent is the same as the data for insect damage
tree_cover_EU_crop<-terra::crop(tree_cover_resample_reclass,combined_raster)

#resample insect data so the resolution is the same as other datasets
insect_damage_resample<-terra::resample(combined_raster, tree_cover_resample_reclass, method = "max",threads=TRUE)

#crop insect data so that it only includes forest areas
insect_damage_resample_forest<-terra::mask(insect_damage_resample,tree_cover_resample_reclass)

#save European insect damage raster
writeRaster(insect_damage_resample_forest,filename = "data/spatial_data/insect_damage/insect_damage_europe_forests.tif",overwrite=TRUE)

#do the same with data from the western USA
# Create a list of raster files for bark beetle damage
beetle_list<-grep("^(?!.*_sd).*beetle.*$", 
                  list.files("data/spatial_data/insect_damage/Tree_Mortality_Western_US_1512/data/",full.names = TRUE),
                  perl=TRUE, value=TRUE)

#turn these files into a brick
beetle_brick <- raster::stack(beetle_list)

#sum values of all the rasters
beetle_sum <- raster::calc(beetle_brick, sum)

#plot this for verification
plot(beetle_sum)

#reclassify data so that areas with any beetle damage are classed as 1 and areas without are classed as 0
# Get raster values
beetle_values <- raster::getValues(beetle_sum)

# Set values of NA to 0
beetle_values[is.na(beetle_values)] <-0
beetle_values[beetle_values<=0] <-0
beetle_values[beetle_values>0] <-1

# Create a new raster with the modified values
beetle_sum_reclass <- raster::setValues(beetle_sum, beetle_values)


plot(beetle_sum_reclass)

#reproject this data so it is the same as all other data
beetles_reproject <- raster::projectRaster(beetle_sum_reclass, crs = crs(tree_cover_resample_reclass), method = "ngb",extent=extent(tree_cover_resample_reclass))

#convert to a SpatialRaster layer
beetles_reproject_rast<-terra::rast(beetles_reproject)

#resample beetle data so the resolution is the same as other datasets
beetles_reproject_resample<-terra::resample(beetles_reproject_rast, tree_cover_resample_reclass, method = "max")

#reclassify data so that areas with any beetle damage are classed as 1 and areas without are classed as 0
# Get raster values
beetle_values <- terra::values(beetles_reproject_resample)

# Set values of NA to 0
beetle_values[is.na(beetle_values)] <-0
beetle_values[beetle_values<=0] <-0
beetle_values[beetle_values>0] <-1

# Create a new raster with the modified values
beetle_sum_reclass <- terra::setValues(beetles_reproject_resample, beetle_values)

summary(beetle_sum_reclass)


#combine the US and European rasters
combined_insects<-terra::mosaic(beetle_sum_reclass,insect_damage_resample_forest,fun="sum")

plot(combined_insects)

#mask with forest cover data
masked_insects <- terra::mask(combined_insects, tree_cover_resample_reclass)
#plot to check that it makes sense
plot(masked_insects, main="Masked Insects")

writeRaster(masked_insects,filename = "data/spatial_data/insect_damage/insect_damage_forests.tif",overwrite=TRUE)
