#this script
# 1 - Processes spatial data for different natural disturbances
# 2 - Calculates the proportional area of forest biomes affected by the different disturbances
# 3 - Calculated the proportion of each forest biome affected by different disturbances

#load packages
pacman::p_load(sf,terra,stars,tools,lwgeom,doParallel,foreach,lubridate,plotly,gpkg,pbapply,doSNOW,exactextractr,ncdf4,beepr,progress)


# Detect the number of cores
num_cores <- detectCores() - 1

# Register parallel backend
cl <- makeCluster(num_cores)
registerDoParallel(cl)

####################################
#1- create a mask of forest biomes##
#where there is some tree cover#####
####################################


# Load raster data on tree cover using `terra`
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

#import CRU wind speed data for the year 2001
CRU_data<-nc_open("data/spatial_data/wind/crujra.v2.4.5d.ugrd.2001.365d.noc.nc")
CRU_data2<-nc_open("data/spatial_data/wind/crujra.v2.4.5d.vgrd.2001.365d.noc.nc")

# Extract data on east-west winds
east_west_wind<-ncvar_get(CRU_data,"ugrd")
# Extract data on north-south winds
north_south_wind<-ncvar_get(CRU_data2,"vgrd")

# Remove fill values and replace with NA
fill_value_ew<-ncatt_get(CRU_data, "ugrd", "_FillValue")
east_west_wind[east_west_wind==fill_value_ew$value]<-NA
fill_value_ns<-ncatt_get(CRU_data2, "vgrd", "_FillValue")
north_south_wind[north_south_wind==fill_value_ns$value]<-NA

# Calculate overall wind speed
wind_speed<-sqrt(east_west_wind^2+north_south_wind^2)

# Extract wind speed for first 6 hour period
wind_speed_slice<-wind_speed[, , 1]

# Extract longitude
lon<-ncvar_get(CRU_data,"lon")

# Extract latitude
lat<-ncvar_get(CRU_data,"lat")

# Extract time
t<-ncvar_get(CRU_data,"time")

# Turn this into a raster
r<-rast(t(wind_speed_slice))

# Set the extent of the raster
ext(r) <- ext(min(lon),min(lat),max(lon),max(lat),xy=TRUE)

# Create a list of ncdf files for wind speed taken from Climate Research Unit
wind_list<-grep(list.files("data/spatial_data/wind/"),pattern = ".gz",invert=TRUE,value=TRUE)

# Create and empty raster template to accumulate results
r_new<-ifel(!is.na(r),0,NA)

# Define years and initialize progress bar
years <- 2001:2020
total_time_steps <- 0  # This will track the total number of time steps processed

# Estimate the total number of iterations for the progress bar
for (i in years) {
  wind_files_temp <- grep(wind_list, pattern = i, value = TRUE)
  wind_files_ew_temp <- grep(wind_files_temp, pattern = "ugrd", value = TRUE)
  ew_data <- nc_open(paste("data/spatial_data/wind/", wind_files_ew_temp, sep = ""))
  t <- ncvar_get(ew_data, "time")
  total_time_steps <- total_time_steps + (length(t) - 1)
  nc_close(ew_data)
}

# Initialize the progress bar
pb <- pbapply::startpb(min = 0, max = total_time_steps)

# Loop through all the data from years 2001 to 2020
for (i in 2001:2020){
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
  for (k in 1:n_time){
    # Extract a slice of wind speed data for the current time step
    wind_speed_slice_temp<-wind_speed[, , k]
    # Create a raster for the current time step
    r_temp<-rast(t(wind_speed_slice_temp))
    # Set the extent and CRS of the raster
    ext(r_temp) <- ext(min(lon),min(lat),max(lon),max(lat),xy=TRUE)
    crs(r_temp) <- "EPSG:4326"
    # Initialize r_new on the first iteration
    if (is.null(r_new)) {
      r_new <- r_temp
    } else {
      # Update the main raster by keeping the maximum value for each cell
      sds_temp<-sds(r_new,r_temp)
      r_new<- app(sds_temp, fun = max)
    }
    
    # Update the progress bar
    pbapply::setpb(pb, pbapply::getpb(pb) + 1)
  }
  
  # Close the NetCDF files to free resources
  nc_close(ew_data)
  nc_close(ns_data)
}

# Finish the progress bar
pbapply::closepb(pb)

# Play a sound to alert when processing is finished
beepr::beep(3)

# Flip the coordinates of the raster dataset
r2<-terra::flip(r_new,direction="vertical")

# Plot results to check that they make sense
plot(r2)

#save the processed raster file
writeRaster(r2,filename = "data/spatial_data/wind/max_wind_speed_2001-2020.tif",overwrite=TRUE)

###################################
#1.2 - forest mask#################
###################################

# Open wind speed raster
wind_speed_max <- rast("data/spatial_data/wind/max_wind_speed_2001-2020.tif")
# Open forest cover raster
tree_cover_resample_reclass<-rast("data/spatial_data/forest_cover/forest_cover_half_deg.tif")

# Reclassify the wind speed raster using 13 m/s 
# as a threshold for when damage is caused to forests - (what is the ref for this?)
rclmat <- matrix(c(0, 13, 0, 13, 50, 1), ncol = 3, byrow = TRUE)
wind_speed_max_damage <- classify(wind_speed_max, rclmat)
plot(wind_speed_max_damage, main="Wind Speed Max Damage")

# Resample the wind damage raster to match the resolution and extent of the tree cover raster
wind_speed_resampled <- resample(wind_speed_max_damage, tree_cover_resample_reclass, method = "near")

# Mask the wind damage raster with the tree cover raster to keep only areas with tree cover
masked_wind_damage <- mask(wind_speed_resampled, tree_cover_resample_reclass)

plot(masked_wind_damage)

# Save the masked wind damage raster to a GeoTIFF file
writeRaster(masked_wind_damage, filename = "data/spatial_data/wind/wind_damage_2001-2020_forest.tif", overwrite = TRUE)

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

# Create a slice of the SPEI data for January 2001
spei_slice_reclass<-spei_6_reclass[, , 1201]

#turn this into a raster
r_spei_reclass<-rast(t(spei_slice_reclass))

# Set the extent and CRS of the raster
ext(r_spei_reclass) <- ext(min(lon_spei),max(lon_spei), min(lat_spei), max(lat_spei))
crs(r_spei_reclass) <- "EPSG:4326"

# Create a progress bar
total_iter <- length(t_spei) - 1189
pb <- txtProgressBar(min = 0, max = total_iter, style = 3)

#create a loop to identify areas that have had a SPEI value of <-2 or >2 in the period 2001 - 2020
for (i in 1202:length(t_spei)){
  #create slide for corresponding month
  spei_slice_temp<-spei_6_reclass[, , i]
  #create a raster for this
  r_spei_temp<-rast(t(spei_slice_temp))
  # Set the extent and CRS of the raster
  ext(r_spei_temp) <- ext(min(lon_spei),max(lon_spei), min(lat_spei), max(lat_spei))
  crs(r_spei_temp) <- "EPSG:4326"
  #calculate maximum value for a given cell
  # Update the main raster by keeping the maximum value for each cell
  sds_temp<-sds(r_spei_reclass,r_spei_temp)
  r_spei_reclass<- app(sds_temp, fun = max)
  #update progress bar
  iter <- i - 238
  setTxtProgressBar(pb, iter)
}

# Close the progress bar
close(pb)

# Play a sound when the loop finishes
beepr::beep(sound = 3)

#flip coordinates
r_spei_reclass_2<-terra::flip(r_spei_reclass,direction="vertical")

#plot to check that it makes sense
plot(r_spei_reclass_2)

#save the raster output
writeRaster(r_spei_reclass_2,"data/spatial_data/spei/precipitation_extremes_2001_2020.tif",format="GTiff")

################################
#2.2 - forest mask##############
################################

# Mask spei raster with forest biome data
masked_spei_reclass <- mask(r_spei_reclass_2, tree_cover_resample_reclass)
#plot to check that resulting raster makes sense
plot(masked_spei_reclass)

#save masked wind damage raster
writeRaster(masked_spei_reclass,filename = "data/spatial_data/spei/precipitation_extremes_2001_2020_forest.tif")

############################################
#3 - Fire#################################
############################################

############################################
#3.1 - Data processing######################
############################################


# Define files to process
file_list <- list.files("data/spatial_data/fires/Phil_tests/Phil_tests/test_data/tiles_test", full.names = TRUE)

# Define forest cover raster to use for resampling
tree_cover_resample_reclass <- rast("data/spatial_data/forest_cover/forest_cover_half_deg.tif")

# Define a reclassification matrix
# All values >2020 become 0, those between 2001 and 2020 become 1
rclmat <- matrix(c(1, 20, 1,   # Values 1-20 become 1
                   20.1, 23, NA), # Values 20.1-23 become 0
                 ncol = 3, byrow = TRUE)

# Function to reclassify, resample, and save a raster
process_and_save_raster <- function(file_path, target_raster, reclass_matrix, output_folder) {
  tryCatch({
    # Load the raster
    raster_data <- rast(file_path)
    
    # Reclassify raster values
    reclassified_raster <- terra::classify(raster_data, reclass_matrix, include.lowest = TRUE)
    
    # Resample raster to match the target raster
    resampled_raster <- terra::resample(reclassified_raster, target_raster, method = "max", threads = TRUE)
    
    #trim the fire data to remove NA data
    #trimmed_fires<-terra::trim(resampled_raster)
    
    #crop tree cover data so that it is the same extent as the fire data
    cropped_tree_cover<-crop(tree_cover_resample_reclass,resampled_raster)
    
    #set nan values to NA
    cropped_tree_cover[is.nan(cropped_tree_cover)]<-NA
    
    #mask fire data with tree cover data
    fire_tree_cover_mask<-terra::mask(resampled_raster, cropped_tree_cover, threads = TRUE)
    
    # Define output file path
    output_file <- file.path(output_folder, paste0(tools::file_path_sans_ext(basename(file_path)), "_processed.tif"))
    
    # Save the processed raster to the output folder
    writeRaster(fire_tree_cover_mask, output_file, overwrite = TRUE)
    
    message(paste("Saved:", output_file))  # Inform user of saved file
    return(resampled_raster)  # Return the processed raster
  }, error = function(e) {
    message(paste("Error processing:", file_path, ":", e$message))
    return(NULL)  # Return NULL if there's an error
  })
}

# Create an output folder if it doesn't already exist
output_folder <- "data/spatial_data/processed_rasters"
if (!dir.exists(output_folder)) {
  dir.create(output_folder, recursive = TRUE)
}

# Set up a progress bar
pb <- progress_bar$new(
  format = "Processing [:bar] :percent in :elapsedfull",
  total = length(file_list), clear = FALSE, width = 60
)

processed_rasters<-list()

# Loop through files, process, save them, and update the progress bar
for (i in seq_along(file_list)) {
  processed_rasters[[i]] <- process_and_save_raster(file_list[i], tree_cover_resample_reclass, rclmat, output_folder)
  pb$tick()  # Update progress bar
  gc() #garbage collection
}


# Define files to process
processed_list <- list.files("data/spatial_data/processed_rasters/", full.names = TRUE)

# Preprocess rasters
processed_rasters <- lapply(processed_list, function(file) {
  raster_data <- rast(file)
  reclassified_raster <- classify(raster_data, rclmat, include.lowest = TRUE)
  aligned_raster <- resample(reclassified_raster, tree_cover_resample_reclass, method = "near", threads = TRUE)
  return(aligned_raster)
})

# Create a mosaic while ignoring NA values
mosaic_raster <- do.call(terra::mosaic, c(processed_rasters, list(fun = "max")))

# Identify NA cells
na_mask <- is.na(mosaic_raster)

# Apply focal function to fill gaps (only to NA cells)
focal_result <- focal(mosaic_raster, w = matrix(1, 3, 3), fun = max, na.policy = "only", na.rm = TRUE)


# Combine the results: Replace NA cells in the original raster with focal results
mosaic_raster_filled <- cover(mosaic_raster, terra::mask(focal_result, na_mask))

# Plot to verify
plot(mosaic_raster_filled, main = "Mosaic Raster with NA Gaps Filled")

#this result is not right - the resolution seems to be off

# Save the mosaic raster to disk
writeRaster(mosaic_raster_filled, "data/spatial_data/fires/combined_mosaic_fire_data.tif", overwrite = TRUE)

fire_mosaic<-rast("data/spatial_data/fires/combined_mosaic_fire_data.tif")

plot(mosaic_raster_filled)



###########################################
#test for inti#############################
###########################################

# Define files to process
file_list <- list.files("data/spatial_data/fires/from_inti_2/tiles_all_25000_overlap_2200/test/", full.names = TRUE)

#select the first 21 files for testing
file_list_test<-file_list[1:21]

# Define forest cover raster to use for resampling
tree_cover_resample_reclass <- rast("data/spatial_data/forest_cover/forest_cover_half_deg.tif")

# Define a reclassification matrix
# All values >2020 become 0, those between 2001 and 2020 become 1
rclmat <- matrix(c(1, 20, 1,   # Values 1-20 become 1
                   20.1, 23, NA), # Values 20.1-23 become 0
                 ncol = 3, byrow = TRUE)

# Function to reclassify, resample, and save a raster
process_and_save_raster <- function(file_path, target_raster, reclass_matrix, output_folder) {
  tryCatch({
    # Load the raster
    raster_data <- rast(file_path)
    
    # Reclassify raster values
    reclassified_raster <- terra::classify(raster_data, reclass_matrix, include.lowest = TRUE)
    
    # Resample raster to match the target raster
    resampled_raster <- terra::resample(reclassified_raster, target_raster, method = "max", threads = TRUE)
    
    #crop tree cover data so that it is the same extent as the fire data
    cropped_tree_cover<-crop(tree_cover_resample_reclass,resampled_raster)
    
    #set nan values to NA
    cropped_tree_cover[is.nan(cropped_tree_cover)]<-NA
    
    #mask fire data with tree cover data
    fire_tree_cover_mask<-terra::mask(resampled_raster, cropped_tree_cover, threads = TRUE)
    
    # Define output file path
    output_file <- file.path(output_folder, paste0(tools::file_path_sans_ext(basename(file_path)), "_processed.tif"))
    
    # Save the processed raster to the output folder
    writeRaster(resampled_raster, output_file, overwrite = TRUE)
    
    message(paste("Saved:", output_file))  # Inform user of saved file
    return(resampled_raster)  # Return the processed raster
  }, error = function(e) {
    message(paste("Error processing:", file_path, ":", e$message))
    return(NULL)  # Return NULL if there's an error
  })
}

# Create an output folder if it doesn't already exist
output_folder <- "data/spatial_data/fires/processed_rasters"
if (!dir.exists(output_folder)) {
  dir.create(output_folder, recursive = TRUE)
}

# Set up a progress bar
pb <- progress_bar$new(
  format = "Processing [:bar] :percent in :elapsedfull",
  total = length(file_list), clear = FALSE, width = 60
)

processed_rasters<-list()

# Loop through files, process, save them, and update the progress bar
for (i in seq_along(file_list_test)) {
  processed_rasters[[i]] <- process_and_save_raster(file_list_test[i], tree_cover_resample_reclass, rclmat, output_folder)
  pb$tick()  # Update progress bar
  gc() #garbage collection
}


# Define files to process
processed_list <- list.files("data/spatial_data/fires/processed_rasters", full.names = TRUE)

# Preprocess rasters
processed_rasters <- lapply(processed_list, function(file) {
  raster_data <- rast(file)
  
  cropped_tree_cover<-crop(tree_cover_resample_reclass,raster_data)
  #set nan values to NA
  cropped_tree_cover[is.nan(cropped_tree_cover)]<-NA
  
  #mask fire data with tree cover data
  fire_tree_cover_mask<-terra::mask(raster_data, cropped_tree_cover, threads = TRUE)
  
  reclassified_raster <- classify(raster_data, rclmat, include.lowest = TRUE)
  aligned_raster <- resample(reclassified_raster, tree_cover_resample_reclass, method = "near", threads = TRUE)
  return(aligned_raster)
})


raster_data <- rast("data/spatial_data/fires/processed_rasters/SEA-AUS_fire_forest_loss_2001-23_annual_01_02_processed.tif")

#crop tree cover data so that it is the same extent as the fire data
cropped_tree_cover<-crop(tree_cover_resample_reclass,raster_data)
#set nan values to NA
cropped_tree_cover[is.nan(cropped_tree_cover)]<-NA

#mask fire data with tree cover data
fire_tree_cover_mask<-terra::mask(raster_data, cropped_tree_cover, threads = TRUE)

reclassified_raster <- classify(raster_data, rclmat, include.lowest = TRUE)
aligned_raster <- resample(reclassified_raster, tree_cover_resample_reclass, method = "near", threads = TRUE)

# Create a mosaic while ignoring NA values
mosaic_raster <- do.call(terra::mosaic, c(processed_rasters, list(fun = "max")))

# Identify NA cells
na_mask <- is.na(mosaic_raster)

plot(mosaic_raster)

# Apply focal function to fill gaps (only to NA cells)
focal_result <- focal(mosaic_raster, w = matrix(1, 3, 3), fun = max, na.policy = "only", na.rm = TRUE)


# Combine the results: Replace NA cells in the original raster with focal results
mosaic_raster_filled <- cover(mosaic_raster, terra::mask(focal_result, na_mask))

# Plot to verify
plot(mosaic_raster_filled, main = "Mosaic Raster with NA Gaps Filled")

#this result is not right - the resolution seems to be off

# Save the mosaic raster to disk
writeRaster(mosaic_raster_filled, "data/spatial_data/fires/combined_mosaic_fire_data.tif", overwrite = TRUE)

fire_mosaic<-rast("data/spatial_data/fires/combined_mosaic_fire_data.tif")

plot(mosaic_raster_filled)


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

#combine the US and European rasters
combined_insects<-terra::mosaic(beetle_sum_reclass,insect_damage_resample_forest,fun="sum")

#mask with forest cover data
masked_insects <- terra::mask(combined_insects, tree_cover_resample_reclass)

writeRaster(masked_insects,filename = "data/spatial_data/insect_damage/insect_damage_forests_global.tif",overwrite=TRUE)
