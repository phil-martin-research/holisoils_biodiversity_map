# Purposes of this script
# 1 - Reclassifies rasters to only include those that lost forest between 2001 and 2020
# 2 - Reduces resolution of data to match that over other analyses
# 3 - Create a mosaic of all the rasters
# 4 - Mask the data with raster of forest cover
# 5 - Save the resulting raster file

#load packages
pacman::p_load(sf,terra,stars,tools,lwgeom,doParallel,foreach,lubridate,plotly,gpkg,pbapply,doSNOW,exactextractr,ncdf4,beepr,progress)

# Detect the number of cores
num_cores <- detectCores() - 1

# Register parallel backend
cl <- makeCluster(num_cores)
registerDoParallel(cl)

# Define files to process
file_list <- list.files("data/spatial_data/fires/GFW_fires/", pattern = "fire_forest_loss_2001-23",full.names = TRUE)

# Define forest cover raster to use for resampling
tree_cover_resample_reclass<-rast("data/spatial_data/forest_cover/forest_cover_half_deg.tif")


# Define a reclassification matrix
# all values >2020 become 0, those between 2001 and 2020 become 1
rclmat <- matrix(c(1, 20, 1,
                   20.1, 23, 0),ncol=3, byrow=TRUE)

# Function to reclassify and resample a raster
process_raster <- function(file_path, target_raster, reclass_matrix) {
  # Load the raster
  raster_data <- rast(file_path)
  
  # Reclassify raster values
  reclassified_raster <- classify(raster_data, reclass_matrix, include.lowest = TRUE)
  
  # Resample raster to match the target raster
  resampled_raster <- resample(reclassified_raster, target_raster, method = "max", threads = TRUE)
  
  return(resampled_raster)
}

# Set up a progress bar
pb <- progress_bar$new(
  format = "Processing [:bar] :percent in :elapsedfull",
  total = length(file_list), clear = FALSE, width = 60
)

# Initialize a list to store processed rasters
processed_rasters <- list()

# Loop through files and process them
for (i in 1:5) {
  # Process each raster and store it in the list
  processed_rasters[[i]] <- process_raster(file_list[i], tree_cover_resample_reclass, rclmat)
  
  # Update progress bar
  pb$tick()
}

# Combine the resulting rasters using mosaic
mosaic_raster <- do.call(mosaic, c(processed_rasters, list(fun = "max")))

# Plot the final mosaic raster to check
plot(mosaic_raster, main = "Mosaic of Processed Fire Data")

# Save the mosaic raster to disk
writeRaster(mosaic_raster, "data/spatial_data/fires/combined_mosaic_fire_data.tif", format = "GTiff", overwrite = TRUE)
