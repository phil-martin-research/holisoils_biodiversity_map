# Geographic biases in studies of forest disturbance effects on soil fauna
#

pacman::p_load(tidyverse,sf,terra,rnaturaleach,pathwork)

###########################################################################
# 1. User settings############################################################
#############################################################################

site_file <- "data/extracted/sites_2024_03_27.csv"
ecoregion_file <- "data/spatial_data/ecoregions/Ecoregions2017.shp"

disturbance_files <- c(
  "Fire" = "data/spatial_data/fires/combined_mosaic_fire_data.tif",
  "Pest or pathogen" = "data/spatial_data/insect_damage/insect_damage_forests_global.tif",
  "Precipitation change" = "data/spatial_data/spei/precipitation_change_forest.tif",
  "Windthrow" = "data/spatial_data/wind/wind_damage_forest_cover.tif"
)

output_data <- "data/biome_disturbance_summary.csv"
output_figure <- "figures/for_paper/map_bar_plot.png"

# Sites less than this many degrees apart are combined for display on the maps.
map_bin_size_degrees <- 4

disturbance_levels <- names(disturbance_files)

disturbance_colours <- c(
  "Fire" = "#ff615d",
  "Pest or pathogen" = "#ffac1e",
  "Precipitation change" = "#3f76f2",
  "Windthrow" = "#9a6cff"
)

forest_biomes <- c(
  "Tropical & Subtropical Moist Broadleaf Forests",
  "Mediterranean Forests, Woodlands & Scrub",
  "Temperate Grasslands, Savannas & Shrublands",
  "Boreal Forests/Taiga",
  "Temperate Conifer Forests",
  "Temperate Broadleaf & Mixed Forests",
  "Tropical & Subtropical Grasslands, Savannas & Shrublands",
  "Tropical & Subtropical Dry Broadleaf Forests",
  "Tropical & Subtropical Coniferous Forests"
)

biome_labels <- c(
  "Tropical & Subtropical Moist Broadleaf Forests" = "Tropical moist forest",
  "Mediterranean Forests, Woodlands & Scrub" = "Mediterranean forest",
  "Temperate Grasslands, Savannas & Shrublands" = "Temperate savanna/shrubland",
  "Boreal Forests/Taiga" = "Boreal forest",
  "Temperate Broadleaf & Mixed Forests" = "Temperate broadleaf forest",
  "Temperate Conifer Forests" = "Temperate coniferous forest",
  "Tropical & Subtropical Grasslands, Savannas & Shrublands" = "Tropical savanna/shrubland",
  "Tropical & Subtropical Dry Broadleaf Forests" = "Tropical dry forest",
  "Tropical & Subtropical Coniferous Forests" = "Tropical coniferous forest"
)

# This order is reversed below so that boreal forests appear at the top.
biome_order_north_to_south <- c(
  "Boreal forest",
  "Temperate coniferous forest",
  "Temperate broadleaf forest",
  "Temperate savanna/shrubland",
  "Mediterranean forest",
  "Tropical dry forest",
  "Tropical moist forest",
  "Tropical coniferous forest",
  "Tropical savanna/shrubland"
)

# Create output folders if they do not already exist.
dir.create(dirname(output_data), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(output_figure), recursive = TRUE, showWarnings = FALSE)


############################################################################
# 2. Helper functions
############################################################################

check_files_exist <- function(paths) {
  missing_files <- paths[!file.exists(paths)]
  
  if (length(missing_files) > 0) {
    stop(
      "The following input files could not be found:\n",
      paste0("  - ", missing_files, collapse = "\n"),
      call. = FALSE
    )
  }
}

check_columns <- function(data, required_columns, data_name = "data") {
  missing_columns <- setdiff(required_columns, names(data))
  
  if (length(missing_columns) > 0) {
    stop(
      data_name, " is missing the following columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
}

# Convert degrees, minutes and seconds to decimal degrees.
# This also handles negative degree values correctly.
dms_to_decimal <- function(degrees, minutes, seconds) {
  minutes <- replace_na(minutes, 0)
  seconds <- replace_na(seconds, 0)
  sign_value <- if_else(degrees < 0, -1, 1)
  
  sign_value * (abs(degrees) + minutes / 60 + seconds / 3600)
}

load_and_prepare_sites <- function(path) {
  sites <- read_csv(path, show_col_types = FALSE)
  
  required_columns <- c(
    "Lat_dec_deg", "Lon_dec_deg",
    "Latitude_deg", "Latitude_min", "Latitude_sec",
    "Longitude_deg", "Longitude_min", "Longitude_sec",
    "fire", "precip_inc", "drought", "windthrow",
    "pathogen", "insect_pest"
  )
  
  check_columns(sites, required_columns, basename(path))
  
  sites |>
    mutate(
      latitude = coalesce(
        Lat_dec_deg,
        dms_to_decimal(Latitude_deg, Latitude_min, Latitude_sec)
      ),
      longitude = coalesce(
        Lon_dec_deg,
        dms_to_decimal(Longitude_deg, Longitude_min, Longitude_sec)
      ),
      # This preserves the priority used in the original script.
      # A site with more than one disturbance is assigned to the first match.
      disturbance = case_when(
        coalesce(fire, FALSE) ~ "Fire",
        coalesce(precip_inc, FALSE) | coalesce(drought, FALSE) ~
          "Precipitation change",
        coalesce(windthrow, FALSE) ~ "Windthrow",
        coalesce(pathogen, FALSE) | coalesce(insect_pest, FALSE) ~
          "Pest or pathogen",
        TRUE ~ NA_character_
      )
    )
}

# Convert a single-layer binary raster to a data frame for plotting.
raster_presence_to_df <- function(path, disturbance_name) {
  disturbance_raster <- rast(path)
  
  if (nlyr(disturbance_raster) != 1) {
    stop(
      basename(path), " has ", nlyr(disturbance_raster),
      " layers; one binary layer was expected.",
      call. = FALSE
    )
  }
  
  names(disturbance_raster) <- "presence"
  
  as.data.frame(disturbance_raster, xy = TRUE, na.rm = TRUE) |>
    filter(presence == 1) |>
    transmute(
      x,
      y,
      disturbance = disturbance_name
    )
}

# Calculate the actual area of disturbed raster cells within each ecoregion.
# This is preferable to assigning the same area to every 0.5-degree grid cell,
# because geographic grid-cell area decreases towards the poles.
extract_disturbed_area <- function(path, disturbance_name, ecoregions) {
  disturbance_raster <- rast(path)
  
  if (nlyr(disturbance_raster) != 1) {
    stop(
      basename(path), " has ", nlyr(disturbance_raster),
      " layers; one binary layer was expected.",
      call. = FALSE
    )
  }
  
  # Retain only cells where the disturbance is present.
  presence <- ifel(disturbance_raster == 1, 1, NA)
  
  # Calculate the true area of each cell in km2.
  disturbed_area <- cellSize(disturbance_raster, unit = "km") * presence
  names(disturbed_area) <- "area_km2"
  
  # Transform polygons to the CRS of this raster rather than reprojecting
  # the categorical raster.
  ecoregions_for_raster <- ecoregions |>
    st_transform(crs(disturbance_raster)) |>
    vect()
  
  extracted_area <- terra::extract(
    disturbed_area,
    ecoregions_for_raster,
    fun = sum,
    na.rm = TRUE
  )
  
  ecoregion_attributes <- as.data.frame(ecoregions_for_raster) |>
    select(ECO_NAME, BIOME_NAME)
  
  bind_cols(
    ecoregion_attributes,
    total_area_km2 = extracted_area$area_km2
  ) |>
    mutate(
      disturbance = disturbance_name,
      total_area_km2 = replace_na(total_area_km2, 0)
    )
}


############################################################################
# 3. Load and prepare inputs###############################################
###########################################################################

check_files_exist(c(
  site_file,
  ecoregion_file,
  unname(disturbance_files)
))

sites <- load_and_prepare_sites(site_file)

ecoregions <- st_read(ecoregion_file, quiet = TRUE) |>
  st_make_valid()

check_columns(
  ecoregions,
  c("ECO_NAME", "BIOME_NAME"),
  basename(ecoregion_file)
)

forest_ecoregions <- ecoregions |>
  filter(BIOME_NAME %in% forest_biomes)

world <- ne_countries(scale = "small", returnclass = "sf")


###########################################################################
# 4. Prepare map data######################################################
###########################################################################

# Combine exact duplicate coordinates, then aggregate nearby sites into
# 4-degree display cells. The mean coordinates position each plotted point.
map_sites <- sites |>
  filter(
    !is.na(latitude),
    !is.na(longitude),
    !is.na(disturbance)
  ) |>
  distinct(latitude, longitude, disturbance) |>
  mutate(
    latitude_bin = round(latitude / map_bin_size_degrees) *
      map_bin_size_degrees,
    longitude_bin = round(longitude / map_bin_size_degrees) *
      map_bin_size_degrees
  ) |>
  group_by(latitude_bin, longitude_bin, disturbance) |>
  summarise(
    n_sites = n(),
    mean_latitude = mean(latitude),
    mean_longitude = mean(longitude),
    .groups = "drop"
  ) |>
  mutate(
    disturbance = factor(disturbance, levels = disturbance_levels)
  )

disturbance_map_data <- imap_dfr(
  disturbance_files,
  function(path, disturbance_name) {
    raster_presence_to_df(path, disturbance_name)
  }
) |>
  mutate(
    disturbance = factor(disturbance, levels = disturbance_levels)
  )


###########################################################################
# 5. Calculate disturbed area and study-site density by biome #############
###########################################################################

disturbed_area_by_ecoregion <- imap_dfr(
  disturbance_files,
  function(path, disturbance_name) {
    message("Calculating disturbed area for: ", disturbance_name)
    extract_disturbed_area(path, disturbance_name, forest_ecoregions)
  }
)

disturbed_area_by_biome <- disturbed_area_by_ecoregion |>
  group_by(BIOME_NAME, disturbance) |>
  summarise(
    total_area_km2 = sum(total_area_km2, na.rm = TRUE),
    .groups = "drop"
  )

# Assign each site to a forest biome.
sites_sf <- sites |>
  filter(
    !is.na(longitude),
    !is.na(latitude),
    !is.na(disturbance)
  ) |>
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = FALSE
  )

forest_ecoregions_wgs84 <- forest_ecoregions |>
  st_transform(4326) |>
  select(BIOME_NAME)

sites_with_biome <- st_join(
  sites_sf,
  forest_ecoregions_wgs84,
  left = TRUE
)

site_counts_by_biome_and_disturbance <- sites_with_biome |>
  st_drop_geometry() |>
  filter(!is.na(BIOME_NAME)) |>
  count(BIOME_NAME, disturbance, name = "n_sites")

biome_summary <- disturbed_area_by_biome |>
  left_join(
    site_counts_by_biome_and_disturbance,
    by = c("BIOME_NAME", "disturbance")
  ) |>
  mutate(
    n_sites = replace_na(n_sites, 0L),
    area_million_km2 = total_area_km2 / 1e6,
    sites_per_million_km2 = if_else(
      area_million_km2 > 0,
      n_sites / area_million_km2,
      NA_real_
    ),
    biome_label = recode(BIOME_NAME, !!!biome_labels),
    biome_label = factor(
      biome_label,
      levels = rev(biome_order_north_to_south)
    ),
    disturbance = factor(
      disturbance,
      levels = disturbance_levels
    )
  ) |>
  filter(total_area_km2 > 0) |>
  arrange(disturbance, biome_label)

write_csv(biome_summary, output_data)


###########################################################################
# 6. Optional summaries for checking the data #############################
###########################################################################

site_counts_by_biome <- sites_with_biome |>
  st_drop_geometry() |>
  filter(!is.na(BIOME_NAME)) |>
  count(BIOME_NAME, name = "n_sites", sort = TRUE) |>
  mutate(percent_sites = 100 * n_sites / sum(n_sites))

site_counts_by_disturbance <- sites |>
  filter(!is.na(disturbance)) |>
  count(disturbance, name = "n_sites", sort = TRUE) |>
  mutate(percent_sites = 100 * n_sites / sum(n_sites))

print(site_counts_by_biome, n = Inf)
print(site_counts_by_disturbance, n = Inf)
print(biome_summary, n = Inf)


###########################################################################
# 7. Plotting functions ###################################################
###########################################################################

max_sites <- max(map_sites$n_sites, na.rm = TRUE)

make_map_plot <- function(disturbance_name) {
  ggplot() +
    geom_raster(
      data = disturbance_map_data |>
        filter(disturbance == disturbance_name),
      aes(x = x, y = y),
      fill = "grey40"
    ) +
    geom_sf(
      data = world,
      fill = NA,
      colour = "grey60",
      linewidth = 0.2
    ) +
    geom_point(
      data = map_sites |>
        filter(disturbance == disturbance_name),
      aes(
        x = mean_longitude,
        y = mean_latitude,
        size = n_sites,
        fill = disturbance
      ),
      shape = 21,
      alpha = 0.5,
      stroke = 0.7
    ) +
    facet_wrap(
      vars(disturbance),
      strip.position = "left"
    ) +
    coord_sf(
      ylim = c(-60, 80),
      expand = FALSE
    ) +
    scale_fill_manual(values = disturbance_colours) +
    scale_size_continuous(
      name = "Number of sites",
      limits = c(1, max_sites),
      breaks = c(1, 3, 6, 9, 11),
      range = c(1, 5)
    ) +
    guides(
      fill = "none",
      size = guide_legend(
        direction = "horizontal",
        title.position = "left",
        override.aes = list(
          fill = "grey60",
          colour = "black",
          alpha = 0.5
        )
      )
    ) +
    theme_bw(base_size = 10) +
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      legend.position = "bottom",
      legend.text = element_text(size = 8),
      legend.title = element_text(size = 8),
      legend.key = element_blank(),
      
      # Strip styling
      strip.placement = "outside",
      strip.text.y.left = element_text(
        angle = 90,
        size = 6,
        face = "bold"
      ),
      strip.background = element_rect(
        fill = "grey",
        colour = "black"
      ),
      plot.margin = margin(0, 2, 0, 0)
    )
}

make_biome_plot <- function(disturbance_name) {
  ggplot(
    biome_summary |>
      filter(disturbance == disturbance_name),
    aes(
      x = sites_per_million_km2,
      y = biome_label,
      fill = disturbance
    )
  ) +
    geom_col(width = 0.75) +
    scale_fill_manual(values = disturbance_colours) +
    scale_x_continuous(
      expand = expansion(mult = c(0, 0.05))
    ) +
    labs(
      x = "Study sites per million km²\nof disturbed forest",
      y = NULL
    ) +
    theme_bw(base_size = 10) +
    theme(
      axis.text = element_text(size = 8),
      axis.title.x = element_text(margin = margin(t = 8)),
      panel.grid = element_blank(),
      legend.position = "none",
      plot.margin = margin(0, 0, 0, 2)
    )
}


###########################################################################
# 8. Assemble and save Figure 1 ###########################################
###########################################################################
figure_panels <- unlist(
  lapply(
    disturbance_levels,
    function(disturbance_name) {
      
      map_plot <- make_map_plot(disturbance_name) +
        theme(
          # The disturbance name is already shown above the bar plot
          strip.text = element_blank(),
          strip.background = element_blank(),
          plot.margin = margin(t = 0, r = 2, b = 0, l = 0)
        )
      
      bar_plot <- make_biome_plot(disturbance_name) +
        theme(
          plot.margin = margin(t = 0, r = 0, b = 0, l = 2)
        )
      
      list(map_plot, bar_plot)
    }
  ),
  recursive = FALSE
)

figure_layout <- "
AB
CD
EF
GH
I#
"

site_biome_figure <- wrap_plots(
  c(figure_panels, list(guide_area())),
  design = figure_layout,
  widths = c(2, 1),
  heights = c(1, 1, 1, 1, 0.15),
  guides = "collect",
  axis_titles = "collect"
) +
  plot_annotation(
    tag_levels = "A",
    tag_prefix = "(",
    tag_suffix = ")"
  ) &
  theme(
    plot.tag = element_text(face = "bold", size = 10),
    plot.tag.position = c(0, 1),
    legend.position = "bottom",
    
    # Move legend upwards
    legend.box.margin = margin(t = -20, b = 5, unit = "mm")
  ) &
  guides(fill = "none")

ggpreview(
  site_biome_figure,
  width = 180,
  height = 140,
  units = "mm",
  dpi = 300
)

print(site_biome_figure)

ggsave(
  filename = output_figure,
  plot = site_biome_figure,
  width = 180,
  height = 140,
  units = "mm",
  dpi = 300
)
