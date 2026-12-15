################################################################################
# HABITAT USE - ALL BIRDS
# 1 Dec 2026
################################################################################

library(celltracktech)
library(tidyverse)
library(viridis)
library(sf)
library(ggspatial)
library(maptiles)
library(terra)
library(tidyterra)
library(lubridate)

# Specify the path to your database file
database_file <- "./sql-databases/iona-nodes.duckdb"

# load tag deployment metadata
tags_meta <- read_csv("./data/tag-dep-metadata.csv") |> 
  filter(test == FALSE)

# Specify the RSSI vs Distance fit coefficients from calibration
a <- -105.61705262565 #-115.0
b <- -49.59856025058
c <- 0.02388272322

# create list of rssi coefficients
rssi_coefs <- c(a, b, c)

options(digits = 10)

# Specify the time range of node data you want to import for this analysis
#   This range should cover a large time window where your nodes were in
#   a constant location.  All node health records in this time window
#   will be used to accurately determine the position of your nodes
node_start_time <- as.POSIXct("2025-06-02 00:00:00", tz = "GMT")
node_stop_time <- as.POSIXct("2025-07-01 00:00:00", tz = "GMT")

# create tag list - lifetags on TRES
tag_list <- tags_meta |> 
  dplyr::select(mfgID) |> 
  distinct() |> 
  pull()

# Analysis Time Range
det_start_time <- as.POSIXct("2025-05-26 00:00:00", tz = "GMT")
det_stop_time <- as.POSIXct("2025-08-27 00:00:00", tz = "GMT")

# You can specify an alternative map tile URL to use here
my_tile_url <- "https://mt2.google.com/vt/lyrs=y&x={x}&y={y}&z={z}"

# load node health data from files
# Load from DB
con <- DBI::dbConnect(duckdb::duckdb(), 
                      dbdir = database_file, 
                      read_only = TRUE)

# load node_health data table into RStudio and filter it based on the start and stop time
node_health_df <- tbl(con, "node_health") |>
  filter(time >= node_start_time && time <= node_stop_time) |>
  collect()

# disconnect from the database
DBI::dbDisconnect(con)

# Remove duplicates
node_health_df <- node_health_df %>% 
  distinct(node_id, 
           time, 
           recorded_at, 
           .keep_all = TRUE)

# get node locations
# Calculate the average node locations
node_locs <- calculate_node_locations(node_health_df)

# Plot the average node locations
node_loc_plot <- plot_node_locations(node_health_df, 
                                     node_locs, 
                                     theme = classic_plot_theme())
node_loc_plot

# Draw a map with the node locations
node_map <- map_node_locations(node_locs, tile_url = my_tile_url)
node_map

# load station detection data
# Load from DB
con <- DBI::dbConnect(duckdb::duckdb(), 
                      dbdir = database_file, 
                      read_only = TRUE)

# build a grid
# set the grid coordinates
grid_center_lat <- 49.21899859907246
grid_center_lon <- -123.20811020028798
grid_size_x <- 1000 # meters
grid_size_y <- 700 # meters
grid_bin_size <- 25 # meters #5

# Create a data frame with the details about the grid
grid_df <- build_grid(
  node_locs = node_locs,
  center_lat = grid_center_lat,
  center_lon = grid_center_lon,
  x_size_meters = grid_size_x,
  y_size_meters = grid_size_y,
  bin_size = grid_bin_size
)

# Draw all of the grid bins on a map
grid_map <- draw_grid(node_locs, grid_df)
grid_map

# setup for static maps
# convert detections to sf object
node_locs_sf <- st_as_sf(node_locs,
                         coords = c("avg_lon", "avg_lat"), crs = 4326)
node_locs_sf <- st_transform(node_locs_sf, crs = 3005)

# add a buffer around points (optional)
buffer <- 500  # 300 m
node_locs_buf <- st_buffer(node_locs_sf, buffer)
node_locs_buf <- st_transform(node_locs_buf, crs = 4326) # convert back to download basemap

# download tiles with crop = FALSE (get full coverage)
basemap <- get_tiles(
  node_locs_buf,
  provider = "Esri.WorldGrayCanvas",
  zoom = 14,
  crop = FALSE
)

# reproject raster to BC Albers
node_locs_buf <- st_transform(node_locs_buf, crs = 3005) # convert back to BC Albers
basemap <- terra::project(basemap, "EPSG:3005")

# loop through each bird, calculate locations and density, make maps
for (i in tag_list){

# load raw data table into RStudio and filter it based on start and stop time
detection_df <- tbl(con, "raw") |>
  filter(time >= det_start_time && time <= det_stop_time) |>
  filter(tag_id == i) |>
  filter(!(is.na(node_id))) |> 
  collect()

# create time_value variable
detection_df <- detection_df %>% 
  mutate(time_value = as.integer(time))

# calculate locations
# create a locations dataframe with the calculate_track() function
locations_df <- calculate_track(
  #start_time = "2025-05-26 00:00:00",
  start_time = min(detection_df$time),
  #length_seconds = 93 * 3600, # length of study period
  length_seconds = time_length(interval(min(detection_df$time), max(detection_df$time)),
                               unit = "day") * 3600,
  step_size_seconds = 15,
  det_time_window = 30, # Must have detection within this window to be included in position calculation
  filter_alpha = 0.7,
  filter_time_range = 60, # Time range to include detections in filtered value
  grid_df = grid_df,
  detection_df = detection_df,
  node_locs = node_locs,
  rssi_coefs = rssi_coefs,
  track_frame_output_path = NULL # If NULL no individual frames will be saved
)
#print(locations_df)

# location density map
# calculate and display the location density on the node grid map
# source("R/functions/grid_search/grid_search_functions.R")
loc_density <- calc_location_density(grid_df = grid_df, 
                                     locations_df = locations_df)

#### MAKE STATIC MAPS ####
# track map
# convert locations to sf object
locs_df_sf <- st_as_sf(locations_df |> select(time, lat, lon),
                       coords = c("lon", "lat"),
                       crs = 4326)

# convert to linestring
locs_lines_sf <- locs_df_sf |> 
  arrange(time) |> 
  summarize(do_union = FALSE) |> 
  st_cast("LINESTRING")

# re-project to BC Albers
locs_df_sf <- st_transform(locs_df_sf, crs = 3005)
locs_lines_sf <- st_transform(locs_lines_sf, crs = 3005)

# deployment location
dep_loc <- tags_meta |> 
  filter(mfgID == i)

dep_loc <- st_as_sf(dep_loc, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326)
dep_loc <- st_transform(dep_loc, crs = 3005)

# make map
png(filename = paste0("figures/individual-plots/track-", detection_df$tag_id, ".png"),
    width=8, height=6, units="in", res=600)

print(ggplot() +
  geom_spatraster_rgb(data = basemap) +
  geom_sf(data = locs_lines_sf,
          aes(), colour = "blue", size = 0.5, alpha = 0.7) +
  geom_sf(data = locs_df_sf,
          aes(), colour = "blue") +
  geom_sf(data = node_locs_sf,
          aes(), colour = "black", size = 3) +
  geom_sf(data = dep_loc, aes(colour = "red"), shape = 17, size = 3) +
  coord_sf(xlim = c(st_bbox(node_locs_buf)["xmin"],
                    st_bbox(node_locs_buf)["xmax"]),
           ylim = c(st_bbox(node_locs_buf)["ymin"],
                    st_bbox(node_locs_buf)["ymax"]),
           expand = FALSE) +
  scale_colour_identity(guide = "legend", labels = c("tagging location"), name = "") +
  theme(legend.position = "bottom",
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(),
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(face = "bold", size = 14)))

dev.off()

# density map
# convert to sf object
loc_dens_sf <- st_as_sf(loc_density,
                        coords = c("center_lon", "center_lat"),
                        crs = 4326) |> 
  st_transform(crs = 3005)

# create grid
dens_grid_sf <- st_make_grid(loc_dens_sf,
                             n = c(40, 28), cellsize = 25)

dens_grid_sf <- st_sf(dens_grid_sf)
dens_grid_sf$count <- loc_dens_sf$count

# make map
png(filename = paste0("figures/individual-plots/dens-", detection_df$tag_id, ".png"),
    width=8, height=6, units="in", res=600)

print(ggplot() +
  geom_spatraster_rgb(data = basemap) +
  geom_sf(data = dens_grid_sf, aes(fill = count), alpha = 0.7) +
  geom_sf(data = node_locs_sf,
          aes(), colour = "black", size = 3) +
  geom_sf(data = dep_loc, aes(colour = "red"), shape = 17, size = 3) +
  coord_sf(xlim = c(st_bbox(node_locs_buf)["xmin"],
                    st_bbox(node_locs_buf)["xmax"]),
           ylim = c(st_bbox(node_locs_buf)["ymin"],
                    st_bbox(node_locs_buf)["ymax"]),
           expand = FALSE) +
  scale_fill_viridis() +
  scale_colour_identity(guide = "legend", labels = c("tagging location"), name = "") +
  theme(legend.position = "bottom",
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(),
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(face = "bold", size = 14)))

dev.off()

}
rm(i)

# disconnect from the databse
DBI::dbDisconnect(con)
