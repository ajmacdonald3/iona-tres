################################################################################
# NODE CALIBRATION
#
################################################################################

library(celltracktech)
library(dplyr)
library(duckdb)
library(duckplyr)
library(ggplot2)
library(bcmaps)
library(sf)
library(ggspatial)
library(maptiles)
library(terra)
library(tidyterra)
library(lubridate)

# Connect to Database using DuckDB -----------------------------------------------------
con <- DBI::dbConnect(duckdb::duckdb(), 
                      dbdir = "./sql-databases/iona-nodes.duckdb", 
                      read_only = FALSE)

# list last 10 records in raw
raw = DBI::dbGetQuery(con, "SELECT * FROM raw
                           ORDER BY time DESC
                           LIMIT 10")
raw

# find unique tags in the raw table
unique_tag = dbGetQuery(con,
                        'SELECT tag_id, COUNT(*) AS num_detect
                        FROM raw
                        GROUP BY tag_id
                        ORDER BY num_detect DESC')
#DBI::dbDisconnect(con)

# Specify the time range of node data you want to import for this analysis
start_time <- as.POSIXct("2025-04-28 00:00:00", tz = "GMT")
stop_time <- as.POSIXct("2025-09-01 00:00:00", tz = "GMT")

# load node_health table into RStudio and only load the data between the set start and stop times
node_health_df <- tbl(con, "node_health") |> 
  filter(time >= start_time & time <= stop_time) |>
  collect()

# disconnect from database
DBI::dbDisconnect(con)

# filter the node_health_df for unique node ids
node_health_df <- node_health_df |>
  distinct(node_id, 
           time, 
           recorded_at, 
           .keep_all = TRUE)

# Look at the number of health records received from each node
node_record_counts <- node_health_df %>% count(node_id)

# sort the node_record_counts by decreasing number
node_record_counts <- node_record_counts[order(node_record_counts$n, decreasing = TRUE),]

# plot the number of node health records based on node id
ggplot(node_record_counts,
       aes(x = factor(x = node_id,
                      levels = node_id),
           y = n)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(x = "Health Record Count",
       y = "Node Id") +
  theme_bw()

# map number of node health records based on node id
node_locs <- readxl::read_xlsx("./data/iona_node_calibration_metadata.xlsx", sheet = "node_locs")

node_locs <- left_join(node_locs, node_record_counts |> rename(node_serial = node_id))

#bc maps
bc <- bc_bound_hres()
bc_water <- watercourses_15M()

# convert detections to sf object
node_locs_sf <- st_as_sf(node_locs,
                        coords = c("node_longitude", "node_latitude"), crs = 4326)
node_locs_sf <- st_transform(node_locs_sf, crs = 3005)

# xmin <- st_bbox(node_locs_sf)[1] - 100
# xmax <- st_bbox(node_locs_sf)[3] + 50
# ymin <- st_bbox(node_locs_sf)[2] - 50
# ymax <- st_bbox(node_locs_sf)[4] + 100

# add a buffer around points (optional)
buffer <- 300  # 300 m
node_locs_buf <- st_buffer(node_locs_sf, buffer)

# download tiles with crop = FALSE (get full coverage)
basemap <- get_tiles(
  node_locs_buf,
  provider = "Esri.WorldGrayCanvas",
  zoom = 14,
  crop = FALSE
)

# reproject raster to BC Albers
basemap <- terra::project(basemap, "EPSG:3005")

png(filename = paste0("figures/node_health_records.png"),
    width=8, height=6, units="in", res=600)

ggplot() +
  geom_spatraster_rgb(data = basemap) +
  #geom_sf(data = bc_neigh %>% filter(name == "Washington"), colour = NA) +
  #geom_sf(data = bc, colour = NA) +
  #geom_sf(data = lakes, fill = "white", colour = NA) +
  geom_sf(data = node_locs_sf,
          aes(fill = node_serial, size = n), colour = "black", shape = 21, alpha = 0.7) +
  #coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax), expand = FALSE) +
  coord_sf(xlim = c(st_bbox(node_locs_buf)["xmin"],
                    st_bbox(node_locs_buf)["xmax"]),
           ylim = c(st_bbox(node_locs_buf)["ymin"],
                    st_bbox(node_locs_buf)["ymax"]),
           expand = FALSE) +
  
  scale_size(range = c(5, 10), name = "node health records") +
  scale_fill_viridis_d(guide = "none") +
  #scale_color_manual(values = c("#29AF7FFF", "#482677FF"), guide = "none") +
  theme(legend.position = "bottom",
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(),
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(face = "bold", size = 14))

dev.off()

#### REFORMAT CALIBRATION DATA ####

cal_data <- readxl::read_xlsx("./data/iona_calibration_data.xlsx", sheet = "calibration_data")

# convert pdt timestamps to utc
cal_all_data <- cal_data |> 
  mutate(time_pdt = hms::as_hms(time_pdt)) |> 
  mutate(datetime = ymd_hms(stringr::str_glue("{date} {time_pdt}"), tz = "America/Los_Angeles")) |> 
  mutate(time_utc = with_tz(datetime, tzone = "UTC"))

cal_all_df <- cal_all_data |> 
  #filter(height == 4) |> # not sure we can include multiple heights, going with 4 since higher - ACTUALLY WE CAN
  select(tag_type, tag_id, time_utc, rssi, lat, lon, heading, ante) |> 
  filter(tag_id == "342A2D78") # seems like can only use one tag for calibration (we used four)
  #filter(tag_id %in% c("342A2D78", "1E331934", "342D4B2A", "4C4B3319")) # can't use multiple calibration tags

# set significant digits (number of digits after decimal)
options(digits = 10)

# get your api key from the env file
my_token <- "your token here"

myproject <- "Canada Motus" # CTT project

outpath <- "./processed-data/" # where your downloaded files are to go

# Specify the path to your database file
database_file <- "./sql-databases/iona-nodes.duckdb"

# Specify the tag ID that you used in your calibration
my_tag_id <- "342A2D78"

# Specify the time range of node data you want to import for this analysis
#   This range should cover a large time window where you nodes were in
#   a constant location.  All node health records in this time window
#   will be used to accurately determine the position of your nodes
start_time <- as.POSIXct("2025-04-29 00:00:00", tz = "GMT")
stop_time <- as.POSIXct("2025-05-08 00:00:00", tz = "GMT")

# You can specify an alternative map tile URL to use here
my_tile_url <- "https://mt2.google.com/vt/lyrs=y&x={x}&y={y}&z={z}"

# load node health data from files
# connect to the database
con <- DBI::dbConnect(duckdb::duckdb(), 
                      dbdir = database_file, 
                      read_only = TRUE)

# load node_health table in to RStudio and subset it based on your start and stop times
node_health_df <- tbl(con, "node_health") |> 
  filter(time >= start_time & time <= stop_time) |>
  collect()

# disconnect from the database
DBI::dbDisconnect(con)

# remove any duplicate records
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

png(filename = paste0("figures/node_loc_plot.png"),
    width=8, height=6, units="in", res=600)

print(node_loc_plot)

dev.off()

# Write the node locations to a file
export_node_locations("./processed-data/cal_node_locations.csv", 
                      node_locs)

# Draw a map with the node locations
node_map <- map_node_locations(node_locs, 
                               tile_url = my_tile_url)
node_map

# load station detection from files
# connect to database
con <- DBI::dbConnect(duckdb::duckdb(), 
                      dbdir = database_file, 
                      read_only = TRUE)

# load raw data table and filter from start_time to stop_time
detection_df <- tbl(con, "raw") |> 
  filter(time >= start_time && time <= stop_time) |>
  collect()

# disconnect from database
DBI::dbDisconnect(con)

# Get beeps from test tag only
detection_df <- subset.data.frame(detection_df, 
                                  tag_id == my_tag_id)

# for some reason there are detections not associated with nodes, these cause an
# error when calculating rssi vs distance if not removed
detection_df <- detection_df |> 
  filter(!(is.na(node_id)))

# map with calibration data
# Show location of all beeps in relation to node locations
calibration_map <- map_calibration_track(node_locs, 
                                         cal_all_df, 
                                         tile_url = my_tile_url)

calibration_map # seems to be joining the points when we switch from one node to the next

# calculate RSSI vs distance relationship
# match known locations to detections recorded by nodes and sent to station
# then using the known location, the node locations calculated above, and the rssi
# measured in the node, a list of rssi and distance pairs is generated and returned
rssi_v_dist <- calc_rssi_v_dist(node_locs = node_locs, 
                                sidekick_tag_df = cal_all_df, 
                                detection_df = detection_df, 
                                use_sync = FALSE)

# Plot the resulting RSSI and distance data
ggplot() +
  geom_point(data = rssi_v_dist, 
             aes(x = distance, 
                 y = rssi, 
                 colour = node_id)) +
  labs(title="RSSI vs. Distance",
       x="Distance (m)",
       y="RSSI (dBm)",
       colour="Node ID") +
  classic_plot_theme()

# Fit the RSSI vs distance data with exponential relationship
nlsfit <- nls(
  rssi ~ a - b * exp(-c * distance),
  rssi_v_dist,
  start = list(a = -105, b = -60, c = 0.17)
)

summary(nlsfit)

# Get the coefficients from the fit result
co <- coef(summary(nlsfit))
rssi_coefs <- c(co[1, 1], co[2, 1], co[3, 1])

# Add a predicted column to the RSSI vs distance data
rssi_v_dist$pred <- predict(nlsfit)

# Plot the RSSI vs distance data with the fit curve
calibration_plot <- plot_calibration_result(rssi_v_dist, classic_plot_theme())
calibration_plot

png(filename = paste0("figures/calibration_plot.png"),
    width=8, height=6, units="in", res=600)

print(calibration_plot)

dev.off()

# Print the coefficients from the fit. You'll need these coefficients later
# for localization.
print(rssi_coefs) # -105.61705262565  -49.59856025058    0.02388272322

# export rssi_v_dist
# Write the node locations to a file
writexl::write_xlsx(rssi_v_dist, "./processed-data/rssi_v_dist_pred.xlsx")

