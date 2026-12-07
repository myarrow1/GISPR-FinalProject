#===========================================================
# Step 3 of the data pipeline: spatial layers for the night network.
#
# Inputs:  outputs/merged_gtfs.rds, outputs/night_trips.rds, outputs/night_stop_events.rds
# Outputs (all in outputs/):
#   night_stops_sf.rds     every stop used at night: mode, station, routes served.
#                          Projected to UTM zone 10N (EPSG:32610) so distances are in metres.
#   access_points_sf.rds   the points walking distances are measured from (EPSG:32610):
#                          a bus or streetcar stop is its own access point; a Link platform
#                          is reached through its station's entrances.
#   route_shapes_sf.rds    simplified route lines used at night, in WGS84 (EPSG:4326) for Leaflet.
#===========================================================
library(tidyverse)
library(tidytransit)
library(sf)
library(here)
i_am("scripts/03_spatial_layers.R")

merged_gtfs       <- readRDS(here("outputs", "merged_gtfs.rds"))
night_trips       <- readRDS(here("outputs", "night_trips.rds"))
night_stop_events <- readRDS(here("outputs", "night_stop_events.rds"))

crs_metres <- 32610   # UTM zone 10N, metres
crs_web    <- 4326    # WGS84 longitude/latitude, for Leaflet

# How far route lines may move when simplified, in metres
shape_tolerance_m <- 5

#-----------------------------------------------------------
# 1. Mode of each route
#-----------------------------------------------------------
# Link and the streetcar are both route_type 0, so tell them apart by feed:
# Link comes from the Sound Transit feed (route_id prefix "2"), the streetcar from KCM.
route_modes <- night_trips %>%
  distinct(route_id, route_short_name, route_type) %>%
  mutate(mode = case_when(
    route_type == 0 & str_starts(route_id, "2") ~ "link",
    route_type == 0                             ~ "streetcar",
    TRUE                                        ~ "bus"
  ))
print(count(route_modes, mode))

#-----------------------------------------------------------
# 2. Stops used at night
#-----------------------------------------------------------
stop_routes <- night_stop_events %>%
  distinct(stop_id, route_id) %>%
  left_join(route_modes, by = "route_id")

stations <- merged_gtfs$stops %>%
  filter(location_type == 1) %>%
  select(station_id = stop_id, station_name = stop_name)

night_stops_sf <- merged_gtfs$stops %>%
  filter(stop_id %in% stop_routes$stop_id) %>%
  select(stop_id, stop_name, parent_station, stop_lat, stop_lon) %>%
  left_join(
    stop_routes %>%
      group_by(stop_id) %>%
      summarise(
        # A stop served by Link is a Link platform even if a bus shares the ID (it does not today)
        mode   = case_when(any(mode == "link") ~ "link",
                           any(mode == "streetcar") & all(mode != "bus") ~ "streetcar",
                           TRUE ~ "bus"),
        routes = paste(sort(unique(route_short_name)), collapse = ", "),
        .groups = "drop"
      ),
    by = "stop_id"
  ) %>%
  left_join(stations, by = c("parent_station" = "station_id")) %>%
  rename(station_id = parent_station) %>%
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = crs_web, remove = FALSE) %>%
  st_transform(crs_metres)

message("Night stops by mode:")
print(count(st_drop_geometry(night_stops_sf), mode))

#-----------------------------------------------------------
# 3. Access points: where a transfer walk starts or ends
#-----------------------------------------------------------
# Bus and streetcar stops are on the street, so the stop itself is the access point.
# Link platforms are inside stations, so a walk to or from a platform is measured to the
# station's entrances (location_type 2). A station without entrances in the feed falls back
# to its platform locations.
entrances <- merged_gtfs$stops %>%
  filter(location_type == 2) %>%
  select(access_id = stop_id, access_name = stop_name, station_id = parent_station,
         stop_lat, stop_lon)

street_access <- night_stops_sf %>%
  filter(mode != "link") %>%
  transmute(stop_id, access_id = stop_id, access_type = "stop", station_id = NA_character_)

link_platforms <- night_stops_sf %>% filter(mode == "link")

link_entrance_access <- link_platforms %>%
  st_drop_geometry() %>%
  select(stop_id, station_id) %>%
  inner_join(entrances, by = "station_id", relationship = "many-to-many") %>%
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = crs_web) %>%
  st_transform(crs_metres) %>%
  transmute(stop_id, access_id, access_type = "entrance", station_id)

link_platform_fallback <- link_platforms %>%
  filter(!station_id %in% entrances$station_id) %>%
  transmute(stop_id, access_id = stop_id, access_type = "platform", station_id)

if (nrow(link_platform_fallback) > 0) {
  message("Link stations with no entrances in the feed (platform location used instead): ",
          paste(unique(link_platform_fallback$station_id), collapse = ", "))
}

access_points_sf <- bind_rows(street_access, link_entrance_access, link_platform_fallback)

message("Access points by type:")
print(count(st_drop_geometry(access_points_sf), access_type))

# Every night stop needs at least one access point
stopifnot(all(night_stops_sf$stop_id %in% access_points_sf$stop_id))

#-----------------------------------------------------------
# 4. Route shapes used at night
#-----------------------------------------------------------
night_shapes <- night_trips %>%
  group_by(shape_id, route_id, route_short_name, direction_id) %>%
  summarise(night_runs = n(), .groups = "drop") %>%
  left_join(route_modes %>% select(route_id, mode), by = "route_id") %>%
  left_join(merged_gtfs$routes %>% select(route_id, route_color), by = "route_id")

# A shape_id should belong to only one route
stopifnot(!any(duplicated(night_shapes$shape_id)))

route_shapes_sf <- merged_gtfs$shapes %>%
  filter(shape_id %in% night_shapes$shape_id) %>%
  shapes_as_sf(crs = crs_web) %>%
  st_transform(crs_metres) %>%
  st_simplify(dTolerance = shape_tolerance_m) %>%
  mutate(length_m = round(as.numeric(st_length(geometry)))) %>%
  st_transform(crs_web) %>%
  inner_join(night_shapes, by = "shape_id") %>%
  select(shape_id, route_id, route_short_name, mode, direction_id, route_color,
         night_runs, length_m)

message("Night shapes: ", nrow(route_shapes_sf),
        " (routes: ", n_distinct(route_shapes_sf$route_id), ")")

#-----------------------------------------------------------
# 5. Save
#-----------------------------------------------------------
saveRDS(night_stops_sf,   here("outputs", "night_stops_sf.rds"))
saveRDS(access_points_sf, here("outputs", "access_points_sf.rds"))
saveRDS(route_shapes_sf,  here("outputs", "route_shapes_sf.rds"))

sizes <- file.size(here("outputs", c("night_stops_sf.rds", "access_points_sf.rds", "route_shapes_sf.rds")))
message("Saved night_stops_sf.rds, access_points_sf.rds, route_shapes_sf.rds (",
        paste(round(sizes / 1e6, 2), collapse = " / "), " MB)")
