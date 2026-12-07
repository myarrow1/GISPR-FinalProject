#===========================================================
# Step 7 of the data pipeline: export the data the Shiny app needs into app/data/.
#
# The app folder must be self-contained so it can be deployed on its own,
# so the app never reads outputs/ directly. Re-run this script whenever an
# earlier step changes.
#
# Inputs:  outputs/route_shapes_sf.rds, shape_activity.rds, route_activity.rds,
#          night_stops_sf.rds, night_stop_events.rds
# Outputs: app/data/shapes.rds, shape_activity.rds, route_activity.rds, stops.rds, stop_routes.rds
#===========================================================
library(tidyverse)
library(sf)
library(here)
i_am("scripts/07_app_data.R")

app_data <- here("app", "data")
dir.create(app_data, recursive = TRUE, showWarnings = FALSE)

route_shapes_sf   <- readRDS(here("outputs", "route_shapes_sf.rds"))
shape_activity    <- readRDS(here("outputs", "shape_activity.rds"))
route_activity    <- readRDS(here("outputs", "route_activity.rds"))
night_stops_sf    <- readRDS(here("outputs", "night_stops_sf.rds"))
night_stop_events <- readRDS(here("outputs", "night_stop_events.rds"))

#-----------------------------------------------------------
# Route lines with display colours for a dark base map
#-----------------------------------------------------------
# The feed's colours are kept for Link and the streetcar. Metro's bus colours include
# a dark navy that disappears on a dark map, so buses get their own palette:
# regular Metro buses in Metro yellow, RapidRide in a brighter red, ST Express in light blue.
shapes <- route_shapes_sf %>%
  mutate(
    display_color = case_when(
      mode %in% c("link", "streetcar") & route_color != "" ~ paste0("#", route_color),
      mode == "bus" & route_color == "9C182F"              ~ "#FF4D6D",   # RapidRide
      mode == "bus" & route_color == "2B376E"              ~ "#7FB8FF",   # ST Express
      TRUE                                                 ~ "#FDB71A"    # Metro bus
    ),
    weight = case_when(mode == "link" ~ 4, mode == "streetcar" ~ 3, TRUE ~ 1.5)
  ) %>%
  select(shape_id, route_id, route_short_name, mode, direction_id, display_color, weight)

#-----------------------------------------------------------
# Stops, in longitude/latitude for Leaflet
#-----------------------------------------------------------
stops <- night_stops_sf %>%
  st_transform(4326) %>%
  select(stop_id, stop_name, mode, station_id, station_name, routes)

# Which routes serve each stop on each night, so the app can show only stops of active routes
stop_routes <- night_stop_events %>%
  distinct(night, stop_id, route_id)

#-----------------------------------------------------------
# Save
#-----------------------------------------------------------
saveRDS(shapes,         file.path(app_data, "shapes.rds"))
saveRDS(shape_activity, file.path(app_data, "shape_activity.rds"))
saveRDS(route_activity, file.path(app_data, "route_activity.rds"))
saveRDS(stops,          file.path(app_data, "stops.rds"))
saveRDS(stop_routes,    file.path(app_data, "stop_routes.rds"))

files <- list.files(app_data, full.names = TRUE)
print(tibble(file = basename(files), MB = round(file.size(files) / 1e6, 2)))
