#===========================================================
# Step 7 of the data pipeline: export the data the Shiny app needs into app/data/.
#
# The app folder must be self-contained so it can be deployed on its own,
# so the app never reads outputs/ directly. Re-run this script whenever an
# earlier step changes.
#
# Inputs:  outputs/route_shapes_sf.rds, shape_activity.rds, route_activity.rds,
#          night_stops_sf.rds, night_stop_events.rds, night_trips.rds, transfers.rds
# Outputs: app/data/shapes.rds, shape_activity.rds, route_activity.rds, stops.rds,
#          stop_routes.rds, transfers.rds, transfer_settings.rds, hubs.rds, vehicles.rds
#===========================================================
library(tidyverse)
library(sf)
library(here)
i_am("scripts/07_app_data.R")

source(here("R", "transfer_settings.R"))

app_data <- here("app", "data")
dir.create(app_data, recursive = TRUE, showWarnings = FALSE)

route_shapes_sf   <- readRDS(here("outputs", "route_shapes_sf.rds"))
shape_activity    <- readRDS(here("outputs", "shape_activity.rds"))
route_activity    <- readRDS(here("outputs", "route_activity.rds"))
night_stops_sf    <- readRDS(here("outputs", "night_stops_sf.rds"))
night_stop_events <- readRDS(here("outputs", "night_stop_events.rds"))
night_trips       <- readRDS(here("outputs", "night_trips.rds"))
transfers         <- readRDS(here("outputs", "transfers.rds"))

#-----------------------------------------------------------
# Route lines with display colours for a dark base map
#-----------------------------------------------------------
# The feed's colours are kept for Link and the streetcar. Metro's bus colours include
# a dark navy that disappears on a dark map, so buses get their own palette:
# regular Metro buses in Metro yellow, RapidRide in a slightly darker amber with a wider
# line (so it reads as part of the Metro network but stands out), ST Express in light blue.
shapes <- route_shapes_sf %>%
  mutate(
    is_rapidride  = mode == "bus" & route_color == "9C182F",
    display_color = case_when(
      mode %in% c("link", "streetcar") & route_color != "" ~ paste0("#", route_color),
      is_rapidride                                         ~ "#E39A00",   # RapidRide
      mode == "bus" & route_color == "2B376E"              ~ "#7FB8FF",   # ST Express
      TRUE                                                 ~ "#FDB71A"    # Metro bus
    ),
    weight = case_when(mode == "link" ~ 4, mode == "streetcar" ~ 3, is_rapidride ~ 3, TRUE ~ 1.5)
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
# Transfer hubs: where transfer symbols are drawn
#-----------------------------------------------------------
# Stops close together (e.g. on opposite corners of an intersection) share one symbol.
# Bus and streetcar stops within hub_radius_m of each other, directly or through a
# chain of such stops, form a hub. Each Link station is its own hub.
hub_radius_m <- 50

street <- night_stops_sf %>% filter(mode != "link")
nb <- st_is_within_distance(street, street, dist = hub_radius_m)

# Connected groups of stops (breadth-first search over the neighbour lists)
comp <- rep(NA_integer_, nrow(street))
n_comp <- 0L
for (i in seq_len(nrow(street))) {
  if (!is.na(comp[i])) next
  n_comp <- n_comp + 1L
  comp[i] <- n_comp
  queue <- i
  while (length(queue) > 0) {
    nbrs <- nb[[queue[1]]]
    queue <- queue[-1]
    nbrs <- nbrs[is.na(comp[nbrs])]
    comp[nbrs] <- n_comp
    queue <- c(queue, nbrs)
  }
}

stop_hub <- bind_rows(
  tibble(stop_id = street$stop_id, hub_id = paste0("H", comp)),
  night_stops_sf %>% st_drop_geometry() %>% filter(mode == "link") %>%
    transmute(stop_id, hub_id = paste0("S", station_id))
)

# Hub position (mean of its stops) and name (its busiest transfer stop, or the station)
stop_xy <- night_stops_sf %>%
  st_transform(4326) %>%
  mutate(lng = st_coordinates(.)[, 1], lat = st_coordinates(.)[, 2]) %>%
  st_drop_geometry() %>%
  select(stop_id, stop_name, mode, station_name, lng, lat)

busiest_stop <- transfers %>% count(from_stop, name = "n_transfers")

hubs <- stop_hub %>%
  left_join(stop_xy, by = "stop_id") %>%
  left_join(busiest_stop, by = c("stop_id" = "from_stop")) %>%
  group_by(hub_id) %>%
  summarise(
    lng = mean(lng), lat = mean(lat),
    hub_name = if_else(first(mode) == "link",
                       paste(first(station_name), "station"),
                       stop_name[which.max(coalesce(n_transfers, 0L))]),
    n_stops = n(),
    .groups = "drop"
  )

message("Transfer hubs: ", nrow(hubs), " (largest has ", max(hubs$n_stops), " stops)")

#-----------------------------------------------------------
# Transfers: only the columns the app uses, split by night and sorted by frame
#-----------------------------------------------------------
transfers_app <- transfers %>%
  left_join(stop_hub %>% rename(from_hub = hub_id), by = c("from_stop" = "stop_id")) %>%
  mutate(label = str_replace(label, "->", "→")) %>%   # "8->10" becomes "8→10"
  select(night, frame, label, from_hub, from_route, to_route, from_name, to_name,
         from_stop, to_stop, arr_s, dep_s, dist_m, extra_s, setting_mask) %>%
  mutate(night = as.character(night)) %>%
  arrange(night, frame)
transfers_app <- split(select(transfers_app, -night), transfers_app$night)

# The 27 settings, so the app can turn buffer / walk / speed choices into a setting_id
settings_app <- transfer_settings %>%
  select(setting_id, buffer_min, walk_min, speed_mph, max_dist_m)

#-----------------------------------------------------------
# Vehicles: where each running trip is in each frame
#-----------------------------------------------------------
# A trip run is drawn in the frames it is running (as in step 6), at the last stop it
# has left by the end of the frame. Runs that finish during a frame are shown at their
# last stop. Each dot takes its route's line colour.
route_colours <- shapes %>%
  st_drop_geometry() %>%
  distinct(route_id, .keep_all = TRUE) %>%
  select(route_id, display_color)

run_frames <- night_trips %>%
  transmute(night, run_id, route_id,
            first_frame = pmax(0L, as.integer(start_s %/% 300)),
            last_frame  = pmin(143L, as.integer(end_s %/% 300))) %>%
  filter(first_frame <= last_frame) %>%
  mutate(frame = map2(first_frame, last_frame, seq)) %>%
  unnest(frame) %>%
  mutate(frame = as.integer(frame), t_end = frame * 300L + 299L) %>%
  select(night, run_id, route_id, frame, t_end)

vehicles <- run_frames %>%
  inner_join(night_stop_events %>% select(night, run_id, stop_id, dep_s),
             by = join_by(night, run_id, closest(t_end >= dep_s))) %>%
  left_join(stop_xy %>% select(stop_id, lng, lat), by = "stop_id") %>%
  left_join(route_colours, by = "route_id") %>%
  transmute(night = as.character(night), frame, route_id,
            lng = round(lng, 5), lat = round(lat, 5),
            color = coalesce(display_color, "#FDB71A")) %>%
  arrange(night, frame)

message("Vehicle positions: ", nrow(vehicles), " (runs with no stop left yet: ",
        nrow(run_frames) - nrow(vehicles), "); busiest frame has ",
        max(count(vehicles, night, frame)$n), " vehicles")
vehicles <- split(select(vehicles, -night), vehicles$night)

#-----------------------------------------------------------
# Save
#-----------------------------------------------------------
saveRDS(shapes,         file.path(app_data, "shapes.rds"))
saveRDS(shape_activity, file.path(app_data, "shape_activity.rds"))
saveRDS(route_activity, file.path(app_data, "route_activity.rds"))
saveRDS(stops,          file.path(app_data, "stops.rds"))
saveRDS(stop_routes,    file.path(app_data, "stop_routes.rds"))
saveRDS(transfers_app,  file.path(app_data, "transfers.rds"))
saveRDS(settings_app,   file.path(app_data, "transfer_settings.rds"))
saveRDS(hubs,           file.path(app_data, "hubs.rds"))
saveRDS(vehicles,       file.path(app_data, "vehicles.rds"))

files <- list.files(app_data, full.names = TRUE)
print(tibble(file = basename(files), MB = round(file.size(files) / 1e6, 2)))
