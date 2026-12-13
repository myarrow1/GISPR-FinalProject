#===========================================================
# Step 7 of the data pipeline: export the data the Shiny app needs into app/data/.
#
# The app folder must be self-contained so it can be deployed on its own,
# so the app never reads outputs/ directly. Re-run this script whenever an
# earlier step changes.
#
# Inputs:  outputs/route_shapes_sf.rds, shape_activity.rds, route_activity.rds,
#          night_stops_sf.rds, night_stop_events.rds, night_trips.rds, transfers.rds,
#          od_points.rds, travel_times.rds, reach_index.rds, owl_routes.rds,
#          centre_reach.rds
# Outputs: app/data/shapes.rds, shape_activity.rds, route_activity.rds, stops.rds,
#          stop_routes.rds, transfers.rds, transfer_settings.rds, hubs.rds, vehicles.rds,
#          travel_times.rds, tt_areas.rds, reach.rds, conclusions.rds
#===========================================================
library(tidyverse)
library(sf)
library(here)
i_am("scripts/07_app_data.R")

source(here("R", "transfer_settings.R"))
source(here("R", "stop_hubs.R"))

app_data <- here("app", "data")
dir.create(app_data, recursive = TRUE, showWarnings = FALSE)

route_shapes_sf   <- readRDS(here("outputs", "route_shapes_sf.rds"))
shape_activity    <- readRDS(here("outputs", "shape_activity.rds"))
route_activity    <- readRDS(here("outputs", "route_activity.rds"))
night_stops_sf    <- readRDS(here("outputs", "night_stops_sf.rds"))
night_stop_events <- readRDS(here("outputs", "night_stop_events.rds"))
night_trips       <- readRDS(here("outputs", "night_trips.rds"))
transfers         <- readRDS(here("outputs", "transfers.rds"))
od_points         <- readRDS(here("outputs", "od_points.rds"))
travel_times      <- readRDS(here("outputs", "travel_times.rds"))
reach_index       <- readRDS(here("outputs", "reach_index.rds"))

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
# Stops close together (e.g. on opposite corners of an intersection) share one symbol:
# see R/stop_hubs.R for how hubs are formed.
hub_radius_m <- 50
stop_hub <- build_stop_hubs(night_stops_sf, hub_radius_m)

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
  filter(frame <= 143L) %>%                           # step 05 keeps arrivals to 06:45 for step 10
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
# Travel times (step 9): the matrix cells, split by night
#-----------------------------------------------------------
# Row and column order of the matrix: the areas in the order step 8 lists them
tt_areas <- list(
  origins      = unique(od_points$area[od_points$origin]),
  destinations = unique(od_points$area[od_points$destination])
)
travel_times_app <- travel_times %>%
  mutate(night = as.character(night)) %>%
  select(night, window, origin_area, dest_area, trips_starting, trips_used, mean_trip_min,
         median_trip_min, share_with_transfer)
travel_times_app <- split(select(travel_times_app, -night), travel_times_app$night)

#-----------------------------------------------------------
# Connectivity index (step 10) and route frequency by hour, for the connectivity tab
#-----------------------------------------------------------
# Index values are stored as tenths (integers) to keep the app small. Hubs are in the
# order of reach_index$hub_id, with their map position from the hubs table.
stopifnot(all(reach_index$hub_id %in% hubs$hub_id))
reach_hubs <- hubs[match(reach_index$hub_id, hubs$hub_id), c("hub_id", "hub_name", "lat", "lng")]

# Vehicles per hour on each route and direction: runs with a departure in that hour.
# Every shape of the route and direction takes that value.
run_hours <- night_stop_events %>%
  filter(dep_s >= 0, dep_s < 12 * 3600) %>%
  distinct(night, run_id, route_id, direction_id, hour = as.integer(dep_s %/% 3600)) %>%
  count(night, route_id, direction_id, hour, name = "vehicles")
shape_freq <- lapply(levels(night_stop_events$night), function(nt) {
  f <- run_hours %>% filter(night == nt)
  m <- matrix(0L, nrow(shapes), 12)
  for (h in 0:11) {
    fh <- f %>% filter(hour == h)
    m[, h + 1] <- coalesce(fh$vehicles[match(paste(shapes$route_id, shapes$direction_id),
                                              paste(fh$route_id, fh$direction_id))], 0L)
  }
  m
})
names(shape_freq) <- levels(night_stop_events$night)

# Last Link train of the evening for each line and direction (the latest trip that
# starts before 03:00), labelled on the map of the hour it leaves in
night_clock <- function(s) sprintf("%02d:%02d", (18 + s %/% 3600) %% 24, (s %% 3600) %/% 60)
station_names <- night_stops_sf %>% st_drop_geometry() %>%
  transmute(stop_id, station = coalesce(station_name, stop_name))
link_last <- night_trips %>%
  filter(route_type == 0, grepl("Line$", route_short_name), start_s < 9 * 3600) %>%
  group_by(night, route_short_name, direction_id) %>%
  slice_max(start_s, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  left_join(night_stop_events %>% group_by(night, run_id) %>%
              summarise(first_stop = stop_id[which.min(stop_sequence)],
                        last_stop  = stop_id[which.max(stop_sequence)], .groups = "drop"),
            by = c("night", "run_id")) %>%
  left_join(rename(station_names, from = station), by = c("first_stop" = "stop_id")) %>%
  left_join(rename(station_names, to = station), by = c("last_stop" = "stop_id")) %>%
  arrange(night, start_s) %>%
  transmute(night = as.character(night), line = route_short_name, from, to,
            dep = night_clock(start_s), arr = night_clock(end_s), hour = as.integer(start_s %/% 3600)) %>%
  select(night, everything())
print(as.data.frame(link_last))
link_last <- split(select(link_last, -night), link_last$night)

reach_app <- list(
  hubs   = reach_hubs,
  hours  = reach_index$hours,
  transfer_weight = reach_index$transfer_weight,
  budget_min = reach_index$budget_min,
  nights = lapply(reach_index$nights, function(r) list(
    direct   = array(as.integer(round(10 * r$direct)),   dim = dim(r$direct)),
    transfer = array(as.integer(round(10 * r$transfer)), dim = dim(r$transfer)))),
  shape_id   = shapes$shape_id,
  shape_freq = shape_freq,
  link_last  = link_last
)

#-----------------------------------------------------------
# Conclusions tab: the figures behind its four conclusions
#-----------------------------------------------------------
route_kind <- night_trips %>%
  distinct(route_id, route_type, route_short_name) %>%
  distinct(route_id, .keep_all = TRUE) %>%
  mutate(kind = if_else(route_type == 0 & grepl("Line$", route_short_name), "Link", "Bus & streetcar"))

# (1) Vehicles in service: average per 5-minute frame in each half hour, by night
cc_vehicles <- bind_rows(vehicles, .id = "night") %>%
  left_join(route_kind %>% select(route_id, kind), by = "route_id") %>%
  count(night, frame, kind) %>%
  complete(night, frame = 0:143, kind, fill = list(n = 0)) %>%
  group_by(night, half_hour = frame %/% 6L, kind) %>%
  summarise(vehicles = round(mean(n), 1), .groups = "drop") %>%
  pivot_wider(names_from = kind, values_from = vehicles) %>%
  arrange(night, half_hour)
cc_vehicles <- split(select(cc_vehicles, -night), cc_vehicles$night)

# (2) Best transfer hubs in the 18:00 and 03:00 hours: computed in the app from the
# transfers, for the night and transfer setting chosen on the control bar.

# (3) Night activity centres in the 18:00 and 03:00 hours, every night and transfer
# setting (step 12): trips starting, destinations reached, median trip time and the
# share of area pairs with no trip starting in a 5-minute window
centre_reach <- readRDS(here("outputs", "centre_reach.rds"))
cc_centres <- centre_reach$centres
cc_tt      <- centre_reach$summary

# (4) The six routes with 30-minute service 01:00-04:00 (step 11)
owl <- readRDS(here("outputs", "owl_routes.rds"))
cc_owl <- list(routes = owl$routes, matrix = owl$matrix, summary = owl$summary,
               origins = owl$origins, destinations = owl$destinations, night = owl$night)

conclusions <- list(vehicles = cc_vehicles, centres = cc_centres, tt = cc_tt, owl = cc_owl)
print(lapply(cc_vehicles, as.data.frame))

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
saveRDS(travel_times_app, file.path(app_data, "travel_times.rds"))
saveRDS(tt_areas,       file.path(app_data, "tt_areas.rds"))
saveRDS(reach_app,      file.path(app_data, "reach.rds"))
saveRDS(conclusions,    file.path(app_data, "conclusions.rds"))

files <- list.files(app_data, full.names = TRUE)
print(tibble(file = basename(files), MB = round(file.size(files) / 1e6, 2)))
