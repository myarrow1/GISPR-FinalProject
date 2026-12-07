#===========================================================
# Step 4b of the data pipeline: shared-corridor filter.
#
# Where two routes run along the same corridor, a transfer between them is only
# useful where they split. For every pair of route patterns (shapes) this script
# finds stretches where one route's stops lie along the other route's path, and
# lists the stops where transfers should be dropped. Each transfer A -> B is
# checked from both sides.
#
# Arrival side: A's stops along B's path.
#   - same direction (A moves forward along B's path): keep only the LAST shared
#     stop, where the routes split. Earlier shared stops are dropped.
#   - opposite direction (A moves backward along B's path): keep only the FIRST
#     shared stop, where A joins the stretch and B leaves it. Later shared stops
#     would mean doubling back.
# Departure side: B's stops along A's path.
#   - in either direction, boarding B is kept only at the LAST stop of B's shared
#     stretch, where B leaves A's path. Boarding earlier means B keeps running along
#     A's path: the rider could have stayed on A, or is doubling back. This also
#     catches turnbacks at terminals whose arrival and departure platforms are too
#     far apart for the arrival-side check (e.g. Lynnwood City Center).
# Stretches shorter than corridor_min_stops stops are not corridors: nothing dropped.
#
# Inputs:  outputs/merged_gtfs.rds, outputs/night_trips.rds, outputs/route_shapes_sf.rds
# Outputs: outputs/corridor_drops.rds  side ("arrival"/"departure"), shape at the stop,
#                                      stop_id, other_shape: combinations to drop
#          outputs/corridors.rds       one row per shared stretch, for checking and mapping
#===========================================================
library(tidyverse)
library(sf)
library(here)
i_am("scripts/04b_corridor_filter.R")

source(here("R", "transfer_settings.R"))

merged_gtfs     <- readRDS(here("outputs", "merged_gtfs.rds"))
night_trips     <- readRDS(here("outputs", "night_trips.rds"))
route_shapes_sf <- readRDS(here("outputs", "route_shapes_sf.rds"))

crs_metres <- 32610

#-----------------------------------------------------------
# 1. One stop sequence per pattern (shape)
#-----------------------------------------------------------
# Use the night trip with the most stops for each shape
shape_trips <- night_trips %>%
  distinct(shape_id, route_id, route_short_name, trip_id)

trip_stop_counts <- merged_gtfs$stop_times %>%
  filter(trip_id %in% shape_trips$trip_id) %>%
  count(trip_id, name = "n_stops")

rep_trips <- shape_trips %>%
  left_join(trip_stop_counts, by = "trip_id") %>%
  group_by(shape_id) %>%
  slice_max(n_stops, n = 1, with_ties = FALSE) %>%
  ungroup()

pattern_stops <- merged_gtfs$stop_times %>%
  filter(trip_id %in% rep_trips$trip_id) %>%
  select(trip_id, stop_id, stop_sequence) %>%
  inner_join(rep_trips %>% select(trip_id, shape_id, route_id, route_short_name), by = "trip_id") %>%
  arrange(shape_id, stop_sequence) %>%
  group_by(shape_id) %>%
  mutate(k = row_number(), n_pattern_stops = n()) %>%
  ungroup() %>%
  select(shape_id, route_id, route_short_name, k, n_pattern_stops, stop_id)

message("Patterns: ", n_distinct(pattern_stops$shape_id),
        ", pattern stops: ", nrow(pattern_stops))

#-----------------------------------------------------------
# 2. Which stops lie along which other route paths
#-----------------------------------------------------------
stop_pts <- merged_gtfs$stops %>%
  filter(stop_id %in% pattern_stops$stop_id) %>%
  select(stop_id, stop_name, stop_lat, stop_lon) %>%
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326) %>%
  st_transform(crs_metres)

shapes_m <- route_shapes_sf %>%
  select(shape_id, route_id) %>%
  st_transform(crs_metres)

near <- st_is_within_distance(stop_pts, shapes_m, dist = corridor_match_m)
near_tbl <- tibble(
  stop_id     = rep(stop_pts$stop_id, lengths(near)),
  shape_to    = shapes_m$shape_id[unlist(near)],
  route_to    = shapes_m$route_id[unlist(near)]
)

# Every stop of pattern P that lies along the path of a pattern Q of another route
along <- pattern_stops %>%
  rename(shape_from = shape_id, route_from = route_id) %>%
  inner_join(near_tbl, by = "stop_id", relationship = "many-to-many") %>%
  filter(route_from != route_to)

# Position of each stop along Q's path, in metres from Q's start
along$m <- st_line_project(
  st_geometry(shapes_m)[match(along$shape_to, shapes_m$shape_id)],
  st_geometry(stop_pts)[match(along$stop_id, stop_pts$stop_id)]
)

#-----------------------------------------------------------
# 3. Shared stretches (runs) and their direction
#-----------------------------------------------------------
# A run is a set of consecutive stops of P along Q's path, all moving the same way
# along Q. A gap in P's stops, or a change in direction, starts a new run.
runs <- along %>%
  arrange(shape_from, shape_to, k) %>%
  group_by(shape_from, shape_to) %>%
  mutate(
    new_segment = row_number() == 1 | k != lag(k) + 1,
    segment     = cumsum(new_segment)
  ) %>%
  group_by(shape_from, shape_to, segment) %>%
  mutate(
    step = sign(m - lag(m)),
    step = if_else(step == 0, NA_real_, step)
  ) %>%
  fill(step, .direction = "downup") %>%
  mutate(
    new_run = row_number() == 1 | (!is.na(step) & !is.na(lag(step)) & step != lag(step))
  ) %>%
  group_by(shape_from, shape_to) %>%
  mutate(run = cumsum(new_run)) %>%
  group_by(shape_from, shape_to, run) %>%
  mutate(
    run_stops = n(),
    direction = if_else(sum(step, na.rm = TRUE) >= 0, "same", "opposite"),
    first_k   = min(k),
    last_k    = max(k)
  ) %>%
  ungroup()

corridor_stops <- runs %>% filter(run_stops >= corridor_min_stops)

#-----------------------------------------------------------
# 4. Arrival stops to drop
#-----------------------------------------------------------
# In corridor_stops, shape_from is the route whose stops are checked and shape_to
# is the other route's path.
arrival_drops <- corridor_stops %>%
  filter((direction == "same"     & k != last_k) |
         (direction == "opposite" & k != first_k)) %>%
  distinct(shape = shape_from, stop_id, other_shape = shape_to, direction) %>%
  mutate(side = "arrival")

departure_drops <- corridor_stops %>%
  filter(k != last_k) %>%
  distinct(shape = shape_from, stop_id, other_shape = shape_to, direction) %>%
  mutate(side = "departure")

corridor_drops <- bind_rows(arrival_drops, departure_drops) %>%
  select(side, shape, stop_id, other_shape, direction)

# One row per corridor, for checking and mapping
stop_names <- st_drop_geometry(stop_pts) %>% select(stop_id, stop_name)
corridors <- corridor_stops %>%
  group_by(shape_from, route_from, route_short_name, shape_to, route_to, run, direction, run_stops) %>%
  summarise(
    first_stop = stop_id[which.min(k)],
    last_stop  = stop_id[which.max(k)],
    .groups = "drop"
  ) %>%
  left_join(stop_names %>% rename(first_stop_name = stop_name), by = c("first_stop" = "stop_id")) %>%
  left_join(stop_names %>% rename(last_stop_name = stop_name),  by = c("last_stop" = "stop_id")) %>%
  left_join(rep_trips %>% distinct(shape_id, route_short_name_to = route_short_name),
            by = c("shape_to" = "shape_id")) %>%
  select(route_from = route_short_name, route_to = route_short_name_to, direction, run_stops,
         first_stop_name, last_stop_name, shape_from, shape_to, first_stop, last_stop)

#-----------------------------------------------------------
# 5. Checks
#-----------------------------------------------------------
message("Shared stretches of ", corridor_min_stops, "+ stops: ", nrow(corridors))
print(count(corridors, direction))
message("Stop / pattern combinations dropped: ", nrow(arrival_drops), " arrival side, ",
        nrow(departure_drops), " departure side")

message("Link 1 Line <-> 2 Line:")
print(corridors %>%
        filter(route_from %in% c("1 Line", "2 Line"), route_to %in% c("1 Line", "2 Line")) %>%
        select(route_from, route_to, direction, run_stops, first_stop_name, last_stop_name),
      n = Inf)

message("Longest bus corridors:")
print(corridors %>%
        filter(!route_from %in% c("1 Line", "2 Line"), !route_to %in% c("1 Line", "2 Line")) %>%
        arrange(desc(run_stops)) %>%
        select(route_from, route_to, direction, run_stops, first_stop_name, last_stop_name) %>%
        head(10))

#-----------------------------------------------------------
# 6. Save
#-----------------------------------------------------------
saveRDS(corridor_drops, here("outputs", "corridor_drops.rds"))
saveRDS(corridors,      here("outputs", "corridors.rds"))
message("Saved outputs/corridor_drops.rds and outputs/corridors.rds")
