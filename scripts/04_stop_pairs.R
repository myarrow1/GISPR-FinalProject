#===========================================================
# Step 4 of the data pipeline: stop pairs close enough for a transfer.
#
# Inputs:  outputs/night_stops_sf.rds, outputs/access_points_sf.rds,
#          outputs/night_stop_events.rds
# Output:  outputs/stop_pairs.rds  one row per directed pair (from_stop -> to_stop)
#          within the largest walking distance any setting allows (about 402 m).
#          A stop paired with itself (distance 0) is included: two routes at one stop.
#
# Distances are straight lines between access points, in metres. For a Link
# platform the distance is to the nearest entrance of its station.
#===========================================================
library(tidyverse)
library(sf)
library(here)
i_am("scripts/04_stop_pairs.R")

source(here("R", "transfer_settings.R"))

night_stops_sf    <- readRDS(here("outputs", "night_stops_sf.rds"))
access_points_sf  <- readRDS(here("outputs", "access_points_sf.rds"))
night_stop_events <- readRDS(here("outputs", "night_stop_events.rds"))

message("Largest transfer distance: ", round(max_transfer_dist_m, 1), " m")

stop_info <- night_stops_sf %>%
  st_drop_geometry() %>%
  select(stop_id, stop_name, mode, station_id)

#-----------------------------------------------------------
# 1. Access points within the largest distance of each other
#-----------------------------------------------------------
nearby <- st_is_within_distance(access_points_sf, access_points_sf, dist = max_transfer_dist_m)

xy <- st_coordinates(access_points_sf)
ap_pairs <- tibble(
  i = rep(seq_along(nearby), lengths(nearby)),
  j = unlist(nearby)
) %>%
  mutate(
    from_stop = access_points_sf$stop_id[i],
    to_stop   = access_points_sf$stop_id[j],
    dist_m    = sqrt((xy[i, "X"] - xy[j, "X"])^2 + (xy[i, "Y"] - xy[j, "Y"])^2)
  )
message("Access point pairs within range: ", nrow(ap_pairs))

#-----------------------------------------------------------
# 2. Stop pairs: shortest distance between their access points
#-----------------------------------------------------------
stop_pairs <- ap_pairs %>%
  group_by(from_stop, to_stop) %>%
  summarise(dist_m = min(dist_m), .groups = "drop") %>%
  left_join(stop_info %>% rename_with(~ paste0("from_", .x)), by = c("from_stop" = "from_stop_id")) %>%
  left_join(stop_info %>% rename_with(~ paste0("to_", .x)),   by = c("to_stop"   = "to_stop_id"))

#-----------------------------------------------------------
# 3. Pair type and Link extra time
#-----------------------------------------------------------
# Link <-> Link transfers only make sense inside one station (the lines share
# every other station), so Link pairs at different stations are dropped.
stop_pairs <- stop_pairs %>%
  mutate(
    from_link = from_mode == "link",
    to_link   = to_mode == "link",
    pair_type = case_when(
      from_link & to_link ~ "link-link",
      from_link           ~ "link-street",
      to_link             ~ "street-link",
      TRUE                ~ "street-street"
    ),
    extra_s = if_else(xor(from_link, to_link), link_extra_min * 60, 0)
  ) %>%
  filter(pair_type != "link-link" | from_station_id == to_station_id)

#-----------------------------------------------------------
# 4. Drop pairs that could only connect a route to itself
#-----------------------------------------------------------
# Routes serving each stop at night (any night)
stop_route_sets <- night_stop_events %>%
  distinct(stop_id, route_id) %>%
  group_by(stop_id) %>%
  summarise(routes = list(route_id), .groups = "drop")

stop_pairs <- stop_pairs %>%
  left_join(stop_route_sets %>% rename(from_routes = routes), by = c("from_stop" = "stop_id")) %>%
  left_join(stop_route_sets %>% rename(to_routes = routes),   by = c("to_stop" = "stop_id")) %>%
  mutate(n_routes = map2_int(from_routes, to_routes, ~ length(union(.x, .y)))) %>%
  filter(n_routes > 1) %>%
  select(from_stop, to_stop, dist_m, pair_type, extra_s,
         from_stop_name, to_stop_name, from_mode, to_mode, from_station_id, to_station_id)

#-----------------------------------------------------------
# 5. Checks
#-----------------------------------------------------------
message("Stop pairs kept: ", nrow(stop_pairs))
print(count(stop_pairs, pair_type))

# Pairs each walk/speed setting allows (the buffer does not affect distance)
pairs_by_setting <- transfer_settings %>%
  distinct(walk_min, speed_mph, max_dist_m) %>%
  mutate(
    pairs        = map_int(max_dist_m, ~ sum(stop_pairs$dist_m <= .x)),
    street_link  = map_int(max_dist_m, ~ sum(stop_pairs$dist_m <= .x &
                                               stop_pairs$pair_type %in% c("street-link", "link-street")))
  ) %>%
  arrange(max_dist_m) %>%
  mutate(max_dist_m = round(max_dist_m))
print(pairs_by_setting)

# Example: what is near Capitol Hill station?
message("Example: stops within range of Capitol Hill station platforms")
print(stop_pairs %>%
        filter(from_mode == "link", str_detect(from_stop_name, "Capitol Hill"), to_mode != "link") %>%
        distinct(to_stop_name, dist_m) %>%
        arrange(dist_m) %>%
        mutate(dist_m = round(dist_m)) %>%
        head(10))

#-----------------------------------------------------------
# 6. Save
#-----------------------------------------------------------
saveRDS(stop_pairs, here("outputs", "stop_pairs.rds"))
message("Saved outputs/stop_pairs.rds (",
        round(file.size(here("outputs", "stop_pairs.rds")) / 1e6, 2), " MB)")
