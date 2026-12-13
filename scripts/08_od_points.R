#===========================================================
# Step 8 of the data pipeline: origin and destination points for the travel-time tab.
#
# Each night activity area (origins) and destination area gets up to 10 points.
# A point is a hub: a Link station, or a group of bus/streetcar stops within 50 m
# of each other (R/stop_hubs.R), with the two sides of an intersection merged when
# they are further apart. A trip may start or end at any stop of the hub, whichever
# direction it serves.
#
# Points are picked from hubs near the area's centre:
#   - within 800 m of the centre (1 km if there are not 10 within 800 m)
#   - the 10 hubs with the most night arrivals plus departures
#   - at least 6 departures a night, so a point has some service
#   - where areas overlap (e.g. Downtown and Pioneer Square), a hub belongs to the
#     area with the nearest centre, so no hub is a point of two areas
#
# Inputs:  outputs/night_stops_sf.rds, outputs/night_stop_events.rds
# Outputs: outputs/od_points.rds       one row per area and point, with its stop_ids
#          outputs/od_points_map.html  map of the areas and points, for review
#===========================================================
library(tidyverse)
library(sf)
library(leaflet)
library(here)
i_am("scripts/08_od_points.R")

source(here("R", "stop_hubs.R"))

night_stops_sf    <- readRDS(here("outputs", "night_stops_sf.rds"))
night_stop_events <- readRDS(here("outputs", "night_stop_events.rds"))

points_per_area <- 10
search_m        <- 800    # first search radius around the area's centre
search_max_m    <- 1000   # used when fewer than 10 points are found within search_m
min_departures  <- 6      # a point needs at least this many departures a night (one every 2 hours)

#-----------------------------------------------------------
# 1. Area centres
#-----------------------------------------------------------
# One centre per area, at the heart of its nightlife or its transit centre.
# Downtown, Ballard and Columbia City are both origins and destinations and use the same points.
areas <- tribble(
  ~area,                ~origin, ~destination, ~centre,                                   ~lat,     ~lng,
  "Capitol Hill",       TRUE,    FALSE,        "Broadway & E Pine St",                    47.6157, -122.3207,
  "Belltown",           TRUE,    FALSE,        "2nd Ave & Bell St",                       47.6140, -122.3448,
  "Fremont",            TRUE,    FALSE,        "Fremont Ave N & N 35th St",               47.6505, -122.3500,
  "U District",         TRUE,    FALSE,        "University Way NE & NE 45th St",          47.6612, -122.3132,
  "Pioneer Square",     TRUE,    FALSE,        "Occidental Park",                         47.6006, -122.3333,
  "Ballard",            TRUE,    TRUE,         "NW Market St & Ballard Ave NW",           47.6686, -122.3845,
  "Downtown",           TRUE,    TRUE,         "3rd Ave & Pike St",                       47.6097, -122.3383,
  "Columbia City",      TRUE,    TRUE,         "Rainier Ave S & S Edmunds St",            47.5597, -122.2856,
  "Georgetown",         TRUE,    FALSE,        "Airport Way S & S Vale St",               47.5479, -122.3215,
  "West Seattle - Alki", TRUE,   FALSE,        "Alki Ave SW & 61st Ave SW",               47.5813, -122.4091,
  "Lower Queen Anne",   TRUE,    FALSE,        "Queen Anne Ave N & Mercer St",            47.6247, -122.3566,
  "SODO",               TRUE,    FALSE,        "1st Ave S & S Lander St",                 47.5797, -122.3343,
  "West Seattle",       FALSE,   TRUE,         "California Ave SW & SW Alaska St",        47.5612, -122.3868,
  "Northgate",          FALSE,   TRUE,         "Northgate station",                       47.7063, -122.3284,
  "Rainier Beach",      FALSE,   TRUE,         "Rainier Beach station",                   47.5223, -122.2794,
  "Renton",             FALSE,   TRUE,         "Renton Transit Center",                   47.4809, -122.2085,
  "Bellevue",           FALSE,   TRUE,         "Bellevue Transit Center",                 47.6155, -122.1955,
  "Shoreline",          FALSE,   TRUE,         "Aurora Ave N & N 175th St",               47.7556, -122.3447,
  "Bothell",            FALSE,   TRUE,         "Bothell Way NE & Main St",                47.7602, -122.2055,
  "Tukwila",            FALSE,   TRUE,         "Tukwila International Blvd station",      47.4641, -122.2881,
  "Burien",             FALSE,   TRUE,         "Burien Transit Center",                   47.4701, -122.3390,
  "Redmond",            FALSE,   TRUE,         "Downtown Redmond station",                47.6716, -122.1186
)

areas_sf <- st_as_sf(areas, coords = c("lng", "lat"), crs = 4326, remove = FALSE) %>%
  st_transform(st_crs(night_stops_sf))

#-----------------------------------------------------------
# 2. Hubs with their night arrivals and departures
#-----------------------------------------------------------
# Between 18:00 and 06:00, averaged over the four nights:
#   departures: boardings allowed (pickup_type not 1)
#   arrivals:   alightings allowed (drop_off_type not 1)
n_nights <- n_distinct(night_stop_events$night)
stop_activity <- night_stop_events %>%
  group_by(stop_id) %>%
  summarise(
    departures = sum(coalesce(pickup_type, 0L) != 1L & dep_s >= 0 & dep_s < 12 * 3600) / n_nights,
    arrivals   = sum(coalesce(drop_off_type, 0L) != 1L & arr_s >= 0 & arr_s < 12 * 3600) / n_nights,
    .groups = "drop"
  )

stop_hub <- build_stop_hubs(night_stops_sf)

#-----------------------------------------------------------
# Merge the two sides of an intersection into one point
#-----------------------------------------------------------
# Stops on opposite sides of a wide street can be more than 50 m apart and so form two
# hubs with the same intersection name (e.g. two "3rd Ave & Virginia St" hubs). Hubs
# that share a name and are within merge_max_m of each other become one point.
# Names match whichever order the streets are in ("Pike St & 3rd Ave" is
# "3rd Ave & Pike St") and ignore bay numbers, so the bus bays of a Link station
# ("Northgate Station - Bay 1") join the station ("Northgate station").
merge_max_m <- 200

intersection_key <- function(name) {
  name %>%
    str_to_lower() %>%
    str_remove(" - bay .*$") %>%
    str_replace_all("int'l", "international") %>%   # "Tukwila Int'l Blvd station"
    str_split(" & ") %>%
    map_chr(~ paste(sort(str_trim(.x)), collapse = " & "))
}

named_stops <- night_stops_sf %>%
  left_join(stop_hub, by = "stop_id") %>%
  mutate(key = intersection_key(if_else(mode == "link", paste(station_name, "station"), stop_name)))

hub_centres <- named_stops %>%
  group_by(hub_id) %>%
  summarise(do_union = TRUE, .groups = "drop") %>%
  st_centroid()

# Pairs of hubs with a stop name in common, close enough to be one place
same_name <- named_stops %>%
  st_drop_geometry() %>%
  distinct(hub_id, key) %>%
  inner_join(., ., by = "key", suffix = c("_a", "_b"), relationship = "many-to-many") %>%
  filter(hub_id_a < hub_id_b) %>%
  distinct(hub_id_a, hub_id_b)
idx_a <- match(same_name$hub_id_a, hub_centres$hub_id)
idx_b <- match(same_name$hub_id_b, hub_centres$hub_id)
same_name <- same_name[as.numeric(st_distance(hub_centres[idx_a, ], hub_centres[idx_b, ],
                                              by_element = TRUE)) <= merge_max_m, ]

# Join the pairs into groups (union-find). A group with a Link station takes the
# station's id, so it is named after the station; otherwise it takes its first hub's id.
parent <- setNames(hub_centres$hub_id, hub_centres$hub_id)
find_root <- function(h) { while (parent[[h]] != h) h <- parent[[h]]; h }
for (k in seq_len(nrow(same_name))) {
  ra <- find_root(same_name$hub_id_a[k])
  rb <- find_root(same_name$hub_id_b[k])
  if (ra == rb) next
  if (startsWith(rb, "S")) parent[[ra]] <- rb else parent[[rb]] <- ra
}
merged_id <- vapply(names(parent), find_root, character(1))
stop_hub <- stop_hub %>%
  mutate(hub_id = coalesce(unname(merged_id[hub_id]), hub_id))
message("Intersections merged across the street: ", nrow(same_name), " hub pairs")

stop_info <- night_stops_sf %>%
  left_join(stop_hub, by = "stop_id") %>%
  left_join(stop_activity, by = "stop_id") %>%
  mutate(departures = coalesce(departures, 0), arrivals = coalesce(arrivals, 0),
         activity = arrivals + departures)

hubs <- stop_info %>%
  group_by(hub_id) %>%
  summarise(
    is_link    = any(mode == "link"),
    point_name = if_else(is_link, paste(first(na.omit(station_name)), "station"),
                         stop_name[which.max(activity)]),
    departures = sum(departures),
    arrivals   = sum(arrivals),
    activity   = sum(activity),
    stop_ids   = list(stop_id),
    routes     = paste(sort(unique(unlist(str_split(routes, ", ")))), collapse = ", "),
    do_union   = TRUE,
    .groups    = "drop"
  ) %>%
  st_centroid() %>%
  filter(departures >= min_departures)

# The area each hub belongs to: the one with the nearest centre
hubs$nearest_area <- areas$area[st_nearest_feature(hubs, areas_sf)]

#-----------------------------------------------------------
# 3. Pick the points in each area
#-----------------------------------------------------------
pick_points <- function(centre) {
  cand <- hubs %>%
    mutate(dist_m = as.numeric(st_distance(geometry, centre))) %>%
    filter(dist_m <= search_max_m, nearest_area == centre$area) %>%
    arrange(desc(activity))

  # The busiest hubs within search_m; if there are not enough, the busiest within search_max_m
  near <- filter(cand, dist_m <= search_m)
  if (nrow(near) < points_per_area) near <- cand
  near %>% slice_head(n = points_per_area) %>% mutate(rank = row_number())
}

od_points <- areas_sf %>%
  st_drop_geometry() %>%
  mutate(points = map(seq_len(n()), ~ pick_points(areas_sf[.x, ]))) %>%
  select(area, origin, destination, points) %>%
  unnest(points) %>%
  st_as_sf() %>%
  st_transform(4326) %>%
  mutate(lng = st_coordinates(.)[, 1], lat = st_coordinates(.)[, 2]) %>%
  st_drop_geometry() %>%
  mutate(point_id = paste(area, rank, sep = "_")) %>%
  select(area, origin, destination, point_id, rank, hub_id, point_name, is_link,
         arrivals, departures, activity, dist_m, routes, stop_ids, lng, lat) %>%
  as_tibble()

#-----------------------------------------------------------
# 4. Checks
#-----------------------------------------------------------
summary_tbl <- od_points %>%
  group_by(area) %>%
  summarise(points = n(), link = sum(is_link), farthest_m = round(max(dist_m)),
            least_activity = round(min(activity)), .groups = "drop") %>%
  left_join(areas %>% select(area, origin, destination), by = "area") %>%
  arrange(desc(origin), area)
print(summary_tbl, n = Inf)

short <- summary_tbl %>% filter(points < points_per_area)
if (nrow(short) > 0) {
  message("Areas with fewer than ", points_per_area, " points within ", search_max_m, " m: ",
          paste0(short$area, " (", short$points, ")", collapse = ", "))
}

# A hub should not be a point of two areas
dup <- od_points %>% count(hub_id) %>% filter(n > 1)
if (nrow(dup) > 0) message("Hubs used by more than one area: ", nrow(dup))

#-----------------------------------------------------------
# 5. Review map
#-----------------------------------------------------------
role_colour <- function(origin, destination) {
  case_when(origin & destination ~ "#FFFFFF", origin ~ "#00E5FF", TRUE ~ "#FF4FD8")
}

review_map <- leaflet(od_points) %>%
  addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
  addCircles(data = areas, lng = ~lng, lat = ~lat, radius = search_m,
             color = ~role_colour(origin, destination), weight = 1, fillOpacity = 0.04,
             label = ~paste0(area, " (centre: ", centre, ")")) %>%
  addCircleMarkers(lng = ~lng, lat = ~lat, radius = ~if_else(is_link, 7, 5),
                   color = "#222222", weight = 1, fillOpacity = 0.9,
                   fillColor = ~role_colour(origin, destination),
                   label = ~paste0(area, " #", rank, ": ", point_name, " (",
                                   round(arrivals), " arrivals and ", round(departures), " departures a night; routes ", routes, ")")) %>%
  addLabelOnlyMarkers(data = areas, lng = ~lng, lat = ~lat, label = ~area,
                      labelOptions = labelOptions(noHide = TRUE, direction = "top",
                                                  textOnly = TRUE,
                                                  style = list("font-weight" = "bold"))) %>%
  addLegend(colors = c("#00E5FF", "#FF4FD8", "#FFFFFF"),
            labels = c("Night activity area (origin)", "Destination", "Both"),
            opacity = 1, position = "bottomright")

htmlwidgets::saveWidget(review_map, here("outputs", "od_points_map.html"),
                        selfcontained = FALSE, title = "Travel-time points")

#-----------------------------------------------------------
# 6. Save
#-----------------------------------------------------------
saveRDS(od_points, here("outputs", "od_points.rds"))
message("Saved outputs/od_points.rds (", nrow(od_points), " points in ", n_distinct(od_points$area),
        " areas) and outputs/od_points_map.html")
