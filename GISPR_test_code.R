####NOTE: Some of the code below adapted from adapted from: https://r-transit.github.io/tidytransit/articles/servicepatterns.html
####I also have used AI to help write or debug code. I am trying to build this up logically, so I can continue to modify it.
#===========================================================
#Libraries used below
#===========================================================
library(tidyverse) # includes dplyr, ggplot2, lubridate, stringr
library(tidytransit) # R package tailored for GTFS processing
library(sf)
library(leaflet)
library(here)
i_am("GISPR_test_code.R") # anchors here() to gispr-project; open gispr-project.Rproj first
#===========================================================
#Load the merged Metro + ST gtfs
#Downloading, date cleanup, ID prefixing and merging now live in scripts/01_prepare_feeds.R.
#Run that script first (or again after the feeds change) to create outputs/merged_gtfs.rds.
#===========================================================
source(here("R", "gtfs_helpers.R")) # prefix_gtfs(), pad_t(), first_stop_times(), fix_calendar_dates()

merged_gtfs <- readRDS(here("outputs", "merged_gtfs.rds"))
head(merged_gtfs$agency)
#========================================================================================================
#service pattern plot
#adapted from: https://r-transit.github.io/tidytransit/articles/servicepatterns.html


# 1. Join dates with their service pattern definitions
date_servicepattern_table <- merged_gtfs$.$dates_servicepatterns %>% 
  left_join(merged_gtfs$.$servicepatterns, by = "servicepattern_id")

# 2. If you also need the raw calendar attributes (like start_date, end_date, 
# and weekly service flags) from kcm$calendar, join via service_id:
full_schedule_table <- date_servicepattern_table %>% 
  left_join(merged_gtfs$calendar, by = "service_id")

# 3. Build the table with the necessary weekday and Date formatting
plot_data <- full_schedule_table %>% 
  mutate(
    date = ymd(date), # Ensure 'date' is a Date object
    weekday = wday(date, label = TRUE, abbr = TRUE, week_start = 7) # Create the weekday column
  )

# 4. Run a ggplot
ggplot(plot_data) + 
  theme_bw() +  
  geom_point(aes(x = date, y = servicepattern_id, color = weekday), size = 1) +  
  scale_x_date(breaks = scales::date_breaks("1 month")) + 
  theme(legend.position = "bottom") +
  labs(
    x = "Date", 
    y = "Service Pattern ID", 
    color = "Day of Week"
  )



#====================================================================================
#Plot number of trips per day as calendar
#adapted from: https://r-transit.github.io/tidytransit/articles/servicepatterns.html

# 1. Map trips to service patterns via service_id
trips_servicepattern <- left_join(
  select(merged_gtfs$trips, trip_id, service_id), 
  merged_gtfs$.$servicepatterns, 
  by = "service_id"
)

# 2. Join with service pattern dates and count active trips per date
trip_dates <- left_join(
  merged_gtfs$.$dates_servicepatterns, 
  trips_servicepattern, 
  by = "servicepattern_id", 
  relationship = "many-to-many"
)

trip_dates_count <- trip_dates %>%   
  mutate(date = ymd(date)) %>% # Ensure date is a Date object
  group_by(date) %>%   
  summarise(count = dplyr::n(), .groups = "drop") 

# 3. Compute calendar grid positions for monthly faceting
trip_dates_count <- trip_dates_count %>%   
  mutate(
    weekday = wday(date, label = TRUE, abbr = TRUE, week_start = 7),         
    day_of_month = day(date),         
    first_day_of_month = wday(date - day_of_month, week_start = 7),         
    week_of_month = ceiling((day_of_month - as.numeric(weekday) - first_day_of_month) / 7),         
    month = month(date, label = TRUE, abbr = FALSE)
  )

# 4. Generate the calendar heatmap
ggplot(trip_dates_count, aes(x = weekday, y = -week_of_month)) +   
  theme_bw() +  
  facet_wrap(~month, ncol = 3) +  
  geom_tile(aes(fill = count, colour = "grey50")) +  
  geom_text(aes(label = day_of_month), size = 3, colour = "grey20") +  
  scale_fill_gradient(low = "cornsilk1", high = "DarkOrange", na.value = "white") +  
  scale_color_manual(guide = "none", values = "grey50") +  
  theme(
    axis.text.y = element_blank(), 
    axis.ticks.y = element_blank(),
    panel.grid = element_blank(),
    legend.position = "bottom"
  ) +  
  labs(x = NULL, y = NULL, fill = "# Trips") +  
  coord_fixed()


#====================================================================
# With so many service patterns, it can be hard to find calendar days that have all service operating
#This section of code maps trips to dates through service patterns to see daily service volume

trip_dates <- merged_gtfs$trips %>%
  select(trip_id, service_id) %>%
  left_join(merged_gtfs$.$servicepatterns, by = "service_id", relationship = "many-to-many") %>%
  left_join(merged_gtfs$.$dates_servicepatterns, by = "servicepattern_id", relationship = "many-to-many") %>%
  mutate(
    date = ymd(date),
    weekday = wday(date, label = TRUE, abbr = FALSE, week_start = 7)
  )

# Find the first full operating date for Weekdays, Saturday, and Sunday
# We define a "full" day as one of the earliest dates that achieves close to max daily trip volume for that day type
daily_trip_summary <- trip_dates %>%
  group_by(date, weekday) %>%
  summarise(total_trips = n_distinct(trip_id), .groups = "drop")

# Determine max trips per day type to filter out minor holiday schedules
max_trips_by_type <- daily_trip_summary %>%
  group_by(weekday) %>%
  summarise(max_trips = max(total_trips), .groups = "drop")

# Select the first date that reaches at least 95% of peak service for that day type
selected_dates_df <- daily_trip_summary %>%
  left_join(max_trips_by_type, by = "weekday") %>%
  filter(total_trips >= 0.95 * max_trips) %>%
  group_by(weekday) %>%
  summarise(first_full_date = min(date), .groups = "drop") %>%
  filter(weekday %in% c("Tuesday", "Saturday", "Sunday")) # Or pick Monday for weekday

# Print the selected dates nicely
print("First full operating dates selected:")
print(selected_dates_df)

# Store them as named variables for downstream filtering
target_dates <- setNames(as.character(selected_dates_df$first_full_date), selected_dates_df$weekday)


#=============================================================================
#For each day of the week, create a chart of number of trip starts by route by hour. 
#adapted from: https://r-transit.github.io/tidytransit/articles/servicepatterns.html

# Filter dates, map to trips, and join routes to get route_short_name
active_trips_on_target_dates <- merged_gtfs$.$dates_servicepatterns %>%
  mutate(date_char = as.character(ymd(date))) %>%
  filter(date_char %in% target_dates) %>%
  mutate(
    day_type = case_when(
      date_char == target_dates["Tuesday"] ~ "Weekday",
      date_char == target_dates["Saturday"] ~ "Saturday",
      date_char == target_dates["Sunday"] ~ "Sunday"
    )
  ) %>%
  left_join(merged_gtfs$.$servicepatterns, by = "servicepattern_id", relationship = "many-to-many") %>%
  left_join(merged_gtfs$trips %>% select(trip_id, route_id, service_id), by = "service_id", relationship = "many-to-many") %>%
  left_join(merged_gtfs$routes %>% select(route_id, route_short_name), by = "route_id") %>%
  select(trip_id, route_short_name, day_type)

# Join stop_times ONLY for the filtered subset of trips
# first_stop_times() takes each trip's lowest stop_sequence (feeds don't always start at 1)
trip_start_hours <- merged_gtfs$stop_times %>%
  filter(trip_id %in% active_trips_on_target_dates$trip_id) %>%
  first_stop_times() %>%
  inner_join(active_trips_on_target_dates, by = "trip_id") %>%
  mutate(
    # Extract leading digits before first colon to handle GTFS 24+ hour service (e.g., 25:30:00 -> 1)
    hour = as.numeric(sub(":.*", "", departure_time)) %% 24
  )

# Aggregate trip counts by day type, route_short_name, and hour
route_hourly_trips <- trip_start_hours %>%
  group_by(day_type, route_short_name, hour) %>%
  summarise(trip_count = n(), .groups = "drop")

# Extract top 20 routes and order factors by volume
top_routes_summary <- route_hourly_trips %>%
  filter(!is.na(route_short_name)) %>%
  group_by(route_short_name) %>%
  summarise(total = sum(trip_count, na.rm = TRUE), .groups = "drop") %>%
  slice_max(total, n = 20)

# Complete missing day/route/hour combinations with 0 for the top routes with NAs
day_order <- c("Weekday", "Saturday", "Sunday")

plot_data <- route_hourly_trips %>%
  filter(route_short_name %in% top_routes_summary$route_short_name) %>%
  complete(
    day_type = day_order,
    route_short_name = top_routes_summary$route_short_name,
    hour = 0:23,
    fill = list(trip_count = 0)
  ) %>%
  mutate(
    day_type = factor(day_type, levels = day_order),
    route_short_name = factor(route_short_name, levels = top_routes_summary$route_short_name)
  )

# Plot the faceted hourly distribution
ggplot(plot_data, aes(x = hour, y = trip_count,color = day_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  geom_point(
    data = ~ filter(.x, trip_count == 0),
    shape = 15,
    color = "black",
    size = 2
  ) +
  facet_grid(route_short_name ~ day_type) +  
  coord_cartesian(ylim = c(0, 20), clip = "off") +     # Locks y-axis from 0 to 20
  scale_x_continuous(breaks = seq(0, 23, by = 4), labels = paste0(seq(0, 23, by = 4), ":00")) +
  theme_bw() +
  labs(
    title = "Number of Trips by Route Day of Week, and Hour",
    subtitle = paste(
      "Grouped by Route/Line for the highest frequency routes at Sound Transit and King County Metro",
      "Black squares represent zero trips starts in that hour.",
      sep = "\n"
    ),
    x = "Hour of Day",
    y = "Number of Trips",
    color = "Day of Week"
  ) +
  theme(
    legend.position = "bottom",
    strip.text.y = element_text(angle = 0, size = 8, face = "bold"),
    strip.background = element_rect(fill = "gray95"),
    panel.grid.minor = element_blank()
  )

#=================================================================
#Identify all link stations entrances and map them

# 1. Filter to 1 Line and 2 Line
link_lines <- merged_gtfs$routes %>%
  filter(route_short_name %in% c("1 Line", "2 Line"))

# 2. Collect all stop_ids and stop_names served by trips on those Link lines
# Relational chain in GTFS: routes -> trips -> stop_times -> stops
link_stops <- merged_gtfs$trips %>%
  semi_join(link_lines, by = "route_id") %>%
  distinct(trip_id) %>%
  inner_join(merged_gtfs$stop_times, by = "trip_id") %>%
  distinct(stop_id) %>%
  left_join(
    merged_gtfs$stops %>% select(stop_id, stop_name),
    by = "stop_id"
  ) %>%
  distinct(stop_id, stop_name)

# 3. Identify parent stations (location_type == 1) linked to link stops

parent_station_ids <- merged_gtfs$stops %>%
  filter(stop_id %in% link_stops$stop_id, !is.na(parent_station)) %>% #Keeps only rows in merged_gtfs$stops that match a stop served by a Link line (link_stops$stop_id) and have a non-missing parent_station pointer.
  distinct(parent_station) %>% #Removes duplicate parent station references across multiple platforms, directions, or trips.
  pull(parent_station) %>%
  as.character()

link_stations <- merged_gtfs$stops %>%
  filter(
    location_type == 1 &   #Restricts results to GTFS parent station records rather than platforms (0), entrances (2), or generic nodes (3/4).
      (stop_id %in% parent_station_ids | stop_id %in% link_stops$stop_id)  #Matches stations referenced as a parent_station by a Link stop, or stations whose own stop_id already appeared directly in link_stops$stop_id
  ) %>%
  distinct(stop_id, .keep_all = TRUE)  #Keeps one row per unique stop_id while retaining all columns (stop_name, stop_lat, stop_lon, etc.) for downstream joins and labels.

all_station_ids <- unique(c(link_stations$stop_id, parent_station_ids))  #Combines the stop_id values found in link_stations with every ID recorded in parent_station_ids. unique() deduplicates the combined vector

# 4. Extract station entrances (location_type == 2) tied to Link stations
link_entrances_sf <- merged_gtfs$stops %>%
  filter(
    location_type == 2,
    parent_station %in% all_station_ids
  ) %>%   #Selects GTFS entrance/exit rows (location_type == 2) whose parent_station ID belongs to Link station set.
  left_join(
    link_stations %>% select(station_id = stop_id, station_name = stop_name),
    by = c("parent_station" = "station_id")
  ) %>%    #Attaches each parent station's stop_name (renamed to station_name) by matching parent_station on the entrance row to station_id (stop_id) on link_stations. Using left_join() keeps entrance rows even if a parent station name is missing.
  filter(!is.na(stop_lon), !is.na(stop_lat)) %>%  #Drops rows lacking longitude or latitude so st_as_sf() does not fail or create invalid geometries.
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326, remove = FALSE)  #Converts the table into a spatial sf point object in WGS84 (EPSG:4326), while remove = FALSE keeps stop_lon and stop_lat as regular attribute columns alongside geometry.

print(link_entrances_sf)

#Create line sf geometries for two link lines

link_shapes_sf <- get_route_shapes_sf(merged_gtfs) %>%
  filter(route_id %in% link_lines$route_id) %>%
  mutate(agency = "ST") #Builds spatial line geometries for routes in merged_gtfs using its default single-argument signature.

leaflet() %>%
  addProviderTiles(providers$Esri.WorldGrayCanvas) %>%  #Adds a muted light-gray reference basemap so colored transit layers stand out cleanly.
  addPolylines(data = link_shapes_sf, label = ~route_short_name) %>% #Draws the Link line geometries and configures hover labels to show each route's route_short_name (1 Line / 2 Line).
  addCircleMarkers(
    data = link_entrances_sf,
    radius = 5,
    color = "#1B9E77",
    label = ~stop_name
  )

# Discrete color palette for 1 Line and 2 Line
link_pal <- colorFactor(
  palette = c("1 Line" = "#28813F", "2 Line" = "#0078AE"),
  domain = c("1 Line", "2 Line")
)

entrance_color <- "#D95F02"

leaflet() %>%
  addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
  addPolylines(
    data = link_shapes_sf,
    color = ~link_pal(route_short_name),
    weight = 3.5,
    opacity = 0.9,
    label = ~route_short_name
  ) %>%
  addCircleMarkers(
    data = link_entrances_sf,
    radius = 5,
    color = entrance_color,
    fillColor = entrance_color,
    fillOpacity = 0.9,
    label = ~stop_name
  ) %>%
  addLegend(
    position = "bottomright",
    pal = link_pal,
    values = link_shapes_sf$route_short_name,
    title = "Link Light Rail"
  ) %>%
  addLegend(
    position = "bottomright",
    colors = entrance_color,
    labels = "Station Entrances",
    opacity = 0.9
  )

#==================================================================

#Find all bus routes that have trip that are active between 9p and 6am on a target date
# pad_t() (in R/gtfs_helpers.R) normalizes GTFS times to "HH:MM:SS" so string comparisons work.

# Use the full-service Tuesday picked above, so the date always falls inside the current feed.
# (Step 2 will replace this with the Wed-Mon service-night dates.)
d <- as.Date(target_dates[["Tuesday"]])
dow <- tolower(weekdays(d))

# calendar and calendar_dates hold Date objects (see fix_calendar_dates()), so compare directly
cal_svc <- merged_gtfs$calendar %>%
  filter(
    start_date <= d,
    end_date >= d,
    .data[[dow]] == 1
  ) %>%
  pull(service_id)

cd_on_d <- merged_gtfs$calendar_dates %>%
  filter(date == d)

active_svc <- setdiff(
  unique(c(cal_svc, filter(cd_on_d, exception_type == 1)$service_id)),
  filter(cd_on_d, exception_type == 2)$service_id
)

night_bus_routes <- merged_gtfs$trips %>%
  filter(service_id %in% active_svc) %>%
  select(trip_id, route_id) %>%
  distinct() %>%
  inner_join(merged_gtfs$stop_times %>% select(trip_id, arrival_time, departure_time), by = "trip_id") %>%
  mutate(t = coalesce(pad_t(departure_time), pad_t(arrival_time))) %>%
  filter(!is.na(t), (t >= "21:00:00" & t < "30:00:00") | t < "06:00:00") %>%
  distinct(route_id) %>%
  inner_join(
    merged_gtfs$routes %>%
      filter(route_type == 3) %>%
      distinct(route_id, route_short_name, route_long_name, route_type),
    by = "route_id"
  )
print(night_bus_routes)


#==============================================================================

#Create transfer hubs: identify where active transit routes physically cross each other and builds a summary table of those intersection points with coordinates and route lists.

#using the "1 Line" and "2 Line" light rail station entrances (link_entrances_sf) plus stops on active night bus routes (night_bus_routes), identify groupings of stops and station entrances that allow transfers in 2 to 7 min window from the arrival_time of the first bus/train that arrives to the   

