#===========================================================
# Step 2 of the data pipeline: build the four "service nights"
# (18:00 on the evening date to 06:00 the next morning) from the merged feed.
#
# Input:  outputs/merged_gtfs.rds          (from 01_prepare_feeds.R)
# Output: outputs/night_trips.rds          one row per trip run that is in service during a night
#         outputs/night_stop_events.rds    one row per stop arrival/departure inside a night window
#         outputs/tt_stop_events.rds       the same, extended to 08:00, for travel times (step 9)
#
# Night clock: every time is stored as seconds since 18:00 on the evening date,
# so 0 = 18:00, 21600 = 00:00 (midnight), 43200 = 06:00 the next morning.
#===========================================================
library(tidyverse)
library(tidytransit)
library(here)
i_am("scripts/02_service_nights.R")

source(here("R", "gtfs_helpers.R"))

merged_gtfs <- readRDS(here("outputs", "merged_gtfs.rds"))

#-----------------------------------------------------------
# Settings
#-----------------------------------------------------------
# One holiday-free Wed-Mon week, inside the period both feeds cover (2026-08-31 to 2027-03-28)
nights <- tibble(
  night        = c("Weekday", "Friday", "Saturday", "Sunday"),
  evening_date = as.Date(c("2026-12-09", "2026-12-11", "2026-12-12", "2026-12-13"))
) %>%
  mutate(morning_date = evening_date + 1)

night_start_s  <- 18 * 3600   # 18:00 on the evening date
night_length_s <- 12 * 3600   # until 06:00 the next morning
tt_length_s    <- 14 * 3600   # travel times (step 9) also use trips until 08:00, so late
                               # departures have connections to finish their journeys

# A weekday during the school winter break. KCM services that run on the Weekday
# evening date but not on this date are treated as school-day-only trips and dropped.
school_break_date <- as.Date("2026-12-23")   # Wednesday 23 December 2026

#-----------------------------------------------------------
# Helper tables
#-----------------------------------------------------------
# service_id <-> date, via tidytransit's service patterns
service_dates <- merged_gtfs$.$servicepatterns %>%
  inner_join(merged_gtfs$.$dates_servicepatterns,
             by = "servicepattern_id", relationship = "many-to-many") %>%
  select(service_id, date)

services_on <- function(d) {
  service_dates %>% filter(date == d) %>% pull(service_id) %>% unique()
}

routes_info <- merged_gtfs$routes %>%
  left_join(merged_gtfs$agency %>% select(agency_id, agency_name), by = "agency_id") %>%
  mutate(feed = if_else(str_starts(route_id, "1"), "KCM", "ST")) %>%
  select(route_id, route_short_name, route_desc, route_type, agency_name, feed)

trips_info <- merged_gtfs$trips %>%
  select(trip_id, service_id, route_id, direction_id, shape_id, trip_headsign) %>%
  left_join(routes_info, by = "route_id")

#-----------------------------------------------------------
# 1. Check the chosen dates are typical full-service days
#-----------------------------------------------------------
# Compare each date's trip count with the most common count for that weekday,
# separately for each feed, within 4 weeks either side of the chosen week.
# (The most common count is used instead of the maximum because special-event
#  weekends, e.g. extra Link trips, would otherwise set the bar too high.
#  The 4-week window keeps other schedule periods in the feed out of the comparison.)
daily_trips <- trips_info %>%
  select(trip_id, service_id, feed) %>%
  inner_join(service_dates, by = "service_id", relationship = "many-to-many") %>%
  count(feed, date, name = "trips")

overlap <- daily_trips %>%
  group_by(feed) %>%
  summarise(first = min(date), last = max(date)) %>%
  summarise(first = max(first), last = min(last))

chosen_dates <- sort(unique(c(nights$evening_date, nights$morning_date)))

typical_trips <- daily_trips %>%
  filter(between(date, min(chosen_dates) - 28, max(chosen_dates) + 28)) %>%
  mutate(weekday = wday(date, label = TRUE, abbr = FALSE)) %>%
  count(feed, weekday, trips) %>%
  group_by(feed, weekday) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  select(feed, weekday, typical_trips = trips)

date_check <- daily_trips %>%
  filter(date %in% chosen_dates) %>%
  mutate(weekday = wday(date, label = TRUE, abbr = FALSE)) %>%
  left_join(typical_trips, by = c("feed", "weekday")) %>%
  mutate(pct_of_typical = round(100 * trips / typical_trips, 1))

message("Both feeds cover ", overlap$first, " to ", overlap$last)
print(date_check, n = Inf)
if (any(abs(date_check$pct_of_typical - 100) > 5)) {
  warning("At least one chosen date differs from a typical day by more than 5%. Check date_check.")
}

#-----------------------------------------------------------
# 2. Routes and trips to leave out
#-----------------------------------------------------------
# Leave out:
#   - the water taxi (route_type 4)
#   - Sounder commuter rail, N and S Lines (route_type 2)
#   - the T Line in Tacoma (ST feed, route_type 0)
# Kept: Link 1 and 2 Lines, and the Seattle Streetcar (route_type 0 in the KCM feed).
excluded_routes <- routes_info %>%
  filter(route_type == 4 |
           route_type == 2 |
           (feed == "ST" & route_short_name == "T Line"))
message("Excluded routes:")
print(excluded_routes %>% select(route_short_name, route_desc))

# School-day-only KCM services
school_services <- setdiff(
  services_on(nights$evening_date[nights$night == "Weekday"]),
  services_on(school_break_date)
)
school_services <- intersect(school_services, trips_info$service_id[trips_info$feed == "KCM"])
message("School-day-only services dropped: ", length(school_services), ". Routes affected:")
print(trips_info %>% filter(service_id %in% school_services) %>% count(route_short_name, name = "trips"))

trips_kept <- trips_info %>%
  filter(!route_id %in% excluded_routes$route_id,
         !service_id %in% school_services)

# Sound Transit Express routes present (operated by Metro, so they come from the KCM feed)
message("ST Express routes in the feed: ",
        paste(sort(unique(trips_kept$route_short_name[trips_kept$agency_name == "Sound Transit" &
                                                      trips_kept$route_type == 3 &
                                                      trips_kept$feed == "KCM"])),
              collapse = ", "))

#-----------------------------------------------------------
# 3. Build each night
#-----------------------------------------------------------
# For a night starting on evening date D:
#   - trips of D's services: GTFS time t -> night clock t - 18:00
#     (GTFS times past 24:00, e.g. 25:30, are already after midnight)
#   - trips of D+1's services: GTFS time t -> night clock t + 24:00 - 18:00
# A trip run is kept if any part of it falls inside 0 to 12 hours on the night clock.
# The same trip_id can run on several dates, so each run gets run_id = trip_id + service date.

stop_times <- merged_gtfs$stop_times %>%
  filter(trip_id %in% trips_kept$trip_id) %>%
  transmute(trip_id, stop_id, stop_sequence,
            arr = as.integer(arrival_time),
            dep = as.integer(departure_time),
            pickup_type, drop_off_type)

build_night <- function(night_name, evening_date, morning_date) {
  runs <- bind_rows(
    trips_kept %>%
      filter(service_id %in% services_on(evening_date)) %>%
      mutate(service_date = evening_date, offset_s = -night_start_s),
    trips_kept %>%
      filter(service_id %in% services_on(morning_date)) %>%
      mutate(service_date = morning_date, offset_s = 24L * 3600L - night_start_s)
  ) %>%
    mutate(night = night_name,
           run_id = paste(trip_id, format(service_date, "%Y%m%d"), sep = "_"))

  events <- runs %>%
    select(night, run_id, trip_id, service_date, offset_s, route_id, direction_id) %>%
    inner_join(stop_times, by = "trip_id", relationship = "many-to-many") %>%
    mutate(arr_s = as.integer(arr + offset_s),
           dep_s = as.integer(dep + offset_s))

  # Trip span on the night clock; keep runs that overlap the window
  all_spans <- events %>%
    group_by(run_id) %>%
    summarise(start_s = min(dep_s), end_s = max(arr_s), .groups = "drop")
  run_spans <- all_spans %>% filter(end_s >= 0, start_s < night_length_s)
  tt_spans  <- all_spans %>% filter(end_s >= 0, start_s < tt_length_s)

  night_trips <- runs %>%
    inner_join(run_spans, by = "run_id") %>%
    select(night, run_id, trip_id, service_id, service_date, route_id, route_short_name,
           agency_name, route_type, direction_id, shape_id, trip_headsign, start_s, end_s)

  # Keep only the stop events inside the window
  night_events <- events %>%
    filter(run_id %in% run_spans$run_id,
           dep_s >= 0, arr_s < night_length_s) %>%
    select(night, run_id, trip_id, route_id, direction_id, stop_id, stop_sequence,
           arr_s, dep_s, pickup_type, drop_off_type)

  # The same, extended to 08:00, for travel times
  tt_events <- events %>%
    filter(run_id %in% tt_spans$run_id,
           dep_s >= 0, arr_s < tt_length_s) %>%
    select(night, run_id, trip_id, route_id, direction_id, stop_id, stop_sequence,
           arr_s, dep_s, pickup_type, drop_off_type)

  list(trips = night_trips, events = night_events, tt_events = tt_events)
}

night_data <- pmap(nights, function(night, evening_date, morning_date) {
  message("Building ", night, " night (", evening_date, " 18:00 to ", morning_date, " 06:00)")
  build_night(night, evening_date, morning_date)
})

night_trips       <- map_dfr(night_data, "trips")
night_stop_events <- map_dfr(night_data, "events")
tt_stop_events    <- map_dfr(night_data, "tt_events")

night_levels <- nights$night
night_trips$night       <- factor(night_trips$night, levels = night_levels)
night_stop_events$night <- factor(night_stop_events$night, levels = night_levels)
tt_stop_events$night    <- factor(tt_stop_events$night, levels = night_levels)

#-----------------------------------------------------------
# 4. Checks
#-----------------------------------------------------------
# A run_id should be unique within a night
stopifnot(!any(duplicated(night_trips[c("night", "run_id")])))

# Friday-only service: Friday-evening trips (18:00 onward) whose service does not run
# on the Weekday evening date. 0 means Friday evening is the same as a weekday evening.
friday_eve <- nights$evening_date[nights$night == "Friday"]
weekday_eve_services <- services_on(nights$evening_date[nights$night == "Weekday"])
friday_only_runs <- night_trips %>%
  filter(night == "Friday", service_date == friday_eve,
         !service_id %in% weekday_eve_services)
message("Friday-evening trips that do not run on the Weekday evening: ", nrow(friday_only_runs))
if (nrow(friday_only_runs) > 0) print(friday_only_runs %>% count(route_short_name))

summary_by_night <- night_trips %>%
  group_by(night) %>%
  summarise(
    trip_runs   = n(),
    routes      = n_distinct(route_id),
    bus_routes  = n_distinct(route_id[route_type == 3]),
    rail_routes = n_distinct(route_id[route_type == 0]),   # Link and streetcar
    rail_names  = paste(sort(unique(route_short_name[route_type == 0])), collapse = ", "),
    .groups = "drop"
  ) %>%
  left_join(night_stop_events %>% count(night, name = "stop_events"), by = "night")
print(summary_by_night)

# Trips in service by hour of the night (counts trips running at the top of each hour)
trips_by_hour <- tibble(hour_s = seq(0, night_length_s - 3600, by = 3600)) %>%
  cross_join(night_trips %>% select(night, start_s, end_s)) %>%
  filter(start_s <= hour_s, end_s > hour_s) %>%
  count(night, hour_s) %>%
  mutate(clock = hms::as_hms((hour_s + night_start_s) %% (24 * 3600))) %>%
  select(night, clock, trips_running = n) %>%
  pivot_wider(names_from = night, values_from = trips_running, values_fill = 0)
print(trips_by_hour, n = Inf)

#-----------------------------------------------------------
# 5. Save
#-----------------------------------------------------------
saveRDS(night_trips,       here("outputs", "night_trips.rds"))
saveRDS(night_stop_events, here("outputs", "night_stop_events.rds"))
saveRDS(tt_stop_events,    here("outputs", "tt_stop_events.rds"))
message("Saved outputs/night_trips.rds, outputs/night_stop_events.rds and outputs/tt_stop_events.rds")
