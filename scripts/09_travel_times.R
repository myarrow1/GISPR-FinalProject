#===========================================================
# Step 9 of the data pipeline: transit travel times from night activity areas
# to destinations, by night and 5-minute window.
#
# For each origin point (step 8) and each departure minute of the night, an
# earliest-arrival search (R/csa.cpp) finds when the rider can reach each destination
# point, on trips with at most one transfer (two vehicles). Transfers follow the map's
# rule for one setting (tt_setting below): walk at most walk_min at speed_mph between
# stops, and a connection needs buffer + walk time (+ 2 min between bus and Link).
#
# A trip is one journey from an origin stop to a destination point. For a departure
# minute t, the trip taken leaves at the latest minute t* (t* >= t) that still arrives
# at the same time, i.e. when the rider actually sets off. Each distinct trip (origin
# point, destination point, arrival) counts once, in the window of its start t*:
#   - trip time = arrival - t*: riding and transferring, not waiting for the trip
#   - a trip uses at most two vehicles (one transfer)
#
# One matrix cell = one origin area, one destination area, one 5-minute window. Its
# trips are those from the area's 10 origin points to the destination's 10 points that
# start in that window. Trip time, median and share with a transfer are taken over the
# fastest top_trips of them (all of them if there are fewer). A cell with no trip
# starting in its window has no values.
#
# Inputs:  outputs/tt_stop_events.rds (stop events to 08:00), outputs/stop_pairs.rds,
#          outputs/od_points.rds, R/csa.cpp
# Outputs: outputs/travel_times.rds  night, window, origin_area, dest_area,
#                                    trips_starting, trips_used, mean_trip_min,
#                                    median_trip_min, share_with_transfer
#===========================================================
library(tidyverse)
library(data.table)
library(Rcpp)
library(here)
i_am("scripts/09_travel_times.R")

source(here("R", "transfer_settings.R"))
sourceCpp(here("R", "csa.cpp"))

tt_stop_events <- as.data.table(readRDS(here("outputs", "tt_stop_events.rds")))
stop_pairs     <- as.data.table(readRDS(here("outputs", "stop_pairs.rds")))
od_points      <- readRDS(here("outputs", "od_points.rds"))

# Transfer setting used for travel times: the map's default
tt_setting <- transfer_settings[transfer_settings$buffer_min == 3 &
                                  transfer_settings$walk_min == 3 &
                                  transfer_settings$speed_mph == 2, ]

frame_s        <- 300
n_frames       <- 144
max_travel_min <- 150          # longest search from a departure minute (wait + trip)
max_vehicles   <- 2            # at most one transfer
top_trips      <- 10           # each cell averages its fastest top_trips trips

# Departure minutes searched: every minute from 18:00 to 08:00. Trips starting after
# 06:00 are left out; the later minutes only make sure trips starting just before
# 06:00 are found in full.
dep_times  <- as.integer(seq(0, 14 * 3600 - 60, by = 60))
night_end  <- n_frames * frame_s

# For testing: set the environment variable TT_TEST_POINTS to search from only
# that many origin points on the Weekday night
test_points <- as.integer(Sys.getenv("TT_TEST_POINTS", "0"))

#-----------------------------------------------------------
# 1. Stops as integer indexes
#-----------------------------------------------------------
all_stops <- sort(unique(c(tt_stop_events$stop_id, stop_pairs$from_stop, stop_pairs$to_stop,
                           unlist(od_points$stop_ids))))
stop_index <- function(id) match(id, all_stops) - 1L   # 0-based for C++

#-----------------------------------------------------------
# 2. Footpaths: where a rider can board after a vehicle drops them at a stop
#-----------------------------------------------------------
# Every stop to itself (buffer only), and every stop pair close enough for this setting.
# Time = buffer + walk + Link extra, rounded up to the second.
max_dist_m <- tt_setting$max_dist_m
pairs <- stop_pairs[dist_m <= max_dist_m & from_stop != to_stop, .(from_stop, to_stop, dist_m, extra_s)]
pairs <- unique(rbind(pairs, pairs[, .(from_stop = to_stop, to_stop = from_stop, dist_m, extra_s)]))
footpaths <- rbind(
  data.table(from_stop = all_stops, to_stop = all_stops, dist_m = 0, extra_s = 0),
  pairs
)
footpaths[, `:=`(from = stop_index(from_stop), to = stop_index(to_stop),
                 time_s = as.integer(ceiling(tt_setting$buffer_min * 60 +
                                               dist_m / tt_setting$speed_m_per_s + extra_s)))]
setorder(footpaths, from, time_s)
fp_start <- c(0L, cumsum(tabulate(footpaths$from + 1L, nbins = length(all_stops))))
message("Footpaths: ", nrow(footpaths), " (", nrow(pairs), " between different stops, up to ",
        round(max_dist_m), " m)")

#-----------------------------------------------------------
# 3. Origin and destination points
#-----------------------------------------------------------
origins <- od_points %>% filter(origin)
dests   <- od_points %>% filter(destination) %>% mutate(dest_index = row_number() - 1L)

dest_of <- rep(-1L, length(all_stops))
dest_stops <- dests %>% select(dest_index, stop_ids) %>% unnest(stop_ids)
dest_of[stop_index(dest_stops$stop_ids) + 1L] <- dest_stops$dest_index

#-----------------------------------------------------------
# 4. Search, night by night and origin point by origin point
#-----------------------------------------------------------
# Connections: each vehicle's hop from one stop to the next
night_connections <- function(nt) {
  ev <- tt_stop_events[night == nt][order(run_id, stop_sequence)]
  ev[, trip := as.integer(factor(run_id)) - 1L]
  conn <- ev[, .(dep_stop = stop_id[-.N], arr_stop = stop_id[-1],
                 dep_t = dep_s[-.N], arr_t = arr_s[-1]), by = trip]
  conn <- conn[arr_t >= dep_t]
  setorder(conn, dep_t, arr_t)
  list(conn = conn, n_trips = uniqueN(ev$trip))
}

# Trips from one origin point that start in the night: window, destination area, trip time, vehicles
search_point <- function(cn, origin_row) {
  res <- csa_point(stop_index(cn$conn$dep_stop), stop_index(cn$conn$arr_stop),
                   as.integer(cn$conn$dep_t), as.integer(cn$conn$arr_t), cn$conn$trip,
                   length(all_stops), cn$n_trips,
                   fp_start, footpaths$to, footpaths$time_s,
                   dest_of, nrow(dests),
                   stop_index(origin_row$stop_ids[[1]]), dep_times, max_travel_min * 60L,
                   max_vehicles)
  d <- data.table(
    t        = rep(dep_times, times = nrow(dests)),
    dest     = rep(seq_len(nrow(dests)), each = length(dep_times)),
    arr      = rep(dep_times, times = nrow(dests)) + as.vector(res$travel),
    vehicles = as.vector(res$vehicles)
  )[!is.na(arr)]
  # The trip taken: the latest departure minute with the same arrival (the earliest
  # arrival never gets earlier as the departure gets later, so these minutes are
  # consecutive). Its vehicles are the ones that trip uses.
  trips <- d[, .(t_star = max(t), vehicles = vehicles[which.max(t)]), by = .(dest, arr)]
  trips <- trips[t_star < night_end]
  trips[, .(window = t_star %/% frame_s, dest_area = dests$area[dest],
            trip_s = arr - t_star, vehicles)]
}

nights_to_run <- if (test_points > 0) "Weekday" else levels(tt_stop_events$night)
results <- list()
for (nt in nights_to_run) {
  cn <- night_connections(nt)
  pts <- if (test_points > 0) head(origins, test_points) else origins
  t0 <- Sys.time()
  for (p in seq_len(nrow(pts))) {
    r <- search_point(cn, pts[p, ])
    r[, `:=`(night = nt, origin_area = pts$area[p])]
    results[[length(results) + 1]] <- r
  }
  message(nt, ": ", nrow(cn$conn), " connections, ", nrow(pts), " origin points in ",
          round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s")
}
point_results <- rbindlist(results)

#-----------------------------------------------------------
# 5. Matrix cells: origin area x destination area x window
#-----------------------------------------------------------
# All trips of a cell, fastest first; the averages use the first top_trips
setorder(point_results, night, window, origin_area, dest_area, trip_s)
cells <- point_results[, {
  top <- seq_len(min(.N, top_trips))
  list(trips_starting      = .N,
       trips_used          = length(top),
       mean_trip_min       = mean(trip_s[top]) / 60,
       median_trip_min     = median(trip_s[top]) / 60,
       share_with_transfer = mean(vehicles[top] == 2L))
}, by = .(night, window, origin_area, dest_area)]

# Every cell, with no values where no trip starts in the window
travel_times <- CJ(night = nights_to_run, window = 0:(n_frames - 1L),
                   origin_area = unique(origins$area), dest_area = unique(dests$area))
travel_times <- cells[travel_times, on = .(night, window, origin_area, dest_area)]
travel_times[is.na(trips_starting), `:=`(trips_starting = 0L, trips_used = 0L)]
# An area to itself (Downtown, Ballard, Columbia City) is not a trip
travel_times <- travel_times[origin_area != dest_area]
travel_times[, night := factor(night, levels = levels(tt_stop_events$night))]
setcolorder(travel_times, c("night", "window", "origin_area", "dest_area", "trips_starting",
                            "trips_used", "mean_trip_min", "median_trip_min", "share_with_transfer"))
setorder(travel_times, night, window, origin_area, dest_area)

#-----------------------------------------------------------
# 6. Checks
#-----------------------------------------------------------
clock <- function(w) {
  s <- (18 * 3600 + w * frame_s) %% (24 * 3600)
  sprintf("%02d:%02d", s %/% 3600, (s %% 3600) %/% 60)
}

# Average trip minutes (trips starting) at a few times of night, for some area pairs
check_pairs <- travel_times[night == nights_to_run[1] & window %in% c(0, 36, 72, 102, 120)]
check_pairs[, `:=`(time = clock(window),
                   trip_n = paste0(round(mean_trip_min), " (", trips_starting, ")"))]
message("Average trip minutes (trips starting), ", nights_to_run[1], " night:")
print(dcast(check_pairs[dest_area %in% c("Downtown", "Bellevue", "Northgate")],
            origin_area + dest_area ~ time, value.var = "trip_n",
            fun.aggregate = function(x) x[1]), nrow = 60)

# Share of cells with at least one trip starting, by hour
by_hour <- travel_times[, .(cells_with_trip = round(100 * mean(trips_starting > 0))),
                        by = .(night, hour = clock(window - window %% 12))]
print(dcast(by_hour, hour ~ night, value.var = "cells_with_trip"))

stopifnot(all(point_results$trip_s >= 0), all(travel_times$trips_used <= top_trips),
          all(travel_times$share_with_transfer >= 0 & travel_times$share_with_transfer <= 1, na.rm = TRUE))

#-----------------------------------------------------------
# 7. Save
#-----------------------------------------------------------
if (test_points == 0) {
  saveRDS(as_tibble(travel_times), here("outputs", "travel_times.rds"))
  message("Saved outputs/travel_times.rds (", nrow(travel_times), " cells)")
} else {
  message("Test run: nothing saved")
}
