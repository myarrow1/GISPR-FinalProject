#===========================================================
# Step 12 of the data pipeline: how well each night activity area is connected in the
# 18:00 and 03:00 hours, for every night and every transfer setting. Used by the
# Conclusions tab, whose figures follow the control bar's night and transfer settings.
#
# Same search and measure as step 09 (R/csa.cpp, at most one transfer, trips counted
# once in the 5-minute window of their start t*), but for all 27 transfer settings and
# only for trips starting 18:00-19:00 and 03:00-04:00. Departure minutes run to the end
# of each hour itself, so a trip's start is never capped at the hour's last minute;
# trips starting after the hour are left out.
#
# Per night, setting and hour:
#   centres: origin area, trips starting, destination areas with at least one trip
#   summary: median cell trip time (fastest-10 mean of each cell-window with a trip)
#            and the share of cell-windows (area pair x 5-minute window) with no trip
#
# Inputs:  outputs/tt_stop_events.rds, outputs/stop_pairs.rds, outputs/od_points.rds,
#          R/csa.cpp
# Outputs: outputs/centre_reach.rds  list(centres, summary)
#===========================================================
library(tidyverse)
library(data.table)
library(Rcpp)
library(here)
i_am("scripts/12_centre_reach.R")

source(here("R", "transfer_settings.R"))
sourceCpp(here("R", "csa.cpp"))

tt_stop_events <- as.data.table(readRDS(here("outputs", "tt_stop_events.rds")))
stop_pairs     <- as.data.table(readRDS(here("outputs", "stop_pairs.rds")))
od_points      <- readRDS(here("outputs", "od_points.rds"))

frame_s        <- 300
max_travel_min <- 150
max_vehicles   <- 2
top_trips      <- 10
hours          <- c(`18:00` = 0L, `03:00` = 9L)     # hours after 18:00

all_stops <- sort(unique(c(tt_stop_events$stop_id, stop_pairs$from_stop, stop_pairs$to_stop,
                           unlist(od_points$stop_ids))))
stop_index <- function(id) match(id, all_stops) - 1L

origins <- od_points %>% filter(origin)
dests   <- od_points %>% filter(destination) %>% mutate(dest_index = row_number() - 1L)
dest_of <- rep(-1L, length(all_stops))
dest_stops <- dests %>% select(dest_index, stop_ids) %>% unnest(stop_ids)
dest_of[stop_index(dest_stops$stop_ids) + 1L] <- dest_stops$dest_index
origin_stops <- lapply(origins$stop_ids, stop_index)

# Footpaths for one transfer setting (as step 09)
setting_footpaths <- function(s) {
  pairs <- stop_pairs[dist_m <= s$max_dist_m & from_stop != to_stop, .(from_stop, to_stop, dist_m, extra_s)]
  pairs <- unique(rbind(pairs, pairs[, .(from_stop = to_stop, to_stop = from_stop, dist_m, extra_s)]))
  fp <- rbind(data.table(from_stop = all_stops, to_stop = all_stops, dist_m = 0, extra_s = 0), pairs)
  fp[, `:=`(from = stop_index(from_stop), to = stop_index(to_stop),
            time_s = as.integer(ceiling(s$buffer_min * 60 + dist_m / s$speed_m_per_s + extra_s)))]
  setorder(fp, from, time_s)
  list(start = c(0L, cumsum(tabulate(fp$from + 1L, nbins = length(all_stops)))), to = fp$to, time_s = fp$time_s)
}

night_connections <- function(nt) {
  ev <- tt_stop_events[night == nt][order(run_id, stop_sequence)]
  ev[, trip := as.integer(factor(run_id)) - 1L]
  conn <- ev[, .(dep_stop = stop_id[-.N], arr_stop = stop_id[-1],
                 dep_t = dep_s[-.N], arr_t = arr_s[-1]), by = trip]
  conn <- conn[arr_t >= dep_t]
  setorder(conn, dep_t, arr_t)
  list(dep = stop_index(conn$dep_stop), arr = stop_index(conn$arr_stop),
       dep_t = as.integer(conn$dep_t), arr_t = as.integer(conn$arr_t), trip = conn$trip,
       n_trips = uniqueN(ev$trip))
}

# Trips starting in one hour from every origin point: origin area, window, destination area, trip time
hour_trips <- function(cn, fp, h) {
  h_from <- h * 3600L; h_to <- h_from + 3600L
  deps <- as.integer(seq(h_from, h_to, by = 60))
  rbindlist(lapply(seq_len(nrow(origins)), function(p) {
    res <- csa_point(cn$dep, cn$arr, cn$dep_t, cn$arr_t, cn$trip, length(all_stops), cn$n_trips,
                     fp$start, fp$to, fp$time_s, dest_of, nrow(dests),
                     origin_stops[[p]], deps, max_travel_min * 60L, max_vehicles)
    d <- data.table(t = rep(deps, times = nrow(dests)), dest = rep(seq_len(nrow(dests)), each = length(deps)),
                    arr = rep(deps, times = nrow(dests)) + as.vector(res$travel))[!is.na(arr)]
    if (!nrow(d)) return(NULL)
    trips <- d[, .(t_star = max(t)), by = .(dest, arr)][t_star < h_to]
    trips[, .(origin_area = origins$area[p], window = t_star %/% frame_s,
              dest_area = dests$area[dest], trip_s = arr - t_star)]
  }))
}

area_pairs <- CJ(origin_area = unique(origins$area), dest_area = unique(dests$area))[origin_area != dest_area]
n_windows <- 12L

centres <- list(); summary <- list()
t0 <- Sys.time()
for (nt in levels(tt_stop_events$night)) {
  cn <- night_connections(nt)
  for (sid in transfer_settings$setting_id) {
    fp <- setting_footpaths(transfer_settings[transfer_settings$setting_id == sid, ])
    for (hn in names(hours)) {
      tr <- hour_trips(cn, fp, hours[[hn]])
      tr <- tr[origin_area != dest_area]
      # Per origin area: trips starting and destination areas reached
      cen <- tr[, .(trips = .N), by = .(origin_area, dest_area)][
        area_pairs, on = .(origin_area, dest_area)][, .(
          trips = sum(trips, na.rm = TRUE), destinations = sum(!is.na(trips)), n_dest = .N), by = origin_area]
      centres[[length(centres) + 1]] <- cen[, `:=`(night = nt, setting_id = sid, hour = hn)]
      # Cells (area pair x window): fastest-10 mean trip time
      setorder(tr, origin_area, dest_area, window, trip_s)
      cells <- tr[, .(mean_min = mean(trip_s[seq_len(min(.N, top_trips))]) / 60),
                  by = .(origin_area, dest_area, window)]
      summary[[length(summary) + 1]] <- data.table(
        night = nt, setting_id = sid, hour = hn,
        median_min = round(median(cells$mean_min)),
        no_trip_pct = round(100 * (1 - nrow(cells) / (nrow(area_pairs) * n_windows))))
    }
  }
  message(nt, " done after ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
centres <- rbindlist(centres)
summary <- rbindlist(summary)

# Check against step 09 for the default setting (same measure, so the numbers should match
# up to trips step 09 caps at a window's edge)
def <- transfer_settings$setting_id[transfer_settings$buffer_min == 3 & transfer_settings$walk_min == 3 &
                                      transfer_settings$speed_mph == 2]
print(summary[setting_id == def])
print(centres[setting_id == def & night == "Weekday"][order(hour, -trips)])

saveRDS(list(centres = as_tibble(centres), summary = as_tibble(summary)),
        here("outputs", "centre_reach.rds"))
message("Saved outputs/centre_reach.rds")
