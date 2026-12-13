#===========================================================
# Step 5 of the data pipeline: transfer events.
#
# For every arrival at a stop, find departures on other routes from nearby stops
# (stop_pairs) 1 to 12 minutes later, then work out which of the 27 settings
# (buffer x walk time x walking speed) each transfer meets.
#
# For each setting, a rider arriving on a trip is given only the EARLIEST feasible
# departure of each other route and direction. A later bus of the same route is
# not a separate transfer. Each transfer row carries a bitmask, setting_mask: bit
# (setting_id - 1) is set when that transfer is the earliest feasible one under
# that setting. The app filters with bitwAnd(setting_mask, 2^(setting_id - 1)) > 0.
#
# Arrivals come from the night, 18:00 to 06:45: the map uses those before 06:00 and the
# connectivity index (step 10) needs the 45 minutes after. Departures may run up to the
# longest transfer gap later; they are taken from tt_stop_events (stop events to 08:00).
#
# Inputs:  outputs/merged_gtfs.rds, night_trips.rds, tt_stop_events.rds,
#          stop_pairs.rds, corridor_drops.rds
# Output:  outputs/transfers.rds
#===========================================================
library(tidyverse)
library(data.table)
library(here)
i_am("scripts/05_transfer_events.R")

source(here("R", "transfer_settings.R"))

merged_gtfs       <- readRDS(here("outputs", "merged_gtfs.rds"))
night_trips       <- readRDS(here("outputs", "night_trips.rds"))
tt_stop_events    <- readRDS(here("outputs", "tt_stop_events.rds"))
stop_pairs        <- readRDS(here("outputs", "stop_pairs.rds"))
corridor_drops    <- readRDS(here("outputs", "corridor_drops.rds"))

min_gap_s  <- min(buffer_options_min) * 60   # no setting allows a gap under 1 minute
frame_s    <- 5 * 60                         # map frames are 5 minutes
night_length_s <- 12 * 3600                 # the map shows arrivals until 06:00
arrivals_until_s <- night_length_s + reach_budget_min * 60   # kept until 06:45 for step 10

stopifnot(nrow(transfer_settings) <= 31)     # the bitmask is a 32-bit integer

#-----------------------------------------------------------
# 1. Arrivals and departures that a transfer can use
#-----------------------------------------------------------
# Stop events up to 06:00 + the longest transfer gap. Runs starting after 06:00 are
# not in night_trips, so trip ends and shapes come from the full timetable.
ev <- as.data.table(tt_stop_events)[arr_s < arrivals_until_s + max_transfer_gap_s]

# First and last stop of each trip, from the full trip (not the night window)
trip_ends <- as.data.table(merged_gtfs$stop_times)[
  trip_id %in% unique(ev$trip_id),
  .(first_seq = min(stop_sequence), last_seq = max(stop_sequence)),
  by = trip_id]

ev[, night := as.character(night)]
ev[trip_ends, on = "trip_id", `:=`(first_seq = i.first_seq, last_seq = i.last_seq)]

trip_shapes <- as.data.table(merged_gtfs$trips)[, .(trip_id, shape_id)]
ev[trip_shapes, on = "trip_id", shape_id := i.shape_id]

# Nobody arrives on a trip at its first stop, and nothing departs from its last stop.
# drop_off_type / pickup_type 1 means riders cannot get off / on there.
# A transfer fires in the frame of its arrival, so arrivals must fall inside the night
# (a stop event can arrive just before 18:00 and depart after it).
arrivals <- ev[stop_sequence != first_seq & (is.na(drop_off_type) | drop_off_type != 1L) &
                 arr_s >= 0 & arr_s < arrivals_until_s,
               .(night, from_run = run_id, from_route = route_id, from_dir = direction_id,
                 from_shape = shape_id, from_stop = stop_id, arr_s)]

departures <- ev[stop_sequence != last_seq & (is.na(pickup_type) | pickup_type != 1L),
                 .(night, to_run = run_id, to_route = route_id, to_dir = direction_id,
                   to_shape = shape_id, to_stop = stop_id, dep_s)]

pairs <- as.data.table(stop_pairs)[, .(from_stop, to_stop, dist_m, extra_s)]

# Shared-corridor filter (step 4b), checked from both sides of the transfer
cd <- as.data.table(corridor_drops)
arrival_drops   <- unique(cd[side == "arrival",
                             .(from_shape = shape, from_stop = stop_id, to_shape = other_shape)])
departure_drops <- unique(cd[side == "departure",
                             .(to_shape = shape, to_stop = stop_id, from_shape = other_shape)])

message("Arrivals: ", nrow(arrivals), "  Departures: ", nrow(departures))

#-----------------------------------------------------------
# 2. Candidate transfers, one night at a time
#-----------------------------------------------------------
build_candidates <- function(night_name) {
  arr_n <- arrivals[night == night_name]
  dep_n <- departures[night == night_name]

  # Arrival x nearby stop, with the time window to search for departures
  ap <- pairs[arr_n, on = "from_stop", allow.cartesian = TRUE, nomatch = NULL]
  ap[, `:=`(lo = arr_s + min_gap_s, hi = arr_s + max_transfer_gap_s)]

  # Departures from the nearby stop inside the window (non-equi join)
  cand <- dep_n[ap,
                on = .(to_stop, dep_s >= lo, dep_s <= hi),
                allow.cartesian = TRUE, nomatch = NULL,
                .(night = i.night,
                  from_run = i.from_run, from_route = i.from_route, from_dir = i.from_dir,
                  from_shape = i.from_shape, from_stop = i.from_stop, arr_s = i.arr_s,
                  to_run = x.to_run, to_route = x.to_route, to_dir = x.to_dir,
                  to_shape = x.to_shape, to_stop = x.to_stop, dep_s = x.dep_s,
                  dist_m = i.dist_m, extra_s = i.extra_s)]

  # Different route only, then the shared-corridor filter
  cand <- cand[from_route != to_route]
  n_before <- nrow(cand)
  cand <- cand[!arrival_drops,   on = .(from_shape, from_stop, to_shape)]
  cand <- cand[!departure_drops, on = .(to_shape, to_stop, from_shape)]
  message("  ", night_name, ": ", n_before, " candidates, ",
          n_before - nrow(cand), " dropped by the corridor filter")

  cand[, gap_s := dep_s - arr_s]
  cand
}

#-----------------------------------------------------------
# 3. Which settings each transfer meets
#-----------------------------------------------------------
# Feasible under a setting when:
#   dist_m <= max_dist_m  and  gap_s >= buffer + dist_m / speed + extra_s
# Then, per arrival (run + stop) and per other route + direction, keep the earliest
# feasible departure (ties go to the shorter walk).
apply_settings <- function(cand) {
  setorder(cand, dep_s, dist_m)
  cand[, setting_mask := 0L]
  for (s in seq_len(nrow(transfer_settings))) {
    st  <- transfer_settings[s, ]
    bit <- bitwShiftL(1L, st$setting_id - 1L)
    ok  <- cand$dist_m <= st$max_dist_m &
           cand$gap_s  >= st$buffer_min * 60 + cand$dist_m / st$speed_m_per_s + cand$extra_s
    rows <- cand[ok, .I[1L], by = .(from_run, from_stop, to_route, to_dir)]$V1
    cand[rows, setting_mask := bitwOr(setting_mask, bit)]
  }
  cand[setting_mask > 0L]
}

night_names <- levels(night_trips$night)
transfers <- rbindlist(lapply(night_names, function(n) {
  message("Building ", n, " night")
  apply_settings(build_candidates(n))
}))

#-----------------------------------------------------------
# 4. Labels and frames for the app
#-----------------------------------------------------------
# Names as in night_trips; routes that only run after 06:00 take the timetable's name
route_names <- as.data.table(night_trips)[, .(route_id, route_short_name)] |> unique()
route_names <- rbind(route_names,
                     as.data.table(merged_gtfs$routes)[!route_id %in% route_names$route_id,
                                                       .(route_id, route_short_name)])
transfers[route_names, on = .(from_route = route_id), from_name := i.route_short_name]
transfers[route_names, on = .(to_route   = route_id), to_name   := i.route_short_name]

transfers[, `:=`(
  label    = paste0(from_name, "->", to_name),
  frame    = arr_s %/% frame_s,                 # 0 = 18:00-18:05, 143 = 05:55-06:00
  night    = factor(night, levels = night_names)
)]
transfers[, transfer_id := .I]
setcolorder(transfers, c("transfer_id", "night", "frame", "label"))

#-----------------------------------------------------------
# 5. Checks
#-----------------------------------------------------------
message("Transfers kept (earliest feasible under at least one setting): ", nrow(transfers))

has_setting <- function(mask, id) bitwAnd(mask, bitwShiftL(1L, id - 1L)) > 0L

by_setting <- as.data.table(transfer_settings)[, {
  id <- setting_id
  transfers[has_setting(setting_mask, id), .N, by = night][, .(night, N)]
}, by = .(setting_id, buffer_min, walk_min, speed_mph)]
by_setting <- dcast(by_setting, setting_id + buffer_min + walk_min + speed_mph ~ night, value.var = "N", fill = 0)
setcolorder(by_setting, c("setting_id", "buffer_min", "walk_min", "speed_mph", night_names))
print(by_setting, nrows = 30)

# A middle setting by hour: buffer 3, walk 3, 2 mph
mid_id <- transfer_settings$setting_id[transfer_settings$buffer_min == 3 &
                                         transfer_settings$walk_min == 3 &
                                         transfer_settings$speed_mph == 2]
by_hour <- transfers[has_setting(setting_mask, mid_id),
                     .N, by = .(night, hour = sprintf("%02d:00", (18 + arr_s %/% 3600) %% 24))]
print(dcast(by_hour, hour ~ night, value.var = "N", fill = 0)[order((as.integer(substr(hour, 1, 2)) + 6) %% 24)])

message("Example: Link transfers at Int'l Dist/Chinatown, Weekday night, 22:00-22:30, buffer 3 / walk 3 / 2 mph")
print(transfers[night == "Weekday" & from_name %in% c("1 Line", "2 Line") &
                  to_name %in% c("1 Line", "2 Line") &
                  arr_s >= 4 * 3600 & arr_s < 4.5 * 3600 & has_setting(setting_mask, mid_id),
                .(label, arrives = sprintf("%02d:%02d", (18 + arr_s %/% 3600) %% 24, (arr_s %% 3600) %/% 60),
                  departs = sprintf("%02d:%02d", (18 + dep_s %/% 3600) %% 24, (dep_s %% 3600) %/% 60),
                  from_stop, to_stop, wait_min = round(gap_s / 60, 1))])

#-----------------------------------------------------------
# 6. Save
#-----------------------------------------------------------
saveRDS(as_tibble(transfers), here("outputs", "transfers.rds"))
message("Saved outputs/transfers.rds (",
        round(file.size(here("outputs", "transfers.rds")) / 1e6, 1), " MB)")
