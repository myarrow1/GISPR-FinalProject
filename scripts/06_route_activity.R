#===========================================================
# Step 6 of the data pipeline: route activity by 5-minute frame.
#
# A route (or one of its shapes) is active in a frame if any of its trips is running
# during that frame. The map shows a route line only in frames where it is active,
# so lines disappear when service ends and reappear when it starts again.
#
# Frames: 0 = 18:00-18:05 ... 143 = 05:55-06:00, i.e. frame f covers night-clock
# seconds [f * 300, (f + 1) * 300).
#
# Inputs:  outputs/night_trips.rds, outputs/transfers.rds (for a consistency check)
# Outputs: outputs/shape_activity.rds  night, frame, shape_id, route_id, trips running
#          outputs/route_activity.rds  night, frame, route_id, route_short_name, trips running
#===========================================================
library(tidyverse)
library(data.table)
library(here)
i_am("scripts/06_route_activity.R")

night_trips <- as.data.table(readRDS(here("outputs", "night_trips.rds")))
transfers   <- as.data.table(readRDS(here("outputs", "transfers.rds")))

frame_s    <- 5 * 60
n_frames   <- 12 * 3600 / frame_s   # 144
max_frame  <- n_frames - 1   # 143

#-----------------------------------------------------------
# 1. Frames each trip run is in service
#-----------------------------------------------------------
# A run covers the frames from the one containing its start to the one containing
# its end, clipped to the night (runs can start before 18:00 or end after 06:00).
night_trips[, `:=`(
  first_frame = pmax(0L, as.integer(start_s %/% frame_s)),
  last_frame  = pmin(max_frame, as.integer(end_s %/% frame_s))
)]

run_frames <- night_trips[first_frame <= last_frame,
                          .(frame = seq(first_frame, last_frame)),
                          by = .(night, run_id, shape_id, route_id, route_short_name, route_type)]

#-----------------------------------------------------------
# 2. Activity by shape and by route
#-----------------------------------------------------------
shape_activity <- run_frames[, .(trips = .N), by = .(night, frame, shape_id, route_id)]
route_activity <- run_frames[, .(trips = .N), by = .(night, frame, route_id, route_short_name, route_type)]

setorder(shape_activity, night, frame, shape_id)
setorder(route_activity, night, frame, route_id)

#-----------------------------------------------------------
# 3. Checks
#-----------------------------------------------------------
clock <- function(frame) {
  s <- (18 * 3600 + frame * frame_s) %% (24 * 3600)
  sprintf("%02d:%02d", s %/% 3600, (s %% 3600) %/% 60)
}

# Active routes at the start of each hour
hourly <- route_activity[frame %% 12 == 0, .(routes = .N), by = .(night, frame)]
hourly[, time := clock(frame)]
print(dcast(hourly, frame + time ~ night, value.var = "routes", fill = 0)[, !"frame"])

# When selected routes stop and start again (frames with no trips are gaps)
message("Active periods for Link and some all-night bus routes, Weekday night:")
periods <- route_activity[night == "Weekday" &
                            route_short_name %in% c("1 Line", "2 Line", "7", "E Line", "120", "First Hill Streetcar")]
setorder(periods, route_short_name, frame)
periods[, period := cumsum(c(1L, diff(frame) != 1L)), by = route_short_name]
print(periods[, .(from = clock(min(frame)), to = clock(max(frame) + 1)),
              by = .(route_short_name, period)])

# Every transfer's arriving route should be active in the transfer's frame
check <- merge(transfers[, .(night, frame, from_route)],
               route_activity[, .(night, frame, from_route = route_id, active = TRUE)],
               by = c("night", "frame", "from_route"), all.x = TRUE)
message("Transfers whose arriving route is active in their frame: ",
        round(100 * mean(!is.na(check$active)), 2), "%")

#-----------------------------------------------------------
# 4. Save
#-----------------------------------------------------------
saveRDS(as_tibble(shape_activity), here("outputs", "shape_activity.rds"))
saveRDS(as_tibble(route_activity), here("outputs", "route_activity.rds"))
message("Saved outputs/shape_activity.rds (", nrow(shape_activity), " rows) and ",
        "outputs/route_activity.rds (", nrow(route_activity), " rows)")
