#===========================================================
# Step 10 of the data pipeline: connectivity index (Night Reach Index) by stop hub,
# hour of the night and transfer setting.
#
# For each hub (stops within 50 m; each Link station is one hub) and each hour
# (18:00 ... 05:00), a rider turns up at the hub every 5 minutes (12 sample times).
# From each sample time t, count the hubs they can reach by t + 45 minutes, waiting
# included (R/reach.cpp):
#   D = hubs reached on one vehicle
#   X = further hubs reached only with one transfer; a transfer must be one of step
#       05's feasible transfers for the setting (buffer, walk, speed, Link extra,
#       shared-corridor filter): the same rule as the map
# Score at t = D + 0.5 * X. The hour's index is the average over its 12 sample times,
# so frequent service scores higher: with rare service most sample times reach little.
# The app shows the index as a number of stops (direct + half the transfer-only stops).
#
# Inputs:  outputs/tt_stop_events.rds, outputs/transfers.rds, outputs/night_stops_sf.rds,
#          outputs/merged_gtfs.rds, R/stop_hubs.R, R/reach.cpp
# Output:  outputs/reach_index.rds  list: hub_id, settings, and per night
#          direct (hubs x 12 hours) and transfer (hubs x 12 hours x 27 settings)
#===========================================================
library(tidyverse)
library(data.table)
library(sf)
library(Rcpp)
library(here)
i_am("scripts/10_reach_index.R")

source(here("R", "transfer_settings.R"))
source(here("R", "stop_hubs.R"))
sourceCpp(here("R", "reach.cpp"))

tt_stop_events <- as.data.table(readRDS(here("outputs", "tt_stop_events.rds")))
transfers      <- as.data.table(readRDS(here("outputs", "transfers.rds")))
night_stops_sf <- readRDS(here("outputs", "night_stops_sf.rds"))
merged_gtfs    <- readRDS(here("outputs", "merged_gtfs.rds"))

transfer_weight  <- 0.5                  # a hub reached only with a transfer counts half
budget_s         <- reach_budget_min * 60L
samples_per_hour <- 12L                  # every 5 minutes
n_hours          <- 12L                  # 18:00 ... 05:00
samples          <- as.integer(seq(0, n_hours * 3600 - 300, by = 300))
last_deadline    <- max(samples) + budget_s

#-----------------------------------------------------------
# 1. Hubs (the same as the app's, step 7)
#-----------------------------------------------------------
stop_hub <- as.data.table(build_stop_hubs(night_stops_sf, 50))
hub_ids  <- sort(unique(stop_hub$hub_id))
stop_hub[, hub := match(hub_id, hub_ids) - 1L]
message("Hubs: ", length(hub_ids))

# First and last stop of each trip: nobody gets off at the first, nobody boards at the last
trip_ends <- as.data.table(merged_gtfs$stop_times)[
  trip_id %in% unique(tt_stop_events$trip_id),
  .(first_seq = min(stop_sequence), last_seq = max(stop_sequence)), by = trip_id]

#-----------------------------------------------------------
# 2. Index, night by night
#-----------------------------------------------------------
night_index <- function(night_name) {
  ev <- tt_stop_events[night == night_name & arr_s <= last_deadline & dep_s >= 0]
  ev[trip_ends, on = "trip_id", `:=`(first_seq = i.first_seq, last_seq = i.last_seq)]
  setorder(ev, run_id, stop_sequence)
  ev[, `:=`(i = .I - 1L, run = as.integer(factor(run_id)) - 1L)]
  ev[stop_hub, on = "stop_id", hub := i.hub]
  ev[is.na(hub), hub := -1L]
  ev[, `:=`(can_board  = (is.na(pickup_type)   | pickup_type   != 1L) & stop_sequence != last_seq,
            can_alight = (is.na(drop_off_type) | drop_off_type != 1L) & stop_sequence != first_seq)]

  # Transfers: from the arrival event to the departure event
  tr <- transfers[night == night_name, .(from_run, from_stop, arr_s, to_run, to_stop, dep_s, setting_mask)]
  tr[ev, on = .(from_run = run_id, from_stop = stop_id, arr_s = arr_s), from_i := i.i]
  tr[ev, on = .(to_run = run_id, to_stop = stop_id, dep_s = dep_s), to_i := i.i]
  n_lost <- sum(is.na(tr$from_i) | is.na(tr$to_i))
  tr <- tr[!is.na(from_i) & !is.na(to_i)]
  setorder(tr, from_i)
  tr_start <- c(0L, cumsum(tabulate(tr$from_i + 1L, nbins = nrow(ev))))

  # Boardings by hub, by departure time
  ob <- ev[can_board == TRUE & hub >= 0 & dep_s < last_deadline, .(hub, i, dep_s)]
  setorder(ob, hub, dep_s)
  ob_start <- c(0L, cumsum(tabulate(ob$hub + 1L, nbins = length(hub_ids))))

  t0 <- Sys.time()
  res <- reach_index(ev$run, ev$hub, as.integer(ev$arr_s), as.integer(ev$dep_s), ev$can_alight,
                     as.integer(tr_start), tr$to_i, tr$setting_mask,
                     as.integer(ob_start), ob$i,
                     length(hub_ids), samples, samples_per_hour, budget_s,
                     nrow(transfer_settings))
  message(night_name, ": ", nrow(ev), " stop events, ", nrow(tr), " transfers (",
          n_lost, " unmatched) in ", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s")
  res
}

nights <- levels(tt_stop_events$night)
by_night <- setNames(lapply(nights, night_index), nights)

#-----------------------------------------------------------
# 3. Checks
#-----------------------------------------------------------
default_id <- transfer_settings$setting_id[transfer_settings$buffer_min == 3 &
                                             transfer_settings$walk_min == 3 &
                                             transfer_settings$speed_mph == 2]
hub_names <- st_drop_geometry(night_stops_sf) %>% as.data.table()
hub_names <- hub_names[stop_hub, on = "stop_id"][, .(name = first(coalesce(paste0(station_name, " station")[!is.na(station_name)][1], stop_name))), by = hub_id]
hours <- sprintf("%02d:00", (18 + 0:(n_hours - 1)) %% 24)

wk <- by_night$Weekday
idx <- wk$direct + transfer_weight * wk$transfer[, , default_id]
message("Weekday, default setting: index by hour (median / 90th percentile / max of served hubs)")
print(data.table(hour = hours,
                 served = colSums(idx > 0),
                 median = round(apply(idx, 2, function(v) median(v[v > 0])), 1),
                 p90    = round(apply(idx, 2, function(v) quantile(v[v > 0], 0.9)), 1),
                 max    = round(apply(idx, 2, max), 1)))
message("Top hubs at 21:00 and 02:00, Weekday, default setting")
for (h in c(4L, 9L)) {
  top <- order(-idx[, h])[1:8]
  print(data.table(hour = hours[h], hub = hub_names$name[match(hub_ids[top], hub_names$hub_id)],
                   direct = round(wk$direct[top, h], 1),
                   transfer = round(wk$transfer[top, h, default_id], 1),
                   index = round(idx[top, h], 1)))
}
message("Settings: hubs reached with a transfer at 21:00, Weekday (median of served hubs)")
print(data.table(transfer_settings[, c("setting_id", "buffer_min", "walk_min", "speed_mph")],
                 median_x = sapply(seq_len(nrow(transfer_settings)),
                                   function(s) median(wk$transfer[idx[, 4] > 0, 4, s]))))

#-----------------------------------------------------------
# 4. Save
#-----------------------------------------------------------
saveRDS(list(hub_id = hub_ids, hours = hours, transfer_weight = transfer_weight,
             budget_min = reach_budget_min, nights = by_night),
        here("outputs", "reach_index.rds"))
message("Saved outputs/reach_index.rds")
