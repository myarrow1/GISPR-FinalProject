#===========================================================
# Step 11 of the data pipeline: which 6 routes, given 30-minute service from 01:00 to
# 04:00, would best connect the travel-time matrix's origin areas to its destination
# areas (Weekday night)? Used by the Conclusions tab.
#
# Scenario: each candidate bus route gets trips leaving each terminal at 01:00, 01:30
# ... 03:30, copied from its fullest trip starting 20:00-01:00 (night running times).
# They replace the route's own trips starting 01:00-04:00. Candidates are the bus routes
# (RapidRide included) that run some night service; Link and the streetcar are not.
#
# Selection (greedy): add the route that most lowers the average door-to-door time
# (wait + ride, no trip within 150 min counts as 150) from the origin points to the
# best point of each destination area, for riders setting off every 5 minutes from
# 01:00 to 04:00; repeat with that route kept. Rounds 2-6 test the 40 best single routes.
# Trips use at most one transfer under the map's default transfer setting (step 09's
# search, R/csa.cpp).
#
# Matrix (with and without the six): step 09's measure for trips starting 01:00-04:00:
# the mean trip time (arrival - start, not the wait before) of each area pair's fastest
# 10 trips. A pair is connected if at least one trip starts in the window.
#
# Inputs:  outputs/tt_stop_events.rds, stop_pairs.rds, od_points.rds, night_trips.rds,
#          night_stops_sf.rds, R/csa.cpp
# Outputs: outputs/owl_routes.rds  list(picks, routes, matrix, summary)
#===========================================================
library(tidyverse)
library(data.table)
library(Rcpp)
library(here)
i_am("scripts/11_owl_routes.R")

source(here("R", "transfer_settings.R"))
sourceCpp(here("R", "csa.cpp"))

night_name <- "Weekday"
n_pick     <- 6
t_from     <- 7 * 3600                       # 01:00 on the night clock
t_to       <- 10 * 3600                      # 04:00
new_starts <- t_from + (0:5) * 1800          # 01:00, 01:30 ... 03:30 from each terminal
max_tt     <- 150L * 60L
top_trips  <- 10

ev_all     <- as.data.table(readRDS(here("outputs", "tt_stop_events.rds")))[night == night_name]
stop_pairs <- as.data.table(readRDS(here("outputs", "stop_pairs.rds")))
od_points  <- readRDS(here("outputs", "od_points.rds"))
night_trips <- as.data.table(readRDS(here("outputs", "night_trips.rds")))[night == night_name]
stop_names <- sf::st_drop_geometry(readRDS(here("outputs", "night_stops_sf.rds"))) %>%
  transmute(stop_id, name = coalesce(station_name, stop_name))

tt_setting <- transfer_settings[transfer_settings$buffer_min == 3 & transfer_settings$walk_min == 3 &
                                  transfer_settings$speed_mph == 2, ]

#-----------------------------------------------------------
# 1. Stops, footpaths, origins and destinations (as step 09)
#-----------------------------------------------------------
all_stops <- sort(unique(c(ev_all$stop_id, stop_pairs$from_stop, stop_pairs$to_stop,
                           unlist(od_points$stop_ids))))
si <- function(id) match(id, all_stops) - 1L
pairs <- stop_pairs[dist_m <= tt_setting$max_dist_m & from_stop != to_stop, .(from_stop, to_stop, dist_m, extra_s)]
pairs <- unique(rbind(pairs, pairs[, .(from_stop = to_stop, to_stop = from_stop, dist_m, extra_s)]))
fp <- rbind(data.table(from_stop = all_stops, to_stop = all_stops, dist_m = 0, extra_s = 0), pairs)
fp[, `:=`(from = si(from_stop), to = si(to_stop),
          time_s = as.integer(ceiling(tt_setting$buffer_min * 60 + dist_m / tt_setting$speed_m_per_s + extra_s)))]
setorder(fp, from, time_s)
fp_start <- c(0L, cumsum(tabulate(fp$from + 1L, nbins = length(all_stops))))

origins <- od_points %>% filter(origin)
dests   <- od_points %>% filter(destination) %>% mutate(dest_index = row_number() - 1L)
dest_of <- rep(-1L, length(all_stops))
ds <- dests %>% select(dest_index, stop_ids) %>% unnest(stop_ids)
dest_of[si(ds$stop_ids) + 1L] <- ds$dest_index
origin_stops <- lapply(origins$stop_ids, si)

#-----------------------------------------------------------
# 2. Connections, today and with a candidate's 30-minute service
#-----------------------------------------------------------
to_conn <- function(ev) {
  ev <- ev[order(run_id, stop_sequence)]
  ev[, .(dep_stop = si(stop_id[-.N]), arr_stop = si(stop_id[-1]), dep_t = dep_s[-.N], arr_t = arr_s[-1]),
     by = run_id][arr_t >= dep_t]
}
runs <- ev_all[, .(start = min(dep_s), route_id = route_id[1], direction_id = direction_id[1], n = .N), by = run_id]
base_conn <- to_conn(ev_all[run_id %in% runs[start < t_to + max_tt]$run_id])
base_conn <- base_conn[dep_t >= t_from - 3600 & dep_t <= t_to + max_tt][order(dep_t, arr_t)]

route_info <- night_trips[, .(route_short_name = route_short_name[1], route_type = route_type[1]), by = route_id]
candidates <- route_info[route_type == 3]

make_service <- function(rid) {
  rs <- runs[route_id == rid]
  out <- list(); ends <- list()
  for (d in sort(unique(rs$direction_id))) {
    r <- rs[direction_id == d]
    pool <- r[start >= 2 * 3600 & start < 7 * 3600]
    if (!nrow(pool)) pool <- r
    tmpl <- pool[order(-n, -start)][1]
    te <- ev_all[run_id == tmpl$run_id][order(stop_sequence)]
    rel <- te[, .(stop_id, stop_sequence, a = arr_s - min(dep_s), b = dep_s - min(dep_s))]
    ends[[length(ends) + 1]] <- data.table(direction_id = d, from_stop = te$stop_id[1],
                                           to_stop = te$stop_id[nrow(te)], run_min = round(max(rel$a) / 60))
    for (k in seq_along(new_starts)) {
      out[[length(out) + 1]] <- rel[, .(run_id = paste0("owl_", rid, "_", d, "_", k), stop_id, stop_sequence,
                                        arr_s = as.integer(a + new_starts[k]),
                                        dep_s = as.integer(b + new_starts[k]))]
    }
  }
  list(add = to_conn(rbindlist(out)), drop = rs[start >= t_from & start < t_to]$run_id,
       ends = rbindlist(ends), trips_today = nrow(rs[start >= t_from & start < t_to]))
}
services <- setNames(lapply(candidates$route_id, make_service), candidates$route_id)

with_routes <- function(ids) {
  conn <- base_conn
  for (id in ids) conn <- rbind(conn[!run_id %in% services[[id]]$drop], services[[id]]$add)
  conn[order(dep_t, arr_t)]
}

run_csa <- function(conn, p, dep_times) {
  trip <- as.integer(factor(conn$run_id)) - 1L
  csa_point(conn$dep_stop, conn$arr_stop, conn$dep_t, conn$arr_t, trip,
            length(all_stops), max(trip) + 1L, fp_start, fp$to, fp$time_s,
            dest_of, nrow(dests), origin_stops[[p]], dep_times, max_tt, 2L)
}

#-----------------------------------------------------------
# 3. Greedy selection on door-to-door time
#-----------------------------------------------------------
dep_5min <- as.integer(seq(t_from, t_to - 300, by = 300))
dest_areas <- unique(dests$area)
door_to_door <- function(conn) {
  mean(unlist(lapply(seq_len(nrow(origins)), function(p) {
    tr <- run_csa(conn, p, dep_5min)$travel / 60
    tr[is.na(tr)] <- 150
    m <- sapply(dest_areas, function(a) apply(tr[, dests$area == a, drop = FALSE], 1, min))
    m[, dest_areas != origins$area[p]]
  })))
}

base_score <- door_to_door(base_conn)
message(night_name, " today: average door-to-door ", round(base_score, 1), " min (01:00-04:00)")
chosen <- character(0); current <- base_score; picks <- list(); shortlist <- NULL
for (i in seq_len(n_pick)) {
  pool <- setdiff(if (is.null(shortlist)) candidates$route_id else shortlist, chosen)
  sc <- data.table(route_id = pool, score = vapply(pool, function(id) door_to_door(with_routes(c(chosen, id))), 0))
  setorder(sc, score)
  if (is.null(shortlist)) shortlist <- head(sc$route_id, 40)
  chosen <- c(chosen, sc$route_id[1])
  picks[[i]] <- data.table(pick = i, route_id = sc$route_id[1], avg_min = sc$score[1], saved_min = current - sc$score[1])
  current <- sc$score[1]
  message("Pick ", i, ": ", route_info$route_short_name[match(sc$route_id[1], route_info$route_id)],
          " (average ", round(current, 1), " min)")
}
picks <- rbindlist(picks)

# Each route's terminals (direction 0's first and last stop) and its trips today
routes <- rbindlist(lapply(seq_len(nrow(picks)), function(i) {
  sv <- services[[picks$route_id[i]]]
  e <- sv$ends[1]
  data.table(pick = i, route = route_info$route_short_name[match(picks$route_id[i], route_info$route_id)],
             from = stop_names$name[match(e$from_stop, stop_names$stop_id)],
             to = stop_names$name[match(e$to_stop, stop_names$stop_id)],
             run_min = e$run_min, trips_today = sv$trips_today,
             saved_min = round(picks$saved_min[i], 1))
}))
print(routes)

#-----------------------------------------------------------
# 4. Matrix with and without the six: trips starting 01:00-04:00 (step 09's measure)
#-----------------------------------------------------------
# Departure minutes run to 04:00 itself so that a trip's start t* is never capped at
# 03:59: a rider waiting at 03:59 for a bus after 04:00 sets off after the window, and
# that trip is left out (t* >= 04:00).
dep_1min <- as.integer(seq(t_from, t_to, by = 60))
trip_matrix <- function(conn) {
  res <- rbindlist(lapply(seq_len(nrow(origins)), function(p) {
    r <- run_csa(conn, p, dep_1min)
    d <- data.table(t = rep(dep_1min, times = nrow(dests)), dest = rep(seq_len(nrow(dests)), each = length(dep_1min)),
                    arr = rep(dep_1min, times = nrow(dests)) + as.vector(r$travel))[!is.na(arr)]
    if (!nrow(d)) return(NULL)
    # The trip taken: the latest departure minute with the same arrival
    trips <- d[, .(t_star = max(t)), by = .(dest, arr)][t_star < t_to]
    trips[,.(origin_area = origins$area[p], dest_area = dests$area[dest], trip_s = arr - t_star)]
  }))
  setorder(res, origin_area, dest_area, trip_s)
  res[origin_area != dest_area,
      .(trips = .N, trip_min = mean(trip_s[seq_len(min(.N, top_trips))]) / 60), by = .(origin_area, dest_area)]
}
m_today <- trip_matrix(base_conn)
m_owl   <- trip_matrix(with_routes(chosen))
matrix_cells <- CJ(origin_area = unique(origins$area), dest_area = dest_areas)[origin_area != dest_area]
matrix_cells <- m_today[matrix_cells, on = .(origin_area, dest_area)]
setnames(matrix_cells, c("trips", "trip_min"), c("trips_today", "min_today"))
matrix_cells <- m_owl[matrix_cells, on = .(origin_area, dest_area)]
setnames(matrix_cells, c("trips", "trip_min"), c("trips_owl", "min_owl"))
matrix_cells[is.na(trips_today), trips_today := 0L]
matrix_cells[is.na(trips_owl), trips_owl := 0L]

summary <- list(
  avg_min_today = base_score, avg_min_owl = current,
  pairs = nrow(matrix_cells),
  connected_today = sum(matrix_cells$trips_today > 0),
  connected_owl   = sum(matrix_cells$trips_owl > 0),
  within90_today  = sum(matrix_cells$min_today <= 90, na.rm = TRUE),
  within90_owl    = sum(matrix_cells$min_owl <= 90, na.rm = TRUE)
)
str(summary)

saveRDS(list(night = night_name, picks = picks, routes = as_tibble(routes),
             matrix = as_tibble(matrix_cells), summary = summary,
             origins = unique(origins$area), destinations = dest_areas),
        here("outputs", "owl_routes.rds"))
message("Saved outputs/owl_routes.rds")
