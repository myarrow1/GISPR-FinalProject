#===========================================================
# Group stops into hubs: places that act as one stop for a rider.
#
# Bus and streetcar stops within radius_m of each other, directly or through a
# chain of such stops (e.g. the four corners of an intersection), form a hub.
# Each Link station is its own hub, whatever its platforms' spacing.
#
# Used by scripts/07_app_data.R (transfer symbols) and scripts/08_od_points.R
# (travel-time origins and destinations).
#===========================================================

# stops_sf: night_stops_sf (projected, metres) with stop_id, mode and station_id.
# Returns a tibble of stop_id and hub_id ("H<n>" for street hubs, "S<station_id>" for Link).
build_stop_hubs <- function(stops_sf, radius_m = 50) {
  street <- stops_sf[stops_sf$mode != "link", ]
  nb <- sf::st_is_within_distance(street, street, dist = radius_m)

  # Connected groups of stops (breadth-first search over the neighbour lists)
  comp <- rep(NA_integer_, nrow(street))
  n_comp <- 0L
  for (i in seq_len(nrow(street))) {
    if (!is.na(comp[i])) next
    n_comp <- n_comp + 1L
    comp[i] <- n_comp
    queue <- i
    while (length(queue) > 0) {
      nbrs <- nb[[queue[1]]]
      queue <- queue[-1]
      nbrs <- nbrs[is.na(comp[nbrs])]
      comp[nbrs] <- n_comp
      queue <- c(queue, nbrs)
    }
  }

  link <- sf::st_drop_geometry(stops_sf)[stops_sf$mode == "link", ]
  dplyr::bind_rows(
    tibble::tibble(stop_id = street$stop_id, hub_id = paste0("H", comp)),
    tibble::tibble(stop_id = link$stop_id, hub_id = paste0("S", link$station_id))
  )
}
