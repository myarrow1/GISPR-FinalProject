#===========================================================
# Shared GTFS helper functions
# Sourced by scripts/ and exploration files: source(here::here("R", "gtfs_helpers.R"))
# Assumes dplyr, stringr and lubridate are loaded (e.g. via library(tidyverse)).
#===========================================================

# Convert GTFS calendar date fields to Date objects.
# Some feeds (e.g. King County Metro) store dates as numbers like 20261124.
fix_calendar_dates <- function(gtfs_obj) {
  if (!is.null(gtfs_obj$calendar)) {
    gtfs_obj$calendar <- gtfs_obj$calendar %>%
      mutate(
        start_date = ymd(as.character(start_date)),
        end_date   = ymd(as.character(end_date))
      )
  }
  if (!is.null(gtfs_obj$calendar_dates)) {
    gtfs_obj$calendar_dates <- gtfs_obj$calendar_dates %>%
      mutate(date = ymd(as.character(date)))
  }
  gtfs_obj
}

# Prefix every ID column in every table so IDs from different agencies
# (e.g. route_id = "1" in both feeds) do not collide after merging.
# parent_station refers to a stop_id, so it must get the same prefix.
# Blank strings are treated as missing so they do not become fake IDs like "1".
prefix_gtfs <- function(gtfs_obj, prefix) {
  id_cols <- c("agency_id", "route_id", "service_id", "trip_id",
               "stop_id", "shape_id", "fare_id", "zone_id", "block_id",
               "parent_station")

  for (tbl_name in names(gtfs_obj)) {
    if (is.data.frame(gtfs_obj[[tbl_name]])) {
      cols_to_prefix <- intersect(names(gtfs_obj[[tbl_name]]), id_cols)

      gtfs_obj[[tbl_name]] <- gtfs_obj[[tbl_name]] %>%
        mutate(across(all_of(cols_to_prefix),
                      ~ ifelse(is.na(.) | . == "", NA_character_, paste0(prefix, .))))
    }
  }
  gtfs_obj
}

# Normalize GTFS time strings to fixed 8-char "HH:MM:SS" (e.g. "9:05:00" -> "09:05:00")
# so string comparisons work reliably without converting times to numbers.
pad_t <- function(x) {
  x <- str_trim(as.character(x))
  ifelse(is.na(x) | x == "", NA_character_,
         ifelse(str_length(x) == 7, paste0("0", x), x))
}

# Return the first stop_times row of each trip.
# Uses the lowest stop_sequence rather than stop_sequence == 1, because some feeds
# start numbering at 0 or skip numbers.
# Filter stop_times to the trips you need first: grouping millions of rows is slow.
first_stop_times <- function(stop_times) {
  stop_times %>%
    group_by(trip_id) %>%
    slice_min(stop_sequence, n = 1, with_ties = FALSE) %>%
    ungroup()
}
