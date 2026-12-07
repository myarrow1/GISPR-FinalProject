#===========================================================
# Step 1 of the data pipeline: download, clean and merge the
# King County Metro (KCM) and Sound Transit (ST) GTFS feeds.
#
# Output: outputs/merged_gtfs.rds, a tidygtfs object with service patterns,
# read by every later script and by the exploration files.
#===========================================================
library(tidyverse)
library(tidytransit)
library(here)
# Anchors here() to this project; stops with a clear message if R's working
# directory is outside gispr-project (e.g. another RStudio project is open)
i_am("scripts/01_prepare_feeds.R")

source(here("R", "gtfs_helpers.R"))

# Set to TRUE to download fresh copies of the feeds; FALSE reuses the zips in inputs/
refresh_feeds <- FALSE

#-----------------------------------------------------------
# Download feeds (cached in inputs/)
#-----------------------------------------------------------
urls <- list(
  KCM = "https://metro.kingcounty.gov/GTFS/google_transit.zip",
  ST  = "https://www.soundtransit.org/GTFS-rail/40_gtfs.zip"
)

feed_files <- list(
  KCM = here("inputs", "kcm_gtfs.zip"),
  ST  = here("inputs", "st_rail_gtfs.zip")
)

for (agency in names(urls)) {
  if (refresh_feeds || !file.exists(feed_files[[agency]])) {
    download.file(urls[[agency]], feed_files[[agency]], mode = "wb")
    message(agency, " feed downloaded ", Sys.Date())
  } else {
    message(agency, " feed reused from ", as.Date(file.mtime(feed_files[[agency]])))
  }
}

gtfs_KCM <- read_gtfs(feed_files$KCM)
gtfs_ST  <- read_gtfs(feed_files$ST)

#-----------------------------------------------------------
# Clean KCM: its calendar date fields are not formatted as dates
#-----------------------------------------------------------
gtfs_KCM <- fix_calendar_dates(gtfs_KCM)

# Keep only the tables we need
kcm <- list(
  agency         = gtfs_KCM$agency,
  stops          = gtfs_KCM$stops,
  routes         = gtfs_KCM$routes,
  trips          = gtfs_KCM$trips,
  stop_times     = gtfs_KCM$stop_times,
  calendar       = gtfs_KCM$calendar,
  calendar_dates = gtfs_KCM$calendar_dates,
  shapes         = gtfs_KCM$shapes
)
kcm <- as_tidygtfs(kcm)

#-----------------------------------------------------------
# Merge: prefix IDs ("1" = KCM, "2" = ST) so they never collide
#-----------------------------------------------------------
kcm_pref <- prefix_gtfs(kcm, "1")
st_pref  <- prefix_gtfs(gtfs_ST, "2")

shared_tables <- intersect(names(kcm_pref), names(st_pref))

merged_gtfs <- list()
for (tbl in shared_tables) {
  if (is.data.frame(kcm_pref[[tbl]]) && is.data.frame(st_pref[[tbl]])) {
    merged_gtfs[[tbl]] <- bind_rows(kcm_pref[[tbl]], st_pref[[tbl]])
  }
}

# Restore tidytransit class and build service patterns
merged_gtfs <- as_tidygtfs(merged_gtfs)
merged_gtfs <- set_servicepattern(merged_gtfs)

#-----------------------------------------------------------
# Checks
#-----------------------------------------------------------
validation_result <- attr(merged_gtfs, "validation_result")
print(head(validation_result))
print(merged_gtfs$agency)

# Every parent_station should point to a stop_id that exists (tests the prefix fix)
orphan_parents <- merged_gtfs$stops %>%
  filter(!is.na(parent_station), !parent_station %in% merged_gtfs$stops$stop_id)
message("Stops whose parent_station is not a stop_id: ", nrow(orphan_parents))

# Feed coverage: later steps need one holiday-free Wed-Mon week inside this range
message("Calendar covers ", min(merged_gtfs$.$dates_servicepatterns$date),
        " to ", max(merged_gtfs$.$dates_servicepatterns$date))

#-----------------------------------------------------------
# Save
#-----------------------------------------------------------
saveRDS(merged_gtfs, here("outputs", "merged_gtfs.rds"))
message("Saved outputs/merged_gtfs.rds")
