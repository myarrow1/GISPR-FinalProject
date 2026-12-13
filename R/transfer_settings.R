#===========================================================
# Transfer settings shared by the pipeline scripts and the app.
# Source with: source(here::here("R", "transfer_settings.R"))
#
# A transfer from an arrival to a departure is feasible when:
#   1. distance <= walk_time_min * walking speed        (the stop is close enough)
#   2. departure - arrival >= buffer_min + actual walk + link_extra
#      where actual walk = distance / walking speed     (the rider makes it)
# link_extra is added once when exactly one side of the transfer is Link
# (time between a station entrance and the platform). It lengthens the required
# gap only; it does not reduce the distance allowed.
#===========================================================

buffer_options_min <- c(1, 3, 5)   # transfer buffer, minutes
walk_options_min   <- c(1, 3, 5)   # maximum walk time, minutes
speed_options_mph  <- c(1, 2, 3)   # walking speed, miles per hour

link_extra_min <- 2                # fixed extra minutes for a bus/streetcar <-> Link transfer

mph_to_m_per_s <- 0.44704

# All 27 combinations, with the distance each allows
transfer_settings <- expand.grid(
  buffer_min = buffer_options_min,
  walk_min   = walk_options_min,
  speed_mph  = speed_options_mph
) |>
  transform(
    speed_m_per_s = speed_mph * mph_to_m_per_s,
    max_dist_m    = walk_min * 60 * speed_mph * mph_to_m_per_s
  )
transfer_settings$setting_id <- seq_len(nrow(transfer_settings))

# Shared corridors (step 4b): two routes share a corridor where at least
# corridor_min_stops consecutive stops of one route lie within corridor_match_m
# of the other route's path. Transfers inside a corridor are kept only where the
# routes split: the last shared stop when they travel the same way, the first
# shared stop when they travel opposite ways.
corridor_match_m   <- 30
corridor_min_stops <- 2   # 2: e.g. the 65 and 72 share only two stops on NE 145th St

# Limits used when precomputing
max_transfer_dist_m <- max(transfer_settings$max_dist_m)   # about 402 m (5 min at 3 mph)
max_transfer_gap_s  <- (max(buffer_options_min) + max(walk_options_min) + link_extra_min) * 60   # 12 min

# Connectivity index (step 10): places reachable within reach_budget_min of arriving at
# a stop, waiting included. Step 05 keeps transfers arriving up to 06:00 + this budget
# so the 05:00 hour is complete.
reach_budget_min <- 45
