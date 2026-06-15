# Function: processTrack
# Description: Accepts a move2 object, flattens the structure to a tibble,
#              removes duplicate timestamps and failed locations, drops tracks below
#              the minimum duration threshold, and labels segments separated by gaps
#              exceeding the gap threshold.
# Author: James Grecian
# Date: 2026-06-15
# Inputs:
#   dat               — a move2 object
#   min_duration_days — minimum track duration in days; shorter tracks are dropped (default: 60)
#   gap_threshold_h   — gap threshold in hours above which a new segment is started (default: 72)
# Outputs:
#   tibble with columns: deployment_id, timestamp, lon, lat, interval_h,
#                        segment_id, subtrack_id, plus all track-level attributes
# Dependencies: move2, sf, dplyr, tidyr
# Notes:
#   Relies on check_deployment_window(), min_duration_days, and gap_threshold_h
#   being defined in the calling environment.
#   mt_as_event_attribute(everything()) promotes track-level columns to event-level;
#   as_tibble() on a move2 object silently drops track data — flattening first avoids this.

processTrack <- function(dat,
                         min_duration_days = 60,
                         gap_threshold_h = 72) {
  
  # check
  qc <- check_deployment_window(dat)
  message(sum(qc$fixes_before), " track(s) with fixes before deployment on timestamp")
  message(sum(qc$fixes_after),  " track(s) with fixes after deployment off timestamp")
  
  # flatten move2 structure
  dat <- dat |>
    mt_as_event_attribute(everything()) |>
    mutate(lon = st_coordinates(dat)[, 1],
           lat = st_coordinates(dat)[, 2]) |>
    st_drop_geometry() |>
    as_tibble()
  
  # remove duplicate timestamps per individual
  dat <- dat |>
    arrange(deployment_id, timestamp) |>
    distinct(deployment_id, timestamp, .keep_all = TRUE)
  
  # drop failed locations
  n_missing <- sum(is.na(dat$lat) | is.na(dat$lon))
  message("Dropping ", n_missing, " missing locations")
  dat <- dat |> filter(!is.na(lat), !is.na(lon))
  
  # drop tracks shorter than minimum duration
  drop_ids <- dat |>
    group_by(deployment_id) |>
    summarise(duration_days = as.numeric(difftime(max(timestamp), min(timestamp), units = "days")),
              .groups = "drop") |> 
    filter(duration_days < min_duration_days) |>
    pull(deployment_id)
  
  message("Dropping ", length(drop_ids), " track(s) shorter than ", min_duration_days, " days")
  dat <- dat |> filter(!deployment_id %in% drop_ids)
  
  # label segments separated by gaps exceeding threshold
  dat <- dat |>
    arrange(deployment_id, timestamp) |>
    group_by(deployment_id) |>
    mutate(
      interval_h  = as.numeric(difftime(timestamp, lag(timestamp), units = "hours")),
      segment_id  = cumsum(replace_na(interval_h, 0) > gap_threshold_h) + 1L,
      subtrack_id = paste(deployment_id, sprintf("%02d", segment_id), sep = "_")
    ) |>
    ungroup()
  
  message(n_distinct(dat$deployment_id), " animal(s) and ",
          n_distinct(dat$subtrack_id), " subtrack(s) returned")
  
  return(dat)
}

# ends
