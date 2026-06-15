# Function: check_deployment_window
# Description: Compare each track's actual time range against its recorded
#              deployment on/off timestamps and flag fixes outside the window.
# Author: James Grecian
# Date: 2026-05-19
# Inputs:
#   mv — move2 object with deployment_id as the track ID and
#        mt_track_data() containing deploy_on/off_timestamp where available
# Outputs:
#   tibble with deployment_id, track_start, track_end,
#   deploy_on_timestamp, deploy_off_timestamp, fixes_before, fixes_after
# Dependencies: move2, dplyr, tibble
# Notes: Missing deploy columns or NA values resolve fixes_before/after to
#        FALSE rather than crashing.

check_deployment_window <- function(mv) {
  
  track_range <- tibble::tibble(
    deployment_id = mt_track_id(mv),
    time          = mt_time(mv)) |>
    dplyr::group_by(deployment_id) |>
    dplyr::summarise(track_start = min(time), track_end = max(time))
  
  deployments <- mt_track_data(mv) |>
    dplyr::select(dplyr::any_of(c("deployment_id",
                                  "deploy_on_timestamp",
                                  "deploy_off_timestamp")))
  
  if (!"deploy_on_timestamp"  %in% names(deployments)) {
    deployments$deploy_on_timestamp  <- as.POSIXct(NA, tz = "UTC")
  }
  if (!"deploy_off_timestamp" %in% names(deployments)) {
    deployments$deploy_off_timestamp <- as.POSIXct(NA, tz = "UTC")
  }
  
  track_range |>
    dplyr::left_join(deployments, by = "deployment_id") |>
    dplyr::mutate(fixes_before = !is.na(deploy_on_timestamp)  &
                    track_start < deploy_on_timestamp,
                  fixes_after  = !is.na(deploy_off_timestamp) &
                    track_end   > deploy_off_timestamp)
}
