# ---
# Script:  03_summarise.R
# Purpose: Deployment summary table for each study in data/raw/tracking/.
#          Self-contained — processes each RDS file independently.
#          Distances computed from raw GPS fixes within segments only;
#          does not require the SSM fit.
# Date:    2026-06-03
# ---

library(tidyverse)
library(move2)
library(sf)
library(gt)

gap_threshold  <- 72   # hours — keep consistent with process.R
min_track_days <- 60   # minimum deployment duration to include

# --- helper functions ------------------------------------------------

haversine_km <- function(lon1, lat1, lon2, lat2) {
  R    <- 6371
  phi1 <- lat1 * pi / 180; phi2 <- lat2 * pi / 180
  dphi <- (lat2 - lat1) * pi / 180
  dlam <- (lon2 - lon1) * pi / 180
  a    <- sin(dphi/2)^2 + cos(phi1) * cos(phi2) * sin(dlam/2)^2
  2 * R * asin(sqrt(a))
}

# load a move2 RDS, flatten to tibble, deduplicate, and segment
process_study <- function(path) {

  raw    <- readRDS(path)
  coords <- st_coordinates(raw)   # extract before dropping geometry

  dat <- raw |>
    mt_as_event_attribute(everything()) |>
    st_drop_geometry() |>
    as_tibble() |>
    mutate(lon = coords[, "X"], lat = coords[, "Y"]) |>
    arrange(deployment_id, timestamp) |>
    distinct(deployment_id, timestamp, .keep_all = TRUE)

  # drop short deployments
  drop_track_id <- dat |>
    group_by(deployment_id) |>
    summarise(
      duration = as.numeric(difftime(max(timestamp), min(timestamp), units = "days")),
      .groups  = "drop"
    ) |>
    filter(duration < min_track_days) |>
    pull(deployment_id)

  dat <- dat |>
    filter(!deployment_id %in% drop_track_id) |>
    group_by(deployment_id) |>
    mutate(
      interval    = as.numeric(difftime(timestamp, lag(timestamp), units = "hours")),
      # cumsum counts gap threshold crossings; +1 starts segment numbering at 1
      segment_id  = cumsum(replace_na(interval, 0) > gap_threshold) + 1L,
      subtrack_id = paste(deployment_id, sprintf("%02d", segment_id), sep = "_")
    ) |>
    ungroup()

  dat
}

# build and return a gt summary table for one processed study tibble
build_summary_table <- function(dat, study_label) {

  deployment_summary <- dat |>
    group_by(deployment_id) |>
    summarise(
      track_start       = min(timestamp),
      track_end         = max(timestamp),
      duration_days     = as.numeric(difftime(track_end, track_start, units = "days")),
      n_fixes           = n(),
      median_interval_h = median(interval, na.rm = TRUE),
      n_gaps            = sum(interval > gap_threshold, na.rm = TRUE),
      n_segments        = n_distinct(segment_id),
      .groups           = "drop"
    )

  # distances within segments to avoid spanning data gaps
  dist_summary <- dat |>
    arrange(subtrack_id, timestamp) |>
    group_by(subtrack_id) |>
    mutate(dist_km = haversine_km(lag(lon), lag(lat), lon, lat)) |>
    group_by(deployment_id) |>
    summarise(total_dist_km = round(sum(dist_km, na.rm = TRUE)), .groups = "drop") |>
    mutate(deployment_id = as.character(deployment_id))

  n_individuals <- nrow(deployment_summary)

  tbl <- deployment_summary |>
    mutate(deployment_id = as.character(deployment_id)) |>
    left_join(dist_summary, by = "deployment_id") |>
    transmute(
      deployment_id,
      track_start       = as.Date(track_start),
      track_end         = as.Date(track_end),
      duration_days     = round(duration_days),
      n_fixes,
      median_interval_h = round(median_interval_h, 2),
      n_gaps,
      n_segments,
      total_dist_km
    ) |>
    arrange(track_start)

  tbl |>
    gt() |>
    tab_header(
      title    = md("**Steppe Eagle Telemetry — Deployment Summary**"),
      subtitle = glue::glue("{n_individuals} individuals | {study_label}")
    ) |>
    cols_label(
      deployment_id     = "Tag ID",
      track_start       = "Start",
      track_end         = "End",
      duration_days     = "Duration (days)",
      n_fixes           = "No. fixes",
      median_interval_h = "Median interval (h)",
      n_gaps            = html(glue::glue("Gaps &gt;{gap_threshold} h")),
      n_segments        = "Segments",
      total_dist_km     = "Distance (km)"
    ) |>
    fmt_number(columns = total_dist_km, decimals = 0, use_seps = TRUE) |>
    fmt_date(columns = c(track_start, track_end), date_style = "yMd") |>
    tab_footnote(
      glue::glue("Distances from raw GPS fixes within segments; steps spanning gaps >{gap_threshold} h excluded.")
    ) |>
    opt_interactive()
}

# --- run for each study ----------------------------------------------

rds_files <- list.files("data/raw/tracking", pattern = "\\.rds$", full.names = TRUE)

for (path in rds_files) {
  study_label <- tools::file_path_sans_ext(basename(path))
  message("\nProcessing: ", study_label)
  dat <- process_study(path)
  print(build_summary_table(dat, study_label))
}
