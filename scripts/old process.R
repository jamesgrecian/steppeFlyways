###########################################################
### Take the ingested GPS data and process for analysis ###
###########################################################

# next steps with the analysis
# try different gaps as the filter for cut offs
# it may be as simple as saying we didn't interpolate gaps greater than 48 or 72 hours
# also remove animals tracked for less than 60 days or that didn't move below set latitude threshold?

# should be easy to have that in a table/ html to share with the wider group before June 4th

# 2026-06-03

# load libraries
library(tidyverse)
library(move2)
library(sf)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(patchwork)
library(aniMotum)

source("R/make_map_furniture.R")
source("R/check_deployment_window.r")

# display CRS
laea_crs <- "+proj=laea +lat_0=30 +lon_0=50 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

# import a dataset
dat <- readRDS("data/raw/tracking/steppe_eagles_581388215.rds")
#dat <- readRDS("data/raw/tracking/steppe_eagles_5960106361.rds")

# check that the start and end are correct
check_deployment_window(dat)

# flatten move2 structure after QC
dat <- dat |>
  mt_as_event_attribute(everything()) |>
  mutate(lon = st_coordinates(dat)[, 1],
         lat = st_coordinates(dat)[, 2]) |>
  st_drop_geometry() |>
  as_tibble()

# remove duplicate timestamps per individual before any further processing
dat <- dat |>
  arrange(deployment_id, timestamp) |>
  distinct(deployment_id, timestamp, .keep_all = TRUE)

# go through each track and provide some summary info
# duration
# number of fixes
# data gaps?

gap_threshold <- 72  # hours

deployment_summary <- dat |>
  arrange(deployment_id, timestamp) |>
  group_by(deployment_id) |>
  mutate(interval = as.numeric(difftime(timestamp, lag(timestamp), units = "hours"))) |>
  summarise(
    track_start       = min(timestamp),
    track_end         = max(timestamp),
    duration_days     = as.numeric(difftime(track_end, track_start, units = "days")),
    n_fixes           = n(),
    median_interval_h = median(interval, na.rm = TRUE),
    max_gap_h         = max(interval, na.rm = TRUE),
    n_gaps            = sum(interval > gap_threshold, na.rm = TRUE),
    .groups = "drop"
  )

deployment_summary |> arrange(n_gaps) |> print(n = Inf)

drop_track_id <- deployment_summary |> filter(duration_days < 60) |> pull(deployment_id)
dat <- dat |> filter(!deployment_id %in% drop_track_id)

# split track into segments when data gaps are greater than 72 hours
dat <- dat |>
  arrange(deployment_id, timestamp) |>
  group_by(deployment_id) |>
  mutate(
    interval    = as.numeric(difftime(timestamp, lag(timestamp), units = "hours")),
    # cumsum counts gap threshold crossings; +1 starts segment numbering at 1
    segment_id  = cumsum(replace_na(interval, 0) > gap_threshold) + 1L,
    subtrack_id = paste(deployment_id, sprintf("%02d", segment_id), sep = "_")
  ) |>
  ungroup()

deployment_summary <- dat |>
  group_by(deployment_id) |>
  summarise(
    track_start       = min(timestamp),
    track_end         = max(timestamp),
    duration_days     = as.numeric(difftime(track_end, track_start, units = "days")),
    n_fixes           = n(),
    median_interval_h = median(interval, na.rm = TRUE),
    max_gap_h         = max(interval, na.rm = TRUE),
    n_gaps            = sum(interval > gap_threshold, na.rm = TRUE),
    n_segments        = n_distinct(segment_id),
    .groups = "drop"
  ) |>
  mutate(segments_consistent = n_segments == n_gaps + 1)

deployment_summary |> filter(!segments_consistent)


segment_summary <- dat |>
  group_by(deployment_id, segment_id, subtrack_id) |>
  summarise(
    segment_start = min(timestamp),
    segment_end   = max(timestamp),
    duration_days = as.numeric(difftime(segment_end, segment_start, units = "days")),
    n_fixes       = n(),
    .groups = "drop"
  )

segment_summary |> arrange(duration_days) |> print(n = Inf)
drop_subtrack_id <- segment_summary |> filter(duration_days < 7) |> pull(subtrack_id)

# format for aniMotum
df <- dat |> 
  filter(!subtrack_id %in% drop_subtrack_id) |>
  mutate(lc = "G") |> 
  dplyr::select(id = "subtrack_id", date = "timestamp", lc = "lc", lon = "lon", lat = "lat") |>
  filter(!is.na(lat), !is.na(lon))

# confirm no subtracks have duplicate or out-of-order timestamps before fitting
df |>
  group_by(id) |>
  summarise(ordered = all(diff(as.numeric(date)) > 0)) |>
  filter(!ordered) |>
  print(n = Inf)


# fit CRW state-space model via aniMotum; regularise to 12-hour time steps
fit <- fit_ssm(df, model = "crw", vmax = 25, time.step = 12, pf = F)

ploc <- grab(fit, what = "predicted")
ploc <- ploc |> mutate(deployment_id = sub("_\\d+$", "", id))

ggplot() + 
  geom_point(aes(x = lon, y = lat), data = df) +
  geom_path(aes(x = lon, y = lat, group = id), data = ploc, colour = "red") +
  facet_wrap(~deployment_id)

# TODO: review and formalise exclusions below into an explicit filter with reasons
#drop id 21
#drop id 27
#drop 30
# id 23 is weird
# 31 and 32 34 37 no migration
# drop 33
# drop 35

# check 581509094 -- interpolation over a large gap?
