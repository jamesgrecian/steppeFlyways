###################
### 01_ingest.r ###
###################

# Pull Steppe Eagle telemetry from Movebank and cache locally
# This is download only. No QC or processing.
#
# To access the movebank data you will need to store your movebank credentials.
# You only need to do this once:
# install.packages(c("move2", "keyring", "here"))
# move2::movebank_store_credentials("your_username", "your_password")
#
# Each study also requires a one-off licence acceptance via the Movebank
# website before the API will release data.
#

# load libraries
library(tidyverse)
library(move2)
library(here)

# Long timeout — Movebank pulls can be slow
options(timeout = 600)

# What studies are available

all_studies <- movebank_download_study_info()

steppe_studies <- all_studies |>
  filter(map_lgl(taxon_ids,
                 ~ isTRUE(any(grepl("Aquila nipalensis", .x, ignore.case = TRUE)))))

downloadable <- steppe_studies |>
  filter(i_have_download_access == TRUE)

# Pull

cache_dir <- here("data", "raw", "tracking")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

# list available ids
downloadable |> filter(id != 6793037828) # 6793037828 is a subset of 581388215

# download each study as an rds file and store locally:

# Efrat & Sapir
study <- movebank_download_study(
  581388215,
  sensor_type_id = "gps",
  attributes     = "all")
saveRDS(study, file.path(cache_dir, "steppe_eagles_581388215.rds"))

# Ksenia_ACBK
study <- movebank_download_study(
  5960106361,
  sensor_type_id = "gps",
  attributes     = "all"
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_5960106361.rds"))

# Katzner, McGrady, Miller & Buij
study <- movebank_download_study(
  8356675834,
  sensor_type_id = "gps",
  attributes     = "all"
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_8356675834.rds"))

# McGrady Oman
study <- movebank_download_study(
  635402976,
  sensor_type_id = "gps",
  attributes     = "all"
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_635402976.rds"))

# McGrady Kuwait
study <- movebank_download_study(
  1050563018,
  sensor_type_id = "gps",
  attributes     = "all"
)
# dataset contains other species
mt_track_data(study) |> count(taxon_canonical_name)
# filter just steppe eagles
study <- study |> filter_track_data(taxon_canonical_name == "Aquila nipalensis")
saveRDS(study, file.path(cache_dir, "steppe_eagles_1050563018.rds"))

# Batmunkh Davaasuren 
study <- movebank_download_study(
  1002303073,
  sensor_type_id = "gps",
  attributes     = "all"
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_1002303073.rds"))

# Ralph Buij Kenya
study <- movebank_download_study(
  6414710366,
  sensor_type_id = "gps",
  attributes     = "all"
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_6414710366.rds"))

################################################
### Additional birds shared outside movebank ###
################################################

# process on bird from Mohammad Alaqra @ rscn in Jordan that wintered in Chad
library(readxl) 
dat <- readxl::read_xls("data/raw/tracking/steppe_eagles_rscn_E009.xls")
# data are the first 230 rows
dat <- dat[1:230,]
# there are zero months, change these to January
dat <- dat |> mutate(Date = str_replace(Date, "^(\\d+)/0/", "\\1/1/"))
# there are impossible dates - Sept and June have only 30 days
dat <- dat |> mutate(Date = str_replace_all(Date, c("^31/9/" = "30/9/",
                                                    "^31/6/" = "30/6/")))
# then convert to date object
dat <- dat |> mutate(Date = dmy(Date))
# then combine to datetime column
dat <- dat |> mutate(timestamp = ymd_hms(paste(Date, Time)))
# convert location to numeric
dat <- dat |> mutate(Latitude = as.numeric(Latitude),
                     Longitude = as.numeric(Longitude))
dat <- dat |> mutate(deployment_id = 1)
dat <- dat |> dplyr::select(deployment_id, timestamp, Latitude, Longitude)

# convert to move object before saving
require(move2)
dat <- dat |> mt_as_move2(track_id_column = "deployment_id",
                          time_column = "timestamp",
                          coords = c("Longitude", "Latitude"),
                          crs = 4326)
saveRDS(dat, "data/raw/tracking/steppe_eagles_rscn_E009.rds")


# four additional birds from Batmunkh
# three have this format
eobs_files <- list.files("data/raw/tracking", pattern = "Steppe eagle-", full.names = TRUE)
eobs <- eobs_files |>
  set_names(str_extract(basename(eobs_files), "^\\d+")) |>
  map(read_csv, col_types = cols(.default = "c")) |>
  list_rbind(names_to = "tag_local_identifier") |>
  mutate(timestamp = ymd_hms(timestamp, tz = "UTC"),
         individual_local_identifier = tag_local_identifier) |>
  type_convert(col_types = cols(tag_local_identifier = "c",
                                individual_local_identifier = "c")) |>
  # each fix can appear twice: a sparse record (key-bin-checksum 0, no eobs attributes)
  # and a full decoded record - keep the full one where both exist
  arrange(individual_local_identifier, timestamp, is.na(`eobs:horizontal-accuracy-estimate`)) |>
  distinct(individual_local_identifier, timestamp, .keep_all = TRUE)

# then another animal shared like this (this is the updated file with more data)
rcees <- read_csv("data/raw/tracking/rcees1833_v2.csv", show_col_types = FALSE) |>
  drop_na(`Decimal Latitude`, `Decimal Longitude`) |>
  transmute(individual_local_identifier = `Data ID`,
            tag_local_identifier = `Data ID`,
            timestamp = mdy_hm(`Date(UTC)`, tz = "UTC"),
            `location-lat` = `Decimal Latitude`,
            `location-long` = `Decimal Longitude`,
            `height-above-ellipsoid` = Altitude,
            heading = Heading,
            `ground-speed` = Speed) |>
  arrange(timestamp)

# Combine and convert
eobs_mt <- bind_rows(eobs, rcees) |>
  drop_na(`location-long`, `location-lat`) |>
  arrange(individual_local_identifier, timestamp) |>
  mt_as_move2(coords = c("location-long", "location-lat"),
              time_column = "timestamp",
              track_id_column = "individual_local_identifier",
              crs = 4326) |>
  mt_as_track_attribute(tag_local_identifier)

# Checks
eobs_mt |> count(individual_local_identifier)
mt_has_unique_location_time_records(eobs_mt)
range(eobs_mt$timestamp)

saveRDS(eobs_mt, "data/raw/tracking/steppe_eagles_Batmunkh.rds")


# Two birds shared from DAD in Turkey
bird_1 <- read_csv("data/raw/tracking/244667_20261001_084200.csv")
bird_1 <- bird_1 |> arrange(UTC_datetime) |> slice(-(1:2))
bird_2 <- read_csv("data/raw/tracking/244668_20261001_084300.csv")
bird_2 <- bird_2 |> arrange(UTC_datetime) |> slice(-(1:2))

dad <- bird_1 |> bind_rows(bird_2) |>
  filter(str_detect(datatype, "GPS")) |>
  filter(!is.na(Latitude), !is.na(Longitude), !(abs(Latitude) < 1 & abs(Longitude) < 1)) |>
  transmute(individual_local_identifier = as.character(device_id),
            tag_local_identifier = as.character(device_id),
            timestamp = UTC_datetime,
            `location-lat` = Latitude,
            `location-long` = Longitude,
            `height-above-msl` = Altitude_m,
            `ground-speed` = speed_km_h / 3.6, # Movebank stores m/s
            heading = direction_deg,
            `gps:satellite-count` = satcount,
            `gps:hdop` = hdop,
            `tag-voltage` = U_bat_mV) |>
  arrange(individual_local_identifier, timestamp) |>
  distinct(individual_local_identifier, timestamp, .keep_all = TRUE)

dad_mt <- dad |>
  mt_as_move2(coords = c("location-long", "location-lat"),
              time_column = "timestamp",
              track_id_column = "individual_local_identifier",
              crs = 4326) |>
  mt_as_track_attribute(tag_local_identifier)

# Checks
dad_mt |> count(individual_local_identifier)
mt_has_unique_location_time_records(dad_mt)
range(dad_mt$timestamp)

saveRDS(dad_mt, "data/raw/tracking/steppe_eagles_DAD.rds")

# McGrady & Meyburg
dat <- read_csv("data/raw/tracking/171328_20260601_064200_GPSonly.csv") |>
  arrange(UTC_datetime)

dat <- dat |>
  filter(str_detect(datatype, "GPS")) |>
  filter(!is.na(Latitude), !is.na(Longitude), !(abs(Latitude) < 1 & abs(Longitude) < 1)) |>
  filter(Latitude <= 40) |>
  transmute(individual_local_identifier = as.character(device_id),
            tag_local_identifier = as.character(device_id),
            timestamp = UTC_datetime,
            `location-lat` = Latitude,
            `location-long` = Longitude,
            `height-above-msl` = Altitude_m,
            `ground-speed` = speed_km_h / 3.6, # Movebank stores m/s
            heading = direction_deg,
            `gps:satellite-count` = satcount,
            `gps:hdop` = hdop,
            `tag-voltage` = U_bat_mV) |>
  arrange(individual_local_identifier, timestamp) |>
  distinct(individual_local_identifier, timestamp, .keep_all = TRUE)

dat_mt <- dat |>
  mt_as_move2(coords = c("location-long", "location-lat"),
              time_column = "timestamp",
              track_id_column = "individual_local_identifier",
              crs = 4326) |>
  mt_as_track_attribute(tag_local_identifier)

saveRDS(dat_mt, "data/raw/tracking/steppe_eagles_Meyburg_171328.rds")


################################################
### RRRCN data from Igor Karyakin 2026-11-20 ###
################################################

require(sf)
require(move2)
require(tidyverse)
source("R/read_karyakin_kml.R")

# list the 43 files
fn <- list.files("data/raw/tracking/Karyakin", full.names = TRUE)

# load and process the kml files and convert to sf tibble
# no tag IDs in the KML files; tag_local_identifier added empty to match the
# other flat-file studies
dat <- read_karyakin_kml(fn, tz = "UTC")
dat <- dat |>
  rename(individual_local_identifier = track_id) |>
  mutate(tag_local_identifier = NA_character_)


# save as move2 object and output
dat_mt <- mt_as_move2(dat, time_column = "timestamp", track_id_column = "individual_local_identifier") |>
  mt_as_track_attribute(tag_local_identifier)
saveRDS(dat_mt, "data/raw/tracking/steppe_eagles_Karyakin.rds")

# ends
