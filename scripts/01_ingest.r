# ---
# Script:  01_ingest.R
# Purpose: Pull Steppe Eagle telemetry from Movebank and cache locally.
#          Download only — no QC or processing.
# ---
#
# Prerequisites (one-time, run interactively in the console):
#   install.packages(c("move2", "keyring", "here"))
#   move2::movebank_store_credentials("your_username", "your_password")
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

# Efrat & Sapir
# 6793037828 is a subset of 581388215
study <- movebank_download_study(
  581388215,
  sensor_type_id = "gps",
  attributes     = NULL)
saveRDS(study, file.path(cache_dir, "steppe_eagles_581388215.rds"))

# Ksenia_ACBK
study <- movebank_download_study(
  5960106361,
  sensor_type_id = "gps",
  attributes     = NULL
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_5960106361.rds"))

# Katzner, McGrady, Miller & Buji
study <- movebank_download_study(
  8356675834,
  sensor_type_id = "gps",
  attributes     = NULL
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_8356675834.rds"))

# McGrady Oman
study <- movebank_download_study(
  635402976,
  sensor_type_id = "gps",
  attributes     = NULL
)
saveRDS(study, file.path(cache_dir, "steppe_eagles_635402976.rds"))




# library(readxl) 
# dat <- readxl::read_xls("data/raw/tracking/steppe_eagles_rscn_E009.xls")
# 
# head(dat)
# 
# dat |> mutate(datetime = as.POSIXct(paste(dat$Date, dat$Time), format = "%d-%m-%y %H:%M:%S"))
# 
# dat <- dat |> mutate(Latitude = as.numeric(Latitude),
#                      Longitude = as.numeric(Longitude))
