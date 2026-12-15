#################################################
### Trim individual data sets before analysis ###
#################################################

# 2026-12-15
# Prep steppe eagle data sets for analysis
# Drop animals identified during cleaning and summary steps
# Remove erroneous locations and end-of-track data from probable mortalities
# Thin to one fix per 4 h
# Output is common data set for next steps

# libraries
require(tidyverse)
require(sf)
require(move2)

#################
### Load data ###
#################

# exclude ACBK individuals that are duplicated in RRRCN dataset
files <- list.files("data/cleaned", pattern = "\\.rds$", full.names = T)
files <- files[!grepl("5960106361", files)] # drop ACBK duplicates

# movebank studies don't have to have the exact same columns
# pull only the columns needed for the analyses and thin to 4 h
dat <- lapply(files, \(f) readRDS(f) |>
                mt_filter_per_interval(unit = "4 hours", criterion = "first") |>
                select(timestamp, individual_local_identifier) |>
                select_track_data(individual_local_identifier)) |>
  mt_stack(.track_combine = "check_unique")

##################
### Exclusions ###
##################

# drop animals that moved less than 50 km from their first location (see 03_summarise.R)
drop_id <- c("Todd 2017 Ad F", "29", "37", "292-2-Rahit", "354-Iya", "358-Konyr")
dat <- dat |> filter_track_data(!individual_local_identifier %in% drop_id)

# manual edits after visual review of the RRRCN QC plots (2026-12-11)
# 352-Nayzagai: 3 days at the nest then 2 days 13 months later, dropped
# 225-Shira: no useful data after January 2021, trim
dat <- dat |> filter_track_data(individual_local_identifier != "352-Nayzagai")
dat <- dat[!(mt_track_id(dat) == "225-Shira" & mt_time(dat) >= as.POSIXct("2021-02-01", tz = "UTC")), ]

# isolated out-and-back fixes (probable GPS spoofing or timestamp errors)
# found by visual inspection CRAWL segments
spikes <- tibble::tribble(
  ~bird,        ~time,
  "350-Batyr",  "2026-04-11 03:24:27",
  "181928",     "2023-04-26 10:19:43",
  "181928",     "2023-04-26 12:00:46",
  "181930",     "2023-04-18 22:50:45",
  "322-Zaki",   "2026-04-13 00:01:00",
  "350-Batyr",  "2026-08-25 09:23:51"
) |>
  mutate(time = as.POSIXct(time, tz = "UTC"))

dat <- dat[!paste(mt_track_id(dat), mt_time(dat)) %in% paste(spikes$bird, spikes$time), ]

#############################
### End-of-track trimming ###
#############################

# Check for extended stationary periods at end of track that suggest death or failure
# Summarise script flags stationary_days > 30 then inspect visually
# If a bird stationary within 5 km of single location until tracking ended and
# through a time period in which migration was expected, treat as probable mortality
# or tag loss. Remove locations after the last movement > 5 km from the final position

# 136-Ayna, 137-Sarygul, 172-Aman: stationary on the wintering grounds, no spring migration
dat <- dat[!(mt_track_id(dat) == "136-Ayna"    & mt_time(dat) > as.POSIXct("2023-12-30 07:16:00", tz = "UTC")), ]
dat <- dat[!(mt_track_id(dat) == "137-Sarygul" & mt_time(dat) > as.POSIXct("2022-12-07 05:58:00", tz = "UTC")), ]
dat <- dat[!(mt_track_id(dat) == "172-Aman"    & mt_time(dat) > as.POSIXct("2023-01-22 07:43:00", tz = "UTC")), ]

# 319-Ziba: 2024 nestling, stationary through its first autumn migration window
dat <- dat[!(mt_track_id(dat) == "319-Ziba" & mt_time(dat) > as.POSIXct("2024-09-28 12:54:00", tz = "UTC")), ]

##############
### Output ###
##############

# check: number of individuals in the analysis
length(unique(mt_track_id(dat)))

saveRDS(dat, "data/processed/steppe_eagles_complete_4h.rds")

