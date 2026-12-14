#########################################
### Use move2 functions to clean data ###
#########################################

# 2026-10-15

# This script removes duplicates (mt_filter_first) and then identifies outliers
# using the move2utils helper functions. These are wrapped in a custom function
# flag_outliers.r. The output is the cleaned track, and a saved image showing the
# outliers. The cleaned data is written to data/cleaned

#remotes::install_gitlab("anenvi/r-packages/move2utils", host = "gitlab.mpcdf.mpg.de", build_vignettes=TRUE)
library(tidyverse)
library(sf)
library(move2)
library(move2utils)
library(patchwork)

# function uses move2 speed, bridge and detour functions
# outliers are plotted and removed
# clean track is returned
source("R/flag_outliers.R")

# Run the function by tagging program
# Visually check each plot to ensure filter is behaving

# output directory for figures, data and summaries
dir.create("data/cleaned", recursive = TRUE, showWarnings = FALSE)
dir.create("figures/qc", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

# Efrat & Sapir
# 581388215
dat <- readRDS("data/raw/tracking/steppe_eagles_581388215.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_581388215.rds")
write.csv(clean_track$qc, "outputs/qc_log_581388215.csv", row.names = FALSE)


# Katzner, McGrady, Miller & Buij
# 8356675834,
dat <- readRDS("data/raw/tracking/steppe_eagles_8356675834.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_8356675834.rds")
write.csv(clean_track$qc, "outputs/qc_log_8356675834.csv", row.names = FALSE)


# McGrady Oman
# 635402976
dat <- readRDS("data/raw/tracking/steppe_eagles_635402976.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_635402976.rds")
write.csv(clean_track$qc, "outputs/qc_log_635402976.csv", row.names = FALSE)


# Ksenia_ACBK
# 5960106361
dat <- readRDS("data/raw/tracking/steppe_eagles_5960106361.rds")

# replace Nabi and Ziba with the original tag files from Ksenia (16th Oct 2026):
# Ziba's fixes were uploaded into Nabi's Movebank deployment as well as its own
swap <- c("Nabi", "Ziba")

# Movebank track attributes for the two birds, to reattach to the CSV data
swap_trk <- mt_track_data(dat) |>
  filter(individual_local_identifier %in% swap)

# drop their Movebank events
dat <- dat |> filter_track_data(!individual_local_identifier %in% swap)

# the DMS Lat/Lon fields use " as the seconds symbol inside quoted fields,
# which breaks CSV parsing; move it after the N/E so each field closes properly
read_tag <- \(f) {
  x <- readLines(f)
  x <- gsub('"([NSEW])"', '\\1"', x)
  read_csv(I(x), show_col_types = FALSE)
}

csv <- bind_rows(
  read_tag("data/raw/tracking/Nabi_2026oct.csv") |>
    mutate(individual_local_identifier = "Nabi"),
  read_tag("data/raw/tracking/Ziba_2026oct.csv") |>
    mutate(individual_local_identifier = "Ziba")
) |>
  transmute(individual_local_identifier,
            timestamp = `GPS Timestamp`,
            lon = Longitude,
            lat = Latitude) |>
  mt_as_move2(coords = c("lon", "lat"), crs = 4326,
              time_column = "timestamp", track_id_column = "individual_local_identifier") |>
  mt_set_track_data(swap_trk)

dat <- mt_stack(dat, csv)
dat <- dat[order(mt_track_id(dat), mt_time(dat)), ]
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_5960106361.rds")
write.csv(clean_track$qc, "outputs/qc_log_5960106361.csv", row.names = FALSE)


# McGrady Kuwait
# 1050563018,
dat <- readRDS("data/raw/tracking/steppe_eagles_1050563018.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_1050563018.rds")
write.csv(clean_track$qc, "outputs/qc_log_1050563018.csv", row.names = FALSE)


# Batmunkh Davaasuren 
# 1002303073
dat <- readRDS("data/raw/tracking/steppe_eagles_1002303073.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_1002303073.rds")
write.csv(clean_track$qc, "outputs/qc_log_1002303073.csv", row.names = FALSE)


# Ralph Buij Kenya
# 6414710366
dat <- readRDS("data/raw/tracking/steppe_eagles_6414710366.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_6414710366.rds")
write.csv(clean_track$qc, "outputs/qc_log_6414710366.csv", row.names = FALSE)


#####################################################
### Additional birds shared from outside Movebank ###
#####################################################

# Batmunkh
# steppe_eagles_Batmunkh.rds
dat <- readRDS("data/raw/tracking/steppe_eagles_Batmunkh.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_Batmunkh.rds")
write.csv(clean_track$qc, "outputs/qc_log_Batmunkh.csv", row.names = FALSE)


# RSCN Jordan
dat <- readRDS("data/raw/tracking/steppe_eagles_rscn_E009.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns; add individual (ring number) to match Movebank studies
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character),
                    individual_local_identifier = "E009",
                    tag_local_identifier        = NA_character_) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mt_set_track_id("individual_local_identifier")

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_rscn_E009.rds")
write.csv(clean_track$qc, "outputs/qc_log_rscn_E009.csv", row.names = FALSE)


# DAD Turkey
dat <- readRDS("data/raw/tracking/steppe_eagles_DAD.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_DAD.rds")
write.csv(clean_track$qc, "outputs/qc_log_DAD.csv", row.names = FALSE)


# McGrady & Meyburg
# Al Karak Jordan (31.238, 35.932)
# silver ring with black letters M9 51
dat <- readRDS("data/raw/tracking/steppe_eagles_Meyburg_171328.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_Meyburg_171328.rds")
write.csv(clean_track$qc, "outputs/qc_log_Meyburg_171328.csv", row.names = FALSE)


# RRRCN data from Igor Karyakin
# 2026-11-20
dat <- readRDS("data/raw/tracking/steppe_eagles_Karyakin.rds")
dat <- dat[!sf::st_is_empty(dat), ]
dat <- dat |> mt_filter_unique("first")

# 177-Uragan: locations west of 40°E are erroneous (visual review of QC plots, 2026-12-11)
lon <- st_coordinates(dat)[, 1]
dat <- dat[!(mt_track_id(dat) == "177-Uragan" & lon < 40), ]

# run outlier flagging
clean_track <- dat |> flag_outliers(v_max = 40, plot_dir = "figures/qc")

# reformat id columns
clean_track$data <- clean_track$data |>
  mutate_track_data(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character)) |>
  mutate(across(any_of(c("deployment_id", "tag_id", "individual_id")), as.character))

# save outputs
saveRDS(clean_track$data, "data/cleaned/steppe_eagles_Karyakin.rds")
write.csv(clean_track$qc, "outputs/qc_log_Karyakin.csv", row.names = FALSE)

#########################
### Load all QC files ###
#########################

fn <- list.files("outputs", pattern = "^qc_log_.*\\.csv$", full.names = TRUE)
qc_list <- lapply(fn, read.csv, colClasses = c(track = "character"))
names(qc_list) <- gsub("qc_log_|\\.csv", "", basename(fn))
qc_all <- dplyr::bind_rows(qc_list, .id = "study")
write.csv(qc_all, "outputs/qc_all_summary.csv", row.names = FALSE)

# ends

