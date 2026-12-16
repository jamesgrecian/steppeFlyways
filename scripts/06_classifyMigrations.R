#######################################################
### Classify migration segments for flyway analysis ###
#######################################################

# 2026-11-16
# 2026-12-15 updated pipeline with additional data

# One relatively objective way to do this is through an HMM
# Can the movement paths be split into migratory and resident phases based on
# differences in step length and turning angle distributions?

# Data are very high resolution and may last several years
# 2 minute resolution GPS data isn't going to identify broad-scale behavioural change
# data are thinned to 4-hr fixes in 04_trim.R (the same data as the BBMM)
# Split tracks where there are large gaps - 72 hrs
# can neither interpolate across or identify behaviour from the gaps
# HMM needs exact time intervals, so use CRAWL within momentuHMM to regularise

# load libraries
require(tidyverse)
require(sf)
require(move2)
require(lubridate)
require(momentuHMM)
source("R/label_migrations.R")

# define a projection
laea_crs <- "+proj=laea +lat_0=30 +lon_0=70 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

#################
### Load data ###
#################

# load the common analysis dataset from 04_trim.R
dat <- readRDS("data/processed/steppe_eagles_complete_4h.rds")

# reproject to the equal-area projection
dat_prj <- dat |> st_transform(laea_crs)

##########################
### Segment and impute ###
##########################

# these filtered tracks still contain gaps - large gaps cause problems
# classifying behaviour with HMM will require regular locations and large
# gaps would be interpolated over, so instead split each track into
# segments at gaps longer than max_gap_h, drop segments too short to fit,
# then impute daily locations within each segment using CRAWL

max_gap_h <- 72          # gaps longer than this are not imputed across

# create data frame and identify gaps
xy <- st_coordinates(dat_prj)

obs <- data.frame(bird = as.character(mt_track_id(dat_prj)),
                  time = mt_time(dat_prj),
                  x = xy[, 1] / 1000,       # km
                  y = xy[, 2] / 1000) |>
  arrange(bird, time) |>
  group_by(bird) |>
  mutate(dt_h = as.numeric(difftime(time, lag(time), units = "hours")), # time gap
         seg = cumsum(is.na(dt_h) | dt_h > max_gap_h),                  # new segment after each gap > max_gap_h
         ID = paste(bird, seg, sep = "_")) |>
  ungroup()

# crawl will struggle to interpolate sections that are short
# drop sections that are less than 10 days
drop_ids <- obs |> count(ID) |> filter(n < 60) |> pull(ID)
obs <- obs |> filter(!ID %in% drop_ids)

# remove short sections that failed to fit in a previous run
# segment numbers can change if the data change
# so re-check these if the input data are updated
fail_ids <- c("181936_2", "4_3", "179-Shoygu_2", "181936_13")
obs <- obs |> filter(!ID %in% fail_ids)

obs <- obs |>
  dplyr::select(ID, time, x, y) |>
  as.data.frame()

# crawl: impute daily positions within segments
crw_out <- crawlWrap(obs,
                     timeStep = "1 day",
                     Time.name = "time",
                     retryFits = 25,
                     err.model = list(x = ~ 1),
                     coord = c("x", "y"),
                     fixPar = c(log(0.05), NA, NA),    # 50 m GPS error, in km
                     theta = c(2.656606, -0.803870))

# save output so the HMM can be refitted without rerunning CRAWL
saveRDS(crw_out, "data/processed/crw_out_daily.rds")

#####################################################
### HMM to split migratory and resident behaviour ###
#####################################################

# reload data if rerunning
# crw_out <- readRDS("data/processed/crw_out_daily.rds")

# Run HMM on CRAWL regularised segments
hmm_data <- prepData(crw_out)

fit_hmm <- fitHMM(hmm_data,
                  nbStates   = 2,
                  dist       = list(step = "gamma", angle = "vm"),
                  Par0       = list(step  = c(10, 150, 10, 100),
                                    angle = c(0.1, 1)),
                  stateNames = c("resident", "migrate"),
                  retryFits  = 5)

hmm_data$state <- factor(viterbi(fit_hmm), levels = 1:2, labels = c("resident", "migrate"))
hmm_data$bird  <- sub("_\\d+$", "", as.character(hmm_data$ID))

###################################
### Classify migration segments ###
###################################

# combine HMM states with simple displacement rules

# multi year tracks contain multiple migrations, so split them into annual
# cycles starting 1st June, when most birds are resident in the north
hmm_data <- hmm_data |>
  mutate(cycle = year(time - days(151)))

# migration rules are wrapped in a function (R/label_migrations.R):
# summer and winter positions = median northing in Jun-Jul and Dec-Jan of each cycle
# find runs of at least 5 days classified as migratory by the HMM
# spring: keep runs that move the bird at least 400 km north
# autumn: keep runs where the bird is 400 km south of its summer position
#         30 days after onset, so stopovers don't split migrations
# departure = last day within 100 km (northing) of the origin, up to 30 days before the run
# arrival = end of the run in which the bird first comes within 100 km of the destination
mig_data <- hmm_data |> 
  label_migrations(min_run_d    = 5,
                   min_shift_km = 400,
                   window_d     = 30,
                   tol_km       = 100,
                   max_back_d   = 30)

mig_tbl <- hmm_data |> 
  label_migrations(min_run_d    = 5,
                   min_shift_km = 400,
                   window_d     = 30,
                   tol_km       = 100,
                   max_back_d   = 30,
                   out = "migrations")

mig_data |> count(phase)

saveRDS(mig_data, "data/processed/migration_daily.rds")
saveRDS(mig_tbl,  "data/processed/migration_table.rds")


# check plots: one per bird, faceted by annual cycle
# shading = departure to arrival; dashed = run-based onset;
# dotted = destination (winter or summer position); points = HMM state
state_cols   <- c(resident = "#1b9e77", migrate = "#d95f02")
season_fills <- c(autumn = "#d95f02", spring = "#e7298a")

pts <- mig_data |> distinct(bird, time, .keep_all = TRUE)   # one point per day if migrations overlap
birds <- sort(unique(pts$bird))

for (b in birds) {
  e <- mig_tbl |> filter(bird == b)
  
  p <- ggplot() +
    geom_rect(aes(xmin = departure, xmax = arrival, ymin = -Inf, ymax = Inf, fill = season),
              data = e |> filter(!is.na(arrival)), alpha = 0.15) +
    geom_vline(aes(xintercept = onset), data = e, linetype = "dashed", colour = "grey30") +
    geom_hline(aes(yintercept = y_dest), data = e, linetype = "dotted") +
    geom_point(aes(x = time, y = y, colour = state),
               data = pts |> filter(bird == b), size = 0.6) +
    facet_wrap(~ cycle, scales = "free_x", ncol = 2) +
    scale_fill_manual(values = season_fills, drop = FALSE) +
    scale_colour_manual(values = state_cols, drop = FALSE) +
    labs(title = b, x = NULL, y = "Northing (km)", colour = NULL, fill = "Migration") +
    theme_bw()
  print(p)
  readline("Enter for next, Esc to stop: ")
}


####################################################
### Check the selected dates using the shiny app ###
####################################################

# run 06b_validateMigrations.R before the next section
# the app shows each bird with the rule-based dates, and every migration is
# accepted, corrected by clicking the start and end, rejected (not a migration),
# marked incomplete (data gaps, track ends) or added if the rules missed it
# verdicts are saved to outputs/migration_validation.rds

#################################################
### Final migration dates (after visual check) ###
#################################################

# visually assessed dates replace those misidentified by the fixed rules
# rejected migrations are dropped, and migrations added by hand are included
# incomplete migrations stay in the table (complete = FALSE) so their departure
# or arrival dates can still be used, but they aren't labelled in the daily data

val <- readRDS("outputs/migration_validation.rds")

# one row per migration: final start and end, with the rule dates kept for reference
mig_final <- val |>
  filter(!verdict %in% "not_migration") |>
  mutate(start    = coalesce(val_start, departure),       # visual date where set, else rule date
         end      = coalesce(val_end, arrival),
         complete = verdict %in% c("accepted", "corrected", "added") & !is.na(start) & !is.na(end)) |>
  select(bird, cycle, season, migration_id, verdict, complete, start, end,
         onset, departure, arrival, start_observed, note)

mig_final |> count(season, complete)

# label each daily location with its migration (complete migrations only)
mig_data_final <- hmm_data |>
  as_tibble() |>
  left_join(mig_final |>
              filter(complete) |>
              select(bird, start, end, phase = season, migration_id),
            by = join_by(bird, between(time, start, end))) |>
  mutate(phase = coalesce(phase, "non-migratory")) |>
  select(-start, -end)

# no day should fall in two migrations (would mean overlapping hand-set dates)
stopifnot(!anyDuplicated(mig_data_final[c("ID", "time")]))

mig_data_final |> count(phase)

saveRDS(mig_final,      "data/processed/migration_table_final.rds")
saveRDS(mig_data_final, "data/processed/migration_daily_final.rds")

# agreement between rule-based and visually assessed dates
# error = rule date minus visual date (days); positive = rule date too late
# compares two candidate start rules: departure (last day near the origin)
# and onset (start of the first qualifying migrate run)
val |>
  filter(verdict %in% c("accepted", "corrected")) |>
  mutate(err_departure = as.numeric(difftime(departure, val_start, units = "days")),
         err_onset     = as.numeric(difftime(onset,     val_start, units = "days")),
         err_arrival   = as.numeric(difftime(arrival,   val_end,   units = "days"))) |>
  group_by(season) |>
  summarise(n                   = n(),
            n_corrected         = sum(verdict == "corrected"),
            departure_mean_abs  = mean(abs(err_departure), na.rm = TRUE),
            onset_mean_abs      = mean(abs(err_onset),     na.rm = TRUE),
            arrival_mean_abs    = mean(abs(err_arrival),   na.rm = TRUE),
            departure_bias      = median(err_departure,    na.rm = TRUE),
            arrival_bias        = median(err_arrival,      na.rm = TRUE),
            pct_start_within_3d = mean(abs(err_departure) <= 3, na.rm = TRUE) * 100,
            pct_onset_within_3d = mean(abs(err_onset)     <= 3, na.rm = TRUE) * 100,
            pct_end_within_3d   = mean(abs(err_arrival)   <= 3, na.rm = TRUE) * 100,
            n_no_rule_arrival   = sum(is.na(arrival))) |>
  print(width = Inf)


# ends