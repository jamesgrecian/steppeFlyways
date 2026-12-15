######################################
### Build summary deployment table ###
######################################

# 2026-10-27
# updated 2026-12-10

# Combines all cleaned tracks with their QC summaries, any deployment
# metadata held on Movebank, and end-of-track sensor diagnostics, giving one
# row per track. The output is a template for data holders to check and
# complete their deployment metadata, including the fate of each bird.

# Tracks duplicated across studies are flagged in a duplicate_of column; they
# stay in this table for data holders to check but are excluded from analysis.

# The script also prints the summary numbers used in the methods section.

# load libraries
library(tidyverse)
library(sf)
library(move2)

# parameters
gap_threshold_h <- 72   # intervals longer than this count as a gap
end_window_days <- 7    # window at the end of each track for diagnostics
stationary_km   <- 1    # distance from final fix counted as stationary (GPS)

#########################
### Load cleaned data ###
#########################

# one move2 object per study, output from the cleaning script
fn <- list.files("data/cleaned", pattern = "\\.rds$", full.names = T)

# Movebank studies and those converted from flat files differ in their track
# ID column (deployment_id vs individual_local_identifier) and in which
# columns sit in the event vs track tables. So each file is rebuilt in the
# same minimal form before binding: track, timestamp, geometry, individual, tag
dat_ls <- lapply(fn, \(f) {
  x <- readRDS(f)
  
  # one row per track: the track ID (whatever the column is called in this
  # file) plus the individual and tag names from the track table
  trk <- mt_track_data(x) |>
    st_drop_geometry() |>
    transmute(track      = as.character(.data[[mt_track_id_column(x)]]),
              individual = as.character(individual_local_identifier),
              tag        = as.character(tag_local_identifier))
  
  # one row per fix, using move2 accessors so column names don't matter,
  # with individual and tag names joined on by track
  tibble(track     = as.character(mt_track_id(x)),
         timestamp = mt_time(x),
         geometry  = st_geometry(x)) |>
    st_as_sf() |>
    left_join(trk, by = "track")
})

# study ID from the filename, e.g. steppe_eagles_581388215.rds -> 581388215
names(dat_ls) <- gsub("steppe_eagles_|\\.rds", "", basename(fn))

# stack all studies; list names become the study column
dat <- bind_rows(dat_ls, .id = "study")
rm(dat_ls)

##############################
### Link studies to owners ###
##############################

# lookup from study ID to data holder; row order sets the factor order used
# in tables and plots. The two WSCC files share an owner but stay separate
# studies, so each bird can still be traced back to its file
studies <- tribble(
  ~study,           ~owner,
  "581388215",      "Efrat & Sapir",
  "5960106361",     "ACBK",
  "8356675834",     "Katzner, McGrady, Miller & Buij",
  "635402976",      "McGrady Oman",
  "1002303073",     "WSCC Mongolia",
  "rscn_E009",      "RSCN Jordan",
  "1050563018",     "McGrady Kuwait",
  "Batmunkh",       "WSCC Mongolia",
  "Meyburg_171328", "Meyburg",
  "DAD",            "DAD Turkey",
  "6414710366",     "Buij Kenya",
  "Karyakin",       "RRRCN"
)

# unique() needed as WSCC Mongolia appears twice
dat <- dat |>
  left_join(studies, by = "study") |>
  mutate(owner = factor(owner, levels = unique(studies$owner)))

# stop if any study is missing from the owner lookup
stopifnot(!any(is.na(dat$owner)))

#########################
### Trip calculations ###
#########################

# one row per track. individual and tag are in group_by() only to carry them
# through to the output; each track has one of each
summary_table <- dat |>
  arrange(study, track, timestamp) |>
  group_by(owner, study, track, individual, tag) |>
  mutate(
    # time since previous fix (NA for the first fix of each track)
    interval_h = as.numeric(difftime(timestamp, lag(timestamp), units = "hours")),
    # great-circle distance of each fix from the track's first fix
    disp_km    = as.numeric(st_distance(geometry, geometry[1])) / 1000,
    # great-circle distance from the previous fix (NA for the first fix)
    step_km    = c(NA, as.numeric(st_distance(geometry[-n()], geometry[-1], by_element = TRUE)) / 1000)
  ) |>
  st_drop_geometry() |>
  summarise(
    # dates only, as collaborators don't need time of day
    start_date      = as.Date(min(timestamp)),
    end_date        = as.Date(max(timestamp)),
    duration_days   = as.numeric(difftime(max(timestamp), min(timestamp), units = "days")),
    n_fixes_clean   = n(),
    median_fix_h    = median(interval_h, na.rm = TRUE),
    max_net_disp_km = max(disp_km),
    n_gaps          = sum(interval_h > gap_threshold_h, na.rm = TRUE),
    # tracks are split at each gap, so segments = gaps + 1
    n_segments      = n_gaps + 1L,
    # distance travelled within segments; steps spanning a gap are not counted
    total_dist_km   = sum(step_km[which(interval_h <= gap_threshold_h)]),
    # if/else avoids NaN for tracks with no gaps
    mean_gap_h      = if (any(interval_h > gap_threshold_h, na.rm = TRUE))
      mean(interval_h[interval_h > gap_threshold_h], na.rm = TRUE) else NA_real_,
    # if/else avoids -Inf for single-fix tracks
    max_gap_h       = if (n() > 1) max(interval_h, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  )

#####################
### Join QC table ###
#####################

# combined QC log from the cleaning script, one row per track. study and
# track read as character so long Movebank IDs match summary_table
qc_all <- read.csv("outputs/qc_all_summary.csv",
                   colClasses = c(study = "character", track = "character"))

# RSCN's track ID is reset to the ring number after QC in the cleaning script,
# so the QC log still holds the original ID
qc_all <- qc_all |>
  mutate(track = if_else(study == "rscn_E009" & track == "1", "E009", track))

# full_join keeps tracks missing from either side so they can be caught below
collab_table <- summary_table |>
  full_join(qc_all |> select(study, track, n_fixes_raw = n_fixes, n_flagged = dropped, pct_flagged = pct),
            by = c("study", "track"))

# stop if any track is in one table but not the other
stopifnot(nrow(collab_table |> filter(is.na(n_fixes_raw) | is.na(n_fixes_clean))) == 0)

################################
### Add deployment metadata ###
################################

# Movebank deployment attributes for collaborators to check and complete.
# Using Movebank's own names so filled-in values map back onto Movebank
meta_cols <- c("sex", "animal_life_stage", "animal_mass",
               "deploy_on_timestamp", "deploy_off_timestamp", "deployment_end_type",
               "attachment_type", "manufacturer_name", "model",
               "individual_comments", "deployment_comments")

# pull whichever of these each study's track table holds. Flat-file studies
# will have few or none. All character as types differ between studies.
# Geometry columns (capture/deploy locations) are dropped here
meta_ls <- lapply(fn, \(f) {
  x <- readRDS(f)
  mt_track_data(x) |>
    st_drop_geometry() |>
    mutate(track = as.character(.data[[mt_track_id_column(x)]])) |>
    select(track, any_of(meta_cols)) |>
    mutate(across(everything(), as.character))
})
names(meta_ls) <- gsub("steppe_eagles_|\\.rds", "", basename(fn))
meta <- bind_rows(meta_ls, .id = "study")

# add empty columns for any field no study has, so the template always
# includes every field in meta_cols
meta[setdiff(meta_cols, names(meta))] <- NA_character_

# attach metadata to the summary; left_join as metadata is only needed
# for tracks in the cleaned data
collab_table <- collab_table |>
  left_join(meta, by = c("study", "track"))

################################
### End-of-track diagnostics ###
################################

# Evidence to help distinguish death, battery failure and tag failure.
# Tag makes name the same sensor differently, so candidate names are mapped
# to one common name; the first match in each file is used
sensor_map <- list(
  voltage     = c("tag_voltage", "eobs_battery_voltage", "battery_voltage"),
  charge      = c("battery_charge_percent"),
  temperature = c("external_temperature", "eobs_temperature", "temperature")
)

# combine candidate columns row by row, taking the first non-missing value;
# handles studies with mixed tag makes
pick <- \(df, cols) {
  cols <- intersect(cols, names(df))
  if (length(cols) == 0) return(NA_real_)
  do.call(coalesce, lapply(cols, \(cl) as.numeric(df[[cl]])))
}

end_ls <- lapply(fn, \(f) {
  x <- readRDS(f)
  
  # plain copy of the event columns for sensor lookup; CSV-style names
  # (tag-voltage, gps:hdop) converted to API-style snake_case
  s <- as.data.frame(st_drop_geometry(x))
  names(s) <- gsub("[-:]", "_", names(s))
  
  # one row per fix; sensors a file lacks become NA
  tibble(track       = as.character(mt_track_id(x)),
         timestamp   = mt_time(x),
         geometry    = st_geometry(x),
         voltage     = pick(s, sensor_map$voltage),
         charge      = pick(s, sensor_map$charge),
         temperature = pick(s, sensor_map$temperature)) |>
    st_as_sf() |>
    arrange(track, timestamp) |>
    group_by(track) |>
    mutate(
      # days before the last fix, and distance from the last fix
      days_to_end  = as.numeric(difftime(max(timestamp), timestamp, units = "days")),
      dist_last_km = as.numeric(st_distance(geometry, geometry[n()])) / 1000
    ) |>
    st_drop_geometry() |>
    summarise(
      # days the bird stayed within stationary_km of its final position
      stationary_days = if (any(dist_last_km > stationary_km))
        min(days_to_end[dist_last_km > stationary_km]) else max(days_to_end),
      # fix rate at the end vs over the whole track
      fixes_per_day_end = sum(days_to_end <= end_window_days) / end_window_days,
      fixes_per_day_all = n() / max(max(days_to_end), 1),
      # sensor values in the final window and in the same-length window a month earlier
      voltage_end   = median(voltage[days_to_end <= end_window_days], na.rm = TRUE),
      voltage_prior = median(voltage[days_to_end > 30 & days_to_end <= 30 + end_window_days], na.rm = TRUE),
      charge_end    = median(charge[days_to_end <= end_window_days], na.rm = TRUE),
      charge_prior  = median(charge[days_to_end > 30 & days_to_end <= 30 + end_window_days], na.rm = TRUE),
      # variability of tag temperature at the end; check against plots
      temp_sd_end   = sd(temperature[days_to_end <= end_window_days], na.rm = TRUE),
      .groups = "drop"
    )
})
names(end_ls) <- gsub("steppe_eagles_|\\.rds", "", basename(fn))
end_track <- bind_rows(end_ls, .id = "study")

collab_table <- collab_table |>
  left_join(end_track, by = c("study", "track"))

#############################
### Flag duplicated birds ###
#############################

# 2026-12-10
# All 15 ACBK birds (5960106361) are also in the RRRCN (Karyakin) data, which
# covers the same fixes and runs longer for eight birds. Overlap confirmed by
# matching hourly fixes between every ACBK and RRRCN bird (median 0 km apart).
# Three names are transliterated differently: Aina/136-Ayna, Kuiryk/320-Kuyryk,
# Zyutka/353-Ziutka. RRRCN's 321-Nabi checked free of the Ziba fixes that
# affected the Movebank copy. ACBK rows stay here for data holders to check;
# analysis scripts use the RRRCN copies.
duplicates <- tribble(
  ~individual, ~duplicate_of,
  "Aina",      "136-Ayna",
  "Sarygul",   "137-Sarygul",
  "Ziba",      "319-Ziba",
  "Kuiryk",    "320-Kuyryk",
  "Nabi",      "321-Nabi",
  "Zaki",      "322-Zaki",
  "Batyr",     "350-Batyr",
  "Shubar",    "351-Shubar",
  "Zyutka",    "353-Ziutka",
  "Iya",       "354-Iya",
  "Klyuvik",   "356-Klyuvik",
  "Altyn",     "357-Altyn",
  "Konyr",     "358-Konyr",
  "Ruh",       "360-Ruh",
  "Kie",       "361-Kie"
) |>
  mutate(study = "5960106361")

# join on study as well as individual so only the ACBK rows are flagged
collab_table <- collab_table |>
  left_join(duplicates, by = c("study", "individual"))

# stop if any duplicate failed to match a track; counts birds rather than
# rows so a bird split across deployments does not trip the check
stopifnot(n_distinct(collab_table$individual[!is.na(collab_table$duplicate_of)]) == nrow(duplicates))

########################
### Methods summary ###
########################

# drop animals that moved less than 50 km from their first location (n = 6)
# all of which were tracked for less than 60 d, leaving 110 individuals.
drop_id <- collab_table |> filter(is.na(duplicate_of), max_net_disp_km < 50) |> pull(individual)
drop_id

# headline numbers for the methods
# exclude tracks duplicated in another study
# also exclude the dropped animals
methods_tbl <- collab_table |>
  filter(is.na(duplicate_of),
         max_net_disp_km >= 50)

# summarise
methods_tbl |>
  summarise(n_studies     = n_distinct(study),
            n_owners      = n_distinct(owner),
            n_individuals = n_distinct(paste(study, individual)),
            n_tracks      = n(),
            first_year    = year(min(start_date)),
            last_year     = year(max(end_date)),
            n_fixes_clean = sum(n_fixes_clean),
            n_fixes_raw   = sum(n_fixes_raw))

# the same by data holder, for a supplementary table or a sanity check
methods_tbl |>
  group_by(owner) |>
  summarise(n_individuals = n_distinct(paste(study, individual)),
            n_tracks      = n(),
            first_year    = year(min(start_date)),
            last_year     = year(max(end_date)),
            n_fixes_clean = sum(n_fixes_clean),
            .groups = "drop")

# one row per individual (study + individual, as names can repeat across studies)
ind_tbl <- methods_tbl |>
  group_by(owner, study, individual) |>
  summarise(n_fixes      = sum(n_fixes_clean),
            start        = min(start_date),
            end          = max(end_date),
            duration_d   = as.numeric(end - start),
            interval_h   = median(median_fix_h, na.rm = TRUE),
            .groups = "drop")

ind_tbl |>
  summarise(n_individuals    = n(),
            total_fixes      = sum(n_fixes),
            med_fixes        = median(n_fixes),
            min_fixes        = min(n_fixes),
            max_fixes        = max(n_fixes),
            med_duration_d   = median(duration_d),
            min_duration_d   = min(duration_d),
            max_duration_d   = max(duration_d),
            med_interval_min = median(interval_h, na.rm = TRUE) * 60,
            q25_interval_min = quantile(interval_h, 0.25, na.rm = TRUE) * 60,
            q75_interval_min = quantile(interval_h, 0.75, na.rm = TRUE) * 60)

##############
### Output ###
##############

# identifiers first, then fields to complete, then summary stats,
# QC and end-of-track diagnostics as context
collab_table <- collab_table |>
  relocate(owner, study, track, individual, tag, duplicate_of, all_of(meta_cols)) |>
  arrange(owner, individual)

# na = "" writes blank cells rather than "NA" so the template is easy to fill in
write.csv(collab_table, "outputs/collaborator_summary_table.csv", row.names = FALSE, na = "")

# ends


# tracks that ended with a long stationary period: possible death or tag loss
collab_table |>
  filter(is.na(duplicate_of), stationary_days > 30) |>
  select(owner, individual, end_date, stationary_days,
         fixes_per_day_end, fixes_per_day_all, voltage_end, voltage_prior, temp_sd_end) |>
  arrange(desc(stationary_days))




