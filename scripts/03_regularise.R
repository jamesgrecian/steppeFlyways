# ---
# Script:  03_regularise.R
# Purpose: Load processed telemetry, drop short segments, format for aniMotum,
#          fit a CRW state-space model, and save predicted locations.
# ---

# load lbraries
library(tidyverse)
library(aniMotum)

# inputs
input_file           <- "data/processed/steppe_eagles_581388215_processed.rds"
#input_file           <- "data/processed/steppe_eagles_5960106361_processed.rds"

output_file           <- "data/processed/steppe_eagles_581388215_regularised.rds"
#output_file           <- "data/processed/steppe_eagles_5960106361_regularised.rds"

min_segment_days     <- 7

# load data
dat <- readRDS(input_file)

# drop short segments
drop_subtracks <- dat |>
  group_by(subtrack_id) |>
  summarise(duration_days = as.numeric(difftime(max(timestamp), min(timestamp), units = "days")),
            .groups = "drop") |>
  filter(duration_days < min_segment_days) |>
  pull(subtrack_id)
message("Dropping ", length(drop_subtracks), " short segments (< ", min_segment_days, " days)")
dat <- dat |> filter(!subtrack_id %in% drop_subtracks)

# format for aniMotum
df <- dat |>
  mutate(lc = "G") |>
  select(id = subtrack_id, date = timestamp, lc, lon, lat)

# confirm no duplicate or out-of-order timestamps before fitting
n_unordered <- df |>
  group_by(id) |>
  summarise(ordered = all(diff(as.numeric(date)) > 0)) |>
  filter(!ordered) |>
  nrow()
message(n_unordered, " subtracks have duplicate or out-of-order timestamps")

# fit SSM
message("Fitting SSM to ", n_distinct(df$id), " subtracks")
fit <- fit_ssm(df, model = "crw", vmax = 25, time.step = 12, pf = FALSE)

# append deployment id
fit <- fit |> mutate(deployment_id = sub("_\\d+$", "", id))

# identify unique deployments
deployments <- unique(fit$deployment_id)

# plot fitted locations as 1-D timeseries on 1 page
for (i in 1:length(deployments)){
  par(ask = T)
  fit |> filter(deployment_id == deployments[i]) |> plot(what = "p", type = 1, pages = 1) |> print()
}


# plot fitted locations as 1-D timeseries on 1 page
for (i in 1:length(deployments)){
  par(ask = T)
  fit |> filter(deployment_id == deployments[i]) |> plot(what = "p", type = 2, pages = 1) |> print()
}

# not sure fit_ssm is doing quite the right thing...



# what to output from this?
# can't save the model -- it's GBs in size
# need to check fit
# extract and save predicted locations
ploc <- grab(fit, what = "predicted") |>
  mutate(deployment_id = sub("_\\d+$", "", id))

# save output
saveRDS(ploc, output_file)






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
