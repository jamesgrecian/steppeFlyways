# ---
# Script:  02_process.R
# Purpose: Load a cached Movebank study, check deployment windows, flatten
#          move2 structure, remove duplicates, drop short tracks, and label
#          segments separated by gaps exceeding a threshold.
#          Output is a flat tibble ready for gap diagnostics and regularisation.
# ---

# load libaries and functions
library(tidyverse)
library(move2)
library(sf)
source("R/check_deployment_window.R")
source("R/processTrack.R")

# identify input data
input_paths <- list.files("data/raw/tracking", full.names = T)
# create output paths
output_paths <- sub("data/raw/tracking", "data/processed", input_paths)
output_paths <- sub("\\.rds$", "_processed.rds", output_paths)

df <- readRDS(input_paths[1])
df_clean <- processTrack(df)
saveRDS(df_clean, output_paths[1])

df <- readRDS(input_paths[2])
df_clean <- processTrack(df)
saveRDS(df_clean, output_paths[2])

df <- readRDS(input_paths[3])
df_clean <- processTrack(df)
saveRDS(df_clean, output_paths[3])

df <- readRDS(input_paths[4])
df_clean <- processTrack(df)
saveRDS(df_clean, output_paths[4])

# ends
