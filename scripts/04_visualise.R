# ---
# Script:  04_visualise.R
# Purpose: Load regularised predicted locations and produce flyway-scale maps
#          showing points and paths per deployment.
# ---

# load libraries
library(tidyverse)
library(sf)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(patchwork)
source("R/make_map_furniture.R")

# inputs
paths <- list.files("data/regularised", full.names = TRUE, pattern = "regularised")
input_file <- paths[1]

laea_crs   <- "+proj=laea +lat_0=30 +lon_0=50 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

# load and project
ploc <- readRDS(input_file)

xy <- ploc |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_transform(laea_crs) |>
  st_coordinates()

ploc <- ploc |>
  mutate(x = xy[, 1], y = xy[, 2])

# create map furniture
furniture <- make_map_furniture(
  xmin = 20, xmax = 80, ymin = -10, ymax = 55,
  crs  = laea_crs
)

# load basemap
world_shp <- ne_countries(scale = 50, returnclass = "sf") |>
  st_make_valid() |>
  st_crop(furniture$flyway_wgs84) |>
  st_transform(laea_crs) |>
  st_make_valid() |>
  st_crop(furniture$flyway)

# maps
p_points <- ggplot() +
  theme_minimal(base_size = 8) +
  geom_sf(data = world_shp) +
  geom_point(aes(x = x, y = y, colour = deployment_id), data = ploc, alpha = 0.4, size = 0.5, show.legend = FALSE) +
  geom_sf(data = furniture$cookie, fill = "white", colour = NA) +
  geom_sf(data = furniture$flyway, fill = NA) +
  coord_sf(xlim = furniture$xlim, ylim = furniture$ylim, expand = FALSE, crs = laea_crs, clip = "off") +
  theme(axis.text = element_blank(), axis.title = element_blank()) +
  geom_sf_text(data = furniture$parallels, aes(label = label), size = 2.5, colour = "grey40", nudge_x = -250000, hjust = 1) +
  geom_sf_text(data = furniture$meridians, aes(label = label), size = 2.5, colour = "grey40", nudge_y = -250000, vjust = 1)

p_paths <- ggplot() +
  theme_minimal(base_size = 8) +
  geom_sf(data = world_shp) +
  geom_path(aes(x = x, y = y, group = id, colour = deployment_id), data = ploc, linewidth = 0.3, alpha = 0.6, show.legend = FALSE) +
  geom_sf(data = furniture$cookie, fill = "white", colour = NA) +
  geom_sf(data = furniture$flyway, fill = NA) +
  coord_sf(xlim = furniture$xlim, ylim = furniture$ylim, expand = FALSE, crs = laea_crs, clip = "off") +
  theme(axis.text = element_blank(), axis.title = element_blank()) +
  geom_sf_text(data = furniture$parallels, aes(label = label), size = 2.5, colour = "grey40", nudge_x = -250000, hjust = 1) +
  geom_sf_text(data = furniture$meridians, aes(label = label), size = 2.5, colour = "grey40", nudge_y = -250000, vjust = 1)

# stitch together
p <- p_points + p_paths

# --- save --------------------------------------------------------------------

study_id <- tools::file_path_sans_ext(basename(input_file))
study_id <- sub("_regularised$", "", study_id)
out_dir  <- "figures"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = paste0(study_id, "_flyway_maps.jpg"),
  path     = out_dir,
  plot     = p,
  width    = 250,
  height   = 150,
  units    = "mm",
  dpi      = 300
)