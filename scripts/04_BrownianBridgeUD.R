#############################################################
### Use DBBMM to estimate population UD for Steppe eagles ###
#############################################################

# Calculate the population UD for the tracked steppe eagles across the annual
# cycle using a dynamic Brownian Bridge movement model following
# Kranstauber et al. 2012 Journal of Animal Ecology
# https://doi.org/10.1111/j.1365-2656.2012.01955.x

# 2026-10-2
# 2026-12-11 - update workflow

# Steppe eagle telemetry data may be high resolution GPS but there are often
# gaps in the transmissions. The tags are solar powered and so vary fix interval
# depending on available power
# manually drop animals that fail visual inspection of the QC plots

# libraries
library(tidyverse)
library(sf)
library(mapr)
require(rnaturalearth)
library(move2)
library(move2utils)
library(terra)
library(tidyterra)
source("R/make_map_furniture.R")
source("R/discrete_gradient.R")

# define a projection
laea_crs <- "+proj=laea +lat_0=30 +lon_0=70 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

#################
### Load data ###
#################

# load all data and subset to 4 hr intervals
# exclude ACBK individuals that are duplicated in RRRCN dataset

# find data sets
files <- list.files("data/cleaned", pattern = "\\.rds$", full.names = T)
files <- files[!grepl("5960106361", files)] # drop ACBK duplicates

# movebank studies don't have to have the exact same columns
# this means combining multiple datasets will fail
# pull only columns needed for dBBMM
dat <- lapply(files, \(f) readRDS(f) |>
                mt_filter_per_interval(unit = "4 hours", criterion = "first") |>
                select(timestamp, individual_local_identifier) |>
                select_track_data(individual_local_identifier)) |>
  mt_stack(.track_combine = "check_unique")

##################
### Exclusions ###
##################

# drop animals that moved less than 50 km from their first location
drop_id <- c("Todd 2017 Ad F", "29", "37", "292-2-Rahit", "354-Iya", "358-Konyr")
dat <- dat |> filter_track_data(!individual_local_identifier %in% drop_id)

# manual edits
# RRRCN tracks reviewed against the QC plots (2026-12-11):
#    352-Nayzagai: 3 days at the nest then 2 days 13 months later, dropped
#    225-Shira: no useful data after January 2021, removed
dat <- dat |> filter_track_data(individual_local_identifier != "352-Nayzagai")
dat <- dat[!(mt_track_id(dat) == "225-Shira" & mt_time(dat) >= as.POSIXct("2021-02-01", tz = "UTC")), ]

#############
### dBBMM ###
#############

# reproject to the equal-area projection
dat_prj <- dat |> st_transform(laea_crs)

# have a look at the lag between fixes - there are some very big lags
lags <- as.numeric(mt_time_lags(dat, units = "min"))
summary(lags)
# Min.   1st Qu.   Median   Mean     3rd Qu.   Max.       NA's 
# 1.27   231.77    240.00   369.71   249.45    629360.00. 110 

# The guidance from Anne Scharf is to exclude segments of the track that contain
# large gaps - how large is a judgement call
# There are some very big lags...
# https://move2universe.github.io/move2utils/articles/UD_dbbmm_ud.html#handling-gaps-and-the-time-step-pitfall

gap_threshold_h <- 72

# use mapr to pull in a land shapefile
land <- mapr(dat_prj, buff = 500000)

bb <- dat_prj |> 
  st_buffer(dist = 500000) |> 
  st_bbox()

template <- rast(xmin = bb[["xmin"]],
                 xmax = bb[["xmax"]],
                 ymin = bb[["ymin"]],
                 ymax = bb[["ymax"]],
                 resolution = 10000,
                 crs = laea_crs)

# estimate motion variance along each track; 25 m GPS location error,
# moving window of 31 locations with a margin of 11
var <- mt_dbbmm_variance(dat_prj, location_error = 25, window_size = 31, margin = 11)

# switch off bridges across gaps longer than the threshold
# lag is the time to the next fix, so this masks the segment that crosses each gap
# lags per track, named by track id to match the list
lag_h <- as.numeric(mt_time_lags(dat_prj, units = "hours"))
lag_ls <- split(lag_h, mt_track_id(dat_prj))
for (id in names(var)) {
  var[[id]]$interest[which(lag_ls[[id]] > gap_threshold_h)] <- FALSE
}

# then run the dBBMM UD
ud <- mt_dbbmm_ud(var, raster = template)

#####################
### Population UD ###
#####################

# unweighted mean, as a quick check
# NA outside a track's area counts as zero, so sum then divide rather than mean
ud_pop  <- terra::app(ud, sum, na.rm = TRUE) / terra::nlyr(ud)
vol_pop <- ud_volume(ud_pop)
vol_pop_plot <- ifel(vol_pop <= 0.95, vol_pop, NA)
iso_95 <- terra::as.contour(vol_pop, levels = .95) |> sf::st_as_sf()

# Test plot
p1 <- ggplot() +
  theme_bw() +
  geom_sf(data = land) +
  geom_spatraster(data = vol_pop_plot) +
  scale_fill_discrete_gradient(name = "Cumulative\nvolume",
                               colours = rev(viridisLite::viridis(10)),
                               bins = 10,
                               limits = c(0, 1),
                               breaks = seq(0, 1, by = 0.2),
                               na.value = NA)
print(p1)

# Instead weight each animal by time tracked...
# tracked time per animal, counting only segments used in the UD
dur_h <- sapply(names(var), \(id) {
  sum(lag_ls[[id]][var[[id]]$interest], na.rm = TRUE)
})
# weight by duration, capped at one annual cycle
w <- pmin(dur_h / 24, 365)
# cells an animal never visited count as zero, not missing
ud <- subst(ud, NA, 0)
ud_pop <- weighted.mean(ud, w = w[names(ud)])
vol_pop <- ud_volume(ud_pop)
vol_pop_plot <- ifel(vol_pop <= 0.95, vol_pop, NA)
iso_95 <- terra::as.contour(vol_pop, levels = .95) |> sf::st_as_sf()

#########################
### Make a pretty map ###
#########################

# try shaded relief basemap (bathymetry, land and multi-directional hillshade)
# with the population UD on top

require(ggnewscale)
require(elevatr)

# map extent and style
map_xmin <- 10      # WGS84 degrees
map_xmax <- 125
map_ymin <- -15
map_ymax <- 60

elev_z    <- 5      # elevatr zoom, drop to 4 if tiles fail
z_exag    <- 4      # vertical exaggeration for hillshade only
sun_angle <- 40
sun_dirs  <- c(225, 270, 315, 360)
dem_file  <- "data/dem_flyway.rds"

sea_base        <- "#dfe9f2"
land_fill       <- "#ececea"
border_col      <- "#b4b4b4"
shadow_col      <- "#3a3a3a"
shadow_alpha    <- 0.55
highlight_alpha <- 0.6
sea_cols        <- c("#b7cde0", "#cddcea", "#dfe9f2", "#eef3f8")
sea_vals        <- c(-5000, -1000, -50, 0)

# map furniture in the analysis projection, so the UD needs no reprojection
mf <- make_map_furniture(xmin = map_xmin, xmax = map_xmax, ymin = map_ymin, ymax = map_ymax,
                         crs = laea_crs, buffer = 500000, lat_by = 10, lon_by = 20)

frame_box <- st_bbox(c(xmin = mf$xlim[[1]], xmax = mf$xlim[[2]],
                       ymin = mf$ylim[[1]], ymax = mf$ylim[[2]]), crs = laea_crs) |>
  st_as_sfc()

# lon/lat box covering the whole frame, so nothing is missing behind the cookie
bbox_ll <- frame_box |>
  st_segmentize(50000) |>
  st_transform(4326) |>
  st_bbox()
bbox_ll <- bbox_ll + c(-2, -2, 2, 2)

template_map <- rast(ext(c(mf$xlim, mf$ylim)), res = 10000, crs = laea_crs)

# DEM with bathymetry; delete dem_file if the extent changes so it downloads again
if (!file.exists(dem_file)) {
  dem_ll <- get_elev_raster(st_sf(geometry = st_as_sfc(bbox_ll)), z = elev_z, clip = "bbox") |> rast()
  saveRDS(wrap(dem_ll), dem_file)
}

dem <- readRDS(dem_file) |> unwrap() |> project(template_map)
names(dem) <- "elev"

# land and borders clipped to the flyway (not the full frame)
sf_use_s2(FALSE)
land_sf <- ne_countries(scale = 50) |>
  st_make_valid() |>
  st_crop(bbox_ll) |>
  st_transform(laea_crs) |>
  st_intersection(mf$flyway)

flyway_v <- vect(mf$flyway)
land_v   <- vect(land_sf)

# sea and hillshade only inside the flyway
dem_sea <- mask(dem, land_v, inverse = TRUE) |> mask(flyway_v)

# hillshade (smoothed, exaggerated, multi-directional, land only)
dem_exag <- focal(dem, w = 3, fun = "mean", na.rm = TRUE) * z_exag
slope    <- terrain(dem_exag, "slope", unit = "radians")
aspect   <- terrain(dem_exag, "aspect", unit = "radians")

hill <- lapply(sun_dirs, \(d) shade(slope, aspect, angle = sun_angle, direction = d)) |>
  rast() |>
  mean() |>
  mask(land_v) |>
  mask(flyway_v)
names(hill) <- "hill"

hill_flat  <- sin(sun_angle * pi / 180)   # flat ground, mapped to transparent
hill_range <- global(hill, "range", na.rm = TRUE) |> unlist()

# label positions placed along the graticule, so they follow its curvature
lab_offset_deg <- 2   # how far outside the flyway box, in degrees

lat_labs <- st_as_sf(data.frame(lon   = map_xmin - lab_offset_deg,
                                lat   = mf$parallels$lat,
                                label = mf$parallels$label),
                     coords = c("lon", "lat"), crs = 4326) |>
  st_transform(laea_crs)

lon_labs <- st_as_sf(data.frame(lon   = mf$meridians$lon,
                                lat   = map_ymin - lab_offset_deg,
                                label = mf$meridians$label),
                     coords = c("lon", "lat"), crs = 4326) |>
  st_transform(laea_crs)

# plot
p2 <- ggplot() +
  theme_minimal(base_size = 8) +
  geom_sf(data = mf$flyway, fill = sea_base, colour = NA) +
  geom_spatraster(data = dem_sea, maxcell = Inf, show.legend = FALSE) +
  scale_fill_gradientn(colours = sea_cols, values = scales::rescale(sea_vals),
                       limits = range(sea_vals), oob = scales::squish, na.value = NA) +
  geom_sf(data = land_sf, fill = land_fill, colour = NA) +
  new_scale_fill() +
  geom_spatraster(data = hill, maxcell = Inf, show.legend = FALSE) +
  scale_fill_gradientn(colours = c(alpha(shadow_col, shadow_alpha), alpha(shadow_col, 0),
                                   alpha("white", highlight_alpha)),
                       values = scales::rescale(c(hill_range[1], hill_flat, hill_range[2])),
                       na.value = NA) +
  geom_sf(data = land_sf, fill = NA, colour = border_col, linewidth = 0.15) +
  new_scale_fill() +
  geom_spatraster(data = vol_pop_plot, maxcell = Inf) +
  scale_fill_discrete_gradient(name = "Cumulative volume",
                               colours = rev(viridisLite::viridis(10)),
                               bins = 10,
                               limits = c(0, 1),
                               breaks = seq(0, 1, by = 0.2),
                               na.value = NA,
                               guide = guide_colourbar(direction = "horizontal")) +
#  geom_sf(data = iso_95, fill = NA, linewidth = 0.25) +
  geom_sf(data = mf$cookie, fill = "white", colour = NA) +
  geom_sf(data = mf$flyway, fill = NA, colour = "grey40", linewidth = 0.3) +
  scale_x_continuous(breaks = mf$meridians$lon) +
  scale_y_continuous(breaks = mf$parallels$lat) +
  geom_sf_text(data = lat_labs, aes(label = label), size = 2.5, colour = "grey40", hjust = 1) +
  geom_sf_text(data = lon_labs, aes(label = label), size = 2.5, colour = "grey40", vjust = 1) +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        panel.ontop = TRUE,
        panel.background = element_blank(),
        panel.grid = element_line(colour = alpha("white", 0.6), linewidth = 0.2),
        legend.position = "bottom",
        legend.title.position = "top",
        legend.key.width = unit(1, "null"),
        legend.key.height = unit(4, "mm")) +
  coord_sf(xlim = mf$xlim, ylim = mf$ylim, crs = laea_crs, expand = FALSE, clip = "off")   # keep last

fig_width  <- 185   # mm, journal full-page width
fig_height <- fig_width * diff(mf$ylim) / diff(mf$xlim)
ggsave("figures/population_ud.png", p2, width = fig_width, height = fig_height,
       units = "mm", dpi = 300, device = ragg::agg_png)

# ends
