###################################
### Think about data processing ###
###################################

# load libraries
library(tidyverse)
library(move2)
library(sf)
require(terra)
require(tidyterra)
require(rnaturalearth)
require(patchwork)

source("R/make_map_furniture.R")
source("R/check_deployment_window.r")

# display CRS
laea_crs <- "+proj=laea +lat_0=30 +lon_0=50 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

# import a dataset
dat_1 <- readRDS("data/raw/tracking/steppe_eagles_581388215.rds")
dat_2 <- readRDS("data/raw/tracking/steppe_eagles_5960106361.rds")

# check that the start and end are correct
check_deployment_window(dat_1)
check_deployment_window(dat_2)

# go through each track and provide some summary info
# duration
# number of fixes
# data gaps?


### could passthe filter from animotum then plot the lon lats to check, coloured by t/f?

gap_threshold <- 48  # hours

deployment_summary <- tibble::tibble(
  deployment_id = mt_track_id(dat_1),
  time          = mt_time(dat_1),
  interval      = as.numeric(units::set_units(mt_time_lags(dat_1), "hours"))
) |>
  group_by(deployment_id) |>
  summarise(
    track_start       = min(time),
    track_end         = max(time),
    duration_days     = as.numeric(difftime(track_end, track_start, units = "days")),
    n_fixes           = n(),
    median_interval_h = median(interval, na.rm = TRUE),
    max_gap_h         = max(interval, na.rm = TRUE),
    n_gaps            = sum(interval > gap_threshold, na.rm = TRUE)
  )

deployment_summary |> arrange(n_gaps) |> print(n = Inf)




581501416



tibble::tibble(
  deployment_id = mt_track_id(dat_1),
  time          = mt_time(dat_1),
  interval      = as.numeric(units::set_units(mt_time_lags(dat_1), "hours"))
) |> 
  filter(deployment_id == "581501324") |>
  filter(interval > 1000)

dat_1 |>
  as_tibble() |>
  filter(deployment_id == "581501324") |>
  filter(between(timestamp,
                 as.POSIXct("2023-11-01", tz = "UTC"),
                 as.POSIXct("2024-01-15", tz = "UTC"))) |>
  print(n = Inf)

ggplot() + 
  geom_point(aes(x = lon, y = lat), data = dat_1 |> filter(deployment_id == "581501324")) +
  facet_wrap(~ format(timestamp, "%Y-%m"), scales = "free")

deployment_summary |> print(n = Inf)




p1 <- ggplot() + 
  geom_point(aes(x = timestamp, y = lat),
             data = dat_1 |> 
               filter(deployment_id == "581501324") |>
               filter(year(timestamp) > "2021")) +
  annotate("segment",
           x = as.POSIXct("2022-11-01", tz = "UTC"),
           xend = as.POSIXct("2022-12-15", tz = "UTC"),
           y = -Inf, yend = -Inf,
           linewidth = 4, colour = "red") +
  annotate("segment",
           x = as.POSIXct("2023-11-01", tz = "UTC"),
           xend = as.POSIXct("2024-01-15", tz = "UTC"),
           y = -Inf, yend = -Inf,
           linewidth = 4, colour = "red")

p2 <- ggplot() + 
  geom_point(aes(x = timestamp, y = lon),
             data = dat_1 |> 
               filter(deployment_id == "581501324") |>
               filter(year(timestamp) > "2021")) +
  annotate("segment",
           x = as.POSIXct("2022-11-01", tz = "UTC"),
           xend = as.POSIXct("2022-12-15", tz = "UTC"),
           y = -Inf, yend = -Inf,
           linewidth = 4, colour = "red") +
  annotate("segment",
           x = as.POSIXct("2023-11-01", tz = "UTC"),
           xend = as.POSIXct("2024-01-15", tz = "UTC"),
           y = -Inf, yend = -Inf,
           linewidth = 4, colour = "red")

p <- p1 / p2

ggsave(filename = "illustrate data gaps.jpg",
       path = "figures/",
       plot = p,
       width = 250,
       height = 150,
       units = "mm",
       dpi = 300)


# some animals have data gaps lasting 2 months...?
# no wonder the movement model was struggling...
# maybe email Ron and ask what the data gaps are about...

# also remember you're interested in migratory corridors
# so completely legitimate to trim the data to non-breeding season

# remember the idea is to have a data summary markdown for the next meeting...




# what is the time interval?
dat_1 |>
  arrange(deployment_id, timestamp) |>
  group_by(deployment_id) |>
  mutate(interval = as.numeric(difftime(lead(timestamp), timestamp, units = "hours")))




dat_1



# coords in lon/lat and projected xy
ll <- dat_1 |> st_coordinates()
xy <- dat_1 |> st_transform(laea_crs) |> st_coordinates()

dat_1 <- dat_1 |>
  sf::st_drop_geometry() |>
  as_tibble() |>
  mutate(lon = ll[, "X"],
         lat = ll[, "Y"],
         x   = xy[, "X"],
         y   = xy[, "Y"])

# coords in lon/lat and projected xy
ll <- dat_2 |> st_coordinates()
xy <- dat_2 |> st_transform(laea_crs) |> st_coordinates()

dat_2 <- dat_2 |>
  sf::st_drop_geometry() |>
  as_tibble() |>
  mutate(lon = ll[, "X"],
         lat = ll[, "Y"],
         x   = xy[, "X"],
         y   = xy[, "Y"])


dat_proj <- dat_1 |> st_transform(laea_crs)
coords   <- st_coordinates(dat_proj)
dat_proj <- dat_proj |>
  mutate(x = coords[, "X"],
         y = coords[, "Y"])
dat_1 <- dat_proj |> as_tibble()

dat_proj <- dat_2 |> st_transform(laea_crs)
coords   <- st_coordinates(dat_proj)
dat_proj <- dat_proj |>
  mutate(x = coords[, "X"],
         y = coords[, "Y"])
dat_2 <- dat_proj |> as_tibble()

# create map furniture
furniture <- make_map_furniture(xmin = 10,
                                xmax = 80,
                                ymin = 0,
                                ymax = 60,
                                crs = laea_crs)

# country outlines
world_shp <- ne_countries(scale = 50, returnclass = "sf") |>
  st_make_valid() |>
  st_crop(furniture$flyway_wgs84) |>
  st_transform(laea_crs) |>
  st_make_valid() |>
  st_crop(furniture$flyway)

p1 <- ggplot() +
  labs(title = "Efrat & Sapir") +
  theme_minimal(base_size = 8) +
  geom_sf(aes(), data = world_shp) +
  geom_point(aes(x, y), data = dat_1, alpha = .01) +
  geom_sf(data = furniture$cookie, fill = "white", colour = NA) +
  geom_sf(data = furniture$flyway, fill = NA) +
  coord_sf(xlim = furniture$xlim, ylim = furniture$ylim, expand = FALSE, crs = laea_crs, clip = "off") +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5)) +
  geom_sf_text(data = furniture$parallels, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_x = -250000, hjust = 1) +
  geom_sf_text(data = furniture$meridians, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_y = -250000, vjust = 1)

p2 <- ggplot() +
  labs(title = "ACBK") +
  theme_minimal(base_size = 8) +
  geom_sf(aes(), data = world_shp) +
  geom_point(aes(x, y), data = dat_2, alpha = .1) +
  geom_sf(data = furniture$cookie, fill = "white", colour = NA) +
  geom_sf(data = furniture$flyway, fill = NA) +
  coord_sf(xlim = furniture$xlim, ylim = furniture$ylim, expand = FALSE, crs = laea_crs, clip = "off") +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5)) +
  geom_sf_text(data = furniture$parallels, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_x = -250000, hjust = 1) +
  geom_sf_text(data = furniture$meridians, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_y = -250000, vjust = 1)


p3 <- ggplot() + 
  labs(title = "Efrat & Sapir") +
  theme_minimal(base_size = 8) +
  geom_sf(aes(), data = world_shp) +
  geom_hex(aes(x, y), binwidth = c(100000, 100000), data = dat_1) +
  scale_fill_viridis_c(trans = "log10") +
  geom_sf(data = furniture$cookie, fill = "white", colour = NA) +
  geom_sf(data = furniture$flyway, fill = NA) +
  coord_sf(xlim = furniture$xlim, ylim = furniture$ylim, expand = FALSE, crs = laea_crs, clip = "off") +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5)) +
  geom_sf_text(data = furniture$parallels, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_x = -250000, hjust = 1) +
  geom_sf_text(data = furniture$meridians, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_y = -250000, vjust = 1) +
  theme(legend.position = "bottom") +
  guides(fill = guide_colourbar(barwidth = 15, barheight = 0.5,
                                title.position = "top"))

p4 <- ggplot() +
  labs(title = "ACBK") +
  theme_minimal(base_size = 8) +
  geom_sf(aes(), data = world_shp) +
  geom_hex(aes(x, y), binwidth = c(100000, 100000), data = dat_2) +
  scale_fill_viridis_c(trans = "log10") +
  geom_sf(data = furniture$cookie, fill = "white", colour = NA) +
  geom_sf(data = furniture$flyway, fill = NA) +
  coord_sf(xlim = furniture$xlim, ylim = furniture$ylim, expand = FALSE, crs = laea_crs, clip = "off") +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5)) +
  geom_sf_text(data = furniture$parallels, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_x = -250000, hjust = 1) +
  geom_sf_text(data = furniture$meridians, aes(label = label),
               size = 2.5, colour = "grey40",
               nudge_y = -250000, vjust = 1) +
  theme(legend.position = "bottom") +
  guides(fill = guide_colourbar(barwidth = 15, barheight = 0.5,
                                title.position = "top"))



p <- (p1 + p2) / (p3 + p4)

ggsave(filename = "GPS data maps.jpg",
       path = "figures/",
       plot = p,
       width = 180,
       height = 180,
       units = "mm",
       dpi = 300)



####
####


dat_1 <- dat_1 |> mutate(owner = "Efrat")
dat_2 <- dat_2 |> mutate(owner = "ACBK")
dat <- dat_1 |> rbind(dat_2)

# what is the time interval?
dat <- dat |>
  arrange(deployment_id, timestamp) |>
  group_by(deployment_id) |>
  mutate(interval = as.numeric(difftime(lead(timestamp), timestamp, units = "hours")))

dat |>
  summarise(mean(interval, na.rm = T)) |>
  print(n = Inf)

p5 <- ggplot() + 
  geom_histogram(aes(x = interval), data = dat |> filter(owner == "Efrat")) +
  geom_vline(xintercept = 12) +
  facet_wrap(~deployment_id) +
  xlim(0, 24) +
  ylim(0, 1500)
p6 <- ggplot() + 
  geom_histogram(aes(x = interval), data = dat |> filter(owner == "ACBK")) +
  geom_vline(xintercept = 12) +
  facet_wrap(~deployment_id) +
  xlim(0, 24) +
  ylim(0, 1500)

p5 / p6

# drop 1452129336 as it wasn't tracked for long and went nowhere
dat_flat <- dat_flat |> filter(deployment_id != "1452129336")

ggplot() + 
  geom_point(aes(x = longitude, y = latitude), data = dat_flat) +
  facet_wrap(~deployment_id, scales = "free")

# regularise the data? Twice daily locations? animotum?
require(aniMotum)
df <- dat |> 
  ungroup() |>
  mutate(lc = "G") |> 
  dplyr::select(id = "deployment_id", date = "timestamp", lc = "lc", lon = "lon", lat = "lat")

df <- df |> filter(!is.na(lat), !is.na(lon))

#drop id 21
#drop id 27
#drop 30
# id 23 is weird
# 31 and 32 34 37 no migration
# drop 33
# drop 35

# check 581509094 -- interpolation over a large gap?

choice_ids <- deployment_summary |> filter(n_gaps < 10) |> pull(deployment_id)
choice_ids

test_df <- df |> filter(id %in% choice_ids)
fit <- fit_ssm(test_df, model = "crw", vmax = 25, time.step = 12, pf = F)

plot(fit)
#ggplfit#ggplot() + geom_sf(aes(colour = keep), data = pre_fit)

ploc <- grab(fit, what = "predicted")

ggplot() + 
  geom_point(aes(x = lon, y = lat), data = test_df) +
  geom_point(aes(x = lon, y = lat), data = ploc, colour = "red") +
  facet_wrap(~id)




ggplot() + 
  geom_point(aes(x = lon, y = lat), data = df |> filter(id == unique(id)[1])) +
  geom_point(aes(x = lon, y = lat), data = ploc, colour = "red") +
  facet_wrap(~year(date), scales = "free")


#add funky scales and background map
