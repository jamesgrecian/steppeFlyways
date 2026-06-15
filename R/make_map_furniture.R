# Function: make_map_furniture
# Description: Build a cookie-cutter mask, graticule labels, and plot limits
#              for a flyway-extent ggplot, given a lon/lat bbox and target CRS.
# Author: James Grecian
# Date: 2026-05-18
# Inputs:
#   xmin, xmax, ymin, ymax — bbox in WGS84 lon/lat
#   crs                    — target projected CRS (assumed metres)
#   buffer                 — padding around the flyway in CRS units (default 500 km)
#   lat_by, lon_by         — label spacing in degrees
# Outputs:
#   list with $flyway_wgs84 (sfc), $flyway (sfc), $cookie (sfc),
#            $parallels (sf), $meridians (sf), $xlim (num[2]), $ylim (num[2])
# Dependencies: sf, dplyr
# Notes: Label sequences snap to multiples of lat_by/lon_by inside the bbox.
#        xlim/ylim are in CRS units and ready to pass to coord_sf().

make_map_furniture <- function(xmin, xmax, ymin, ymax,
                               crs,
                               buffer = 500000,
                               lat_by = 10,
                               lon_by = 20) {
  
  # flyway: densified bbox, both lon/lat and projected
  flyway_wgs84 <- st_bbox(c(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax)) |>
    st_as_sfc() |>
    st_segmentize(1) |>
    st_set_crs(4326)
  flyway <- flyway_wgs84 |> st_transform(crs)
  
  # buffered extent in projected space
  fb   <- st_bbox(flyway)
  xlim <- c(fb["xmin"] - buffer, fb["xmax"] + buffer)
  ylim <- c(fb["ymin"] - buffer, fb["ymax"] + buffer)
  
  encl <- list(cbind(
    c(xlim[1], xlim[2], xlim[2], xlim[1], xlim[1]),
    c(ylim[1], ylim[1], ylim[2], ylim[2], ylim[1])
  )) |>
    st_polygon() |>
    st_sfc(crs = crs)
  
  cookie <- st_difference(encl, flyway)
  
  # parallel labels — western edge
  lat_seq <- seq(ceiling(ymin / lat_by) * lat_by,
                 floor(ymax / lat_by) * lat_by,
                 by = lat_by)
  parallels <- data.frame(lat = lat_seq, lon = xmin) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
    st_transform(crs) |>
    dplyr::mutate(label = dplyr::case_when(
      lat == 0 ~ "0°",
      lat > 0  ~ paste0(lat, "°N"),
      lat < 0  ~ paste0(abs(lat), "°S")
    ))
  
  # meridian labels — southern edge
  lon_seq <- seq(ceiling(xmin / lon_by) * lon_by,
                 floor(xmax / lon_by) * lon_by,
                 by = lon_by)
  meridians <- data.frame(lat = ymin, lon = lon_seq) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
    st_transform(crs) |>
    dplyr::mutate(label = dplyr::case_when(
      lon == 0 ~ "0°",
      lon > 0  ~ paste0(lon, "°E"),
      lon < 0  ~ paste0(abs(lon), "°W")
    ))
  
  list(flyway_wgs84 = flyway_wgs84,
       flyway       = flyway,
       cookie       = cookie,
       parallels    = parallels,
       meridians    = meridians,
       xlim         = xlim,
       ylim         = ylim)
}