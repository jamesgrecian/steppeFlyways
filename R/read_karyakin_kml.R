#' Read RRRCN KML tracking files
#'
#' Reads the point layer from each KML file exported by RRRCN (Karyakin) and
#' returns a single sf data frame of GPS fixes. Each file holds
#' one bird. The timestamp comes from the placemark `Name` field, the track ID
#' from the file name, and altitude, speed and temperature are parsed from the
#' HTML table in the `Description` field.
#'
#' @param fn Character vector of paths to `.kml` files.
#' @param tz Time zone of the timestamps in the files. Defaults to `"UTC"`;
#'   still to be confirmed with the data holders.
#'
#' @return An sf data frame (POINT, WGS 84) with columns:
#'   \describe{
#'     \item{file}{Source file name.}
#'     \item{track_id}{File name without extension, e.g. `"136-Ayna"`.}
#'     \item{timestamp}{POSIXct fix time.}
#'     \item{altitude}{Altitude in metres (`Высота`). Exported as e.g.
#'       `"<880 m"`; the `<` is dropped and the value treated as approximate.}
#'     \item{speed}{Speed (`Скорость`). Units unconfirmed, probably km/h.}
#'     \item{temperature}{Tag temperature (`Температура`). Often empty, so `NA`.}
#'   }
#'   Sorted by `track_id` and `timestamp`. Rows whose timestamp or attributes
#'   fail to parse are kept as `NA`.
#'
#' @details A warning is raised for any file without exactly one point layer;
#'   in that case the first point layer is used. Z coordinates are dropped.
#'   Requires sf, dplyr, purrr and stringr.
#'
#' @examples
#' \dontrun{
#' fn <- list.files("data/raw/tracking/Karyakin", pattern = "\\.kml$",
#'                  full.names = TRUE, ignore.case = TRUE)
#' dat <- read_karyakin_kml(fn)
#' mv <- mt_as_move2(dat, time_column = "timestamp", track_id_column = "track_id")
#' }
read_karyakin_kml <- function(fn, tz = "UTC") {
  get_cell <- \(desc, label) str_match(desc, paste0(label, ":</td>\\s*<td[^>]*>([^<]*)</td>"))[, 2]
  
  map(fn, \(f) {
    lyr <- st_layers(f)
    pt_lyr <- lyr$name[map_lgl(lyr$geomtype, \(g) any(grepl("Point", g)))]
    if (length(pt_lyr) != 1) warning(basename(f), ": ", length(pt_lyr), " point layers")
    st_read(f, layer = pt_lyr[1], quiet = TRUE) |>
      st_zm() |>
      mutate(file = basename(f),
             track_id = tools::file_path_sans_ext(basename(f)),
             timestamp = as.POSIXct(Name, format = "%Y-%m-%d %H:%M:%S", tz = tz),
             altitude = as.numeric(str_extract(get_cell(Description, "Высота"), "-?[0-9.]+")),
             speed = as.numeric(get_cell(Description, "Скорость")),
             temp_raw = get_cell(Description, "Температура"),
             temperature = as.numeric(if_else(str_detect(temp_raw, "^-?[0-9.]+$"), temp_raw, NA_character_))) |>
      select(file, track_id, timestamp, altitude, speed, temperature)
  }) |>
    bind_rows() |>
    arrange(track_id, timestamp)
}
