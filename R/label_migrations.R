# identify migrations from HMM states ---------------------------------------
# hmm_data: daily locations with ID (segment), bird, time, y (northing, km),
#           state ("resident"/"migrate") and cycle (annual cycle from 1 June)
# summer and winter positions = median northing in Jun-Jul and Dec-Jan of each cycle
# (summer falls back to the bird's all-years median if a cycle has no Jun-Jul data)
# a migrate run of at least min_run_d days is a migration if:
#   autumn: window_d days after onset the bird is at least min_shift_km south of
#           that summer's position (bridges stopovers and gaps); birds with no
#           summer data are measured from the run's most northerly point
#   spring: the run moves the bird at least min_shift_km north
# departure = last day within tol_km of the origin; arrival = end of the
# migrate run in which the bird first comes within tol_km of its destination
# returns hmm_data with phase and migration_id for complete migrations (out = "data"),
# or one row per migration with onset, departure, arrival and start_observed (out = "migrations")

label_migrations <- function(hmm_data,
                             min_run_d    = 5,
                             min_shift_km = 400,
                             window_d     = 30,
                             tol_km       = 100,
                             max_back_d   = 90,
                             out          = "data") {   # "data" = labelled daily data; "migrations" = one row per migration

  # seasonal positions (median northing) -----------------------------------
  summer_cy  <- hmm_data |> filter(month(time) %in% 6:7) |>
    group_by(bird, cycle) |> summarise(y_summer_cy = median(y), .groups = "drop")
  summer_all <- hmm_data |> filter(month(time) %in% 6:7) |>
    group_by(bird) |> summarise(y_summer_all = median(y), .groups = "drop")
  winter_cy  <- hmm_data |> filter(month(time) %in% c(12, 1)) |>
    group_by(bird, cycle) |> summarise(y_winter = median(y), .groups = "drop")

  # autumn leaves the summer of its own cycle; spring arrives in the summer of the next cycle
  add_seasons <- function(df) {
    df |>
      mutate(summer_cycle = if_else(season == "autumn", cycle, cycle + 1)) |>
      left_join(summer_cy, by = c("bird", "summer_cycle" = "cycle")) |>
      left_join(summer_all, by = "bird") |>
      left_join(winter_cy, by = c("bird", "cycle")) |>
      mutate(y_summer = coalesce(y_summer_cy, y_summer_all)) |>
      select(-summer_cycle, -y_summer_cy, -y_summer_all)
  }

  # onset: most northerly (autumn) or southerly (spring) point of each migrate run
  runs <- hmm_data |>
    arrange(ID, time) |>
    group_by(ID) |>
    mutate(run = cumsum(state != lag(state, default = first(state)))) |>
    group_by(bird, ID, run) |>
    summarise(state   = first(state),
              run_len = n(),
              start   = min(time),
              season  = if_else(month(start) %in% 6:12, "autumn", "spring"),
              cycle   = year(start - days(151)),
              onset   = if_else(season == "autumn", time[which.max(y)], time[which.min(y)]),
              y_onset = if_else(season == "autumn", max(y), min(y)),
              dy_run  = last(y) - y_onset,
              .groups = "drop") |>
    filter(state == "migrate", run_len >= min_run_d)

  # northing window_d days after onset, from the bird's full series (bridges gaps)
  runs$y_ahead <- map2_dbl(runs$bird, runs$onset + days(window_d), \(b, t) {
    d <- hmm_data |> filter(bird == b) |> arrange(time)
    approx(as.numeric(d$time), d$y, xout = as.numeric(t), rule = 1, ties = mean)$y
  })

  # keep runs that shift far enough; first qualifying onset per bird, cycle and season
  mig <- runs |>
    add_seasons() |>
    filter((season == "autumn" & y_ahead <= coalesce(y_summer, y_onset) - min_shift_km) |
           (season == "spring" & dy_run >= min_shift_km)) |>
    group_by(bird, cycle, season) |>
    summarise(onset = min(onset), .groups = "drop") |>
    add_seasons() |>
    mutate(y_dest   = if_else(season == "autumn", y_winter, y_summer),
           y_origin = if_else(season == "autumn", y_summer, y_winter))

  # arrival
  mig$arrival <- do.call(c, pmap(mig, \(bird, onset, y_dest, ...) {
    if (is.na(y_dest)) return(as.POSIXct(NA, tz = "UTC"))
    d <- hmm_data |> filter(bird == !!bird, time > onset, time < onset + days(180)) |> arrange(time)
    i <- which(abs(d$y - y_dest) <= tol_km)[1]          # first day near the destination
    if (is.na(i)) return(as.POSIXct(NA, tz = "UTC"))
    if (d$state[i] == "migrate") {                      # still moving: go to the end of that run
      k <- i
      while (k < nrow(d) && d$state[k + 1] == "migrate") k <- k + 1
    } else {                                            # already settled: last migrate day before it
      k <- tail(which(d$state[seq_len(i)] == "migrate"), 1)
      if (length(k) == 0) return(as.POSIXct(NA, tz = "UTC"))
    }
    d$time[k] + days(1)                                 # last migrate step lands the next day
  }))

  # departure: last day within tol_km of the origin; NA if the bird is never seen there
  mig$departure <- do.call(c, pmap(mig, \(bird, onset, arrival, y_origin, ...) {
    if (is.na(y_origin)) return(as.POSIXct(NA, tz = "UTC"))
    t_end <- if (is.na(arrival)) onset + days(window_d) else arrival
    d <- hmm_data |> filter(bird == !!bird, time >= onset - days(max_back_d), time <= t_end) |> arrange(time)
    i <- tail(which(abs(d$y - y_origin) <= tol_km), 1)  # last day near the origin
    if (length(i) == 0) return(as.POSIXct(NA, tz = "UTC"))
    d$time[i]
  }))

  # start_observed = bird seen near its origin before leaving; otherwise departure = run-based onset
  mig <- mig |>
    mutate(start_observed = !is.na(departure),
           departure      = coalesce(departure, onset))

  if (out == "migrations") return(mig)

  # label daily locations (complete migrations only)
  periods <- mig |>
    filter(!is.na(arrival)) |>
    transmute(bird, phase = season,
              migration_id = paste(bird, cycle, season, sep = "_"),
              start = departure, end = arrival)

  hmm_data |>
    as_tibble() |>
    select(-any_of(c("phase", "migration_id"))) |>
    left_join(periods, by = join_by(bird, between(time, start, end))) |>
    mutate(phase = coalesce(phase, "non-migratory")) |>
    select(-start, -end)
}

# ends
