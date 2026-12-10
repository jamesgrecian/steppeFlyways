#############################################################
### Flag and remove implausible fixes from a move2 object ###
#############################################################

# 2026-10-14

# Three-stage quality control using move2 functions
# First use iterated speed peel of 40 m/s to screen out impossible travel speeds
# the use bridge-residual and detour checks on the fixes that remain.
#
# A fix is dropped if it is flagged at any stage.
#
# Doing this in stages is deliberate as the combined move2 function didn't always
# drop obvious spikes
#
# v_max = 40 m/s (144 km/h) is larger than the Hirt et al. (2017) allometric
# estimate but ground speed on migration could include wind assistance. At
# 25 m/s the speed peel removed long sections of directed flight that may
# represent tailwind-assisted directed flight.
#
# Input is a move2 object that can contain a collection of tracks
# Output is the cleaned track(s), a tibble containing filtering info and
# a figure per bird of the clean process for validation.

flag_outliers <- function(x,
                          v_max = 40, 
                          plot_dir = NULL) {
  
  ids      <- unique(mt_track_id(x))
  out_list <- vector("list", length(ids))
  qc_list  <- vector("list", length(ids))
  cols     <- c(kept = "grey70", speed = "#d95f02", bridge = "#1b9e77", detour = "#7570b3")
  
  for (i in seq_along(ids)) {
    
    id  <- as.character(ids[i])
    trk <- x |> filter(mt_track_id(x) == ids[i])
    
    trk$out_speed <- suppressMessages(mt_peel_speed(trk, v_max = v_max))$is_outlier
    
    keep <- trk[!trk$out_speed, ]
    keep$out_bridge <- suppressMessages(mt_flag_outliers_bridge(keep, threshold_type = "gap", plot = FALSE))$is_outlier
    keep$out_detour <- suppressMessages(mt_flag_outliers_detour(keep, threshold_type = "auto", plot = FALSE))$is_outlier
    
    trk$flag <- ifelse(trk$out_speed, "speed", NA)
    trk$flag[!trk$out_speed] <- ifelse(keep$out_bridge, "bridge",
                                       ifelse(keep$out_detour, "detour", "kept"))
    trk$flag <- factor(trk$flag, levels = c("kept", "speed", "bridge", "detour"))
    trk$out_any <- trk$flag != "kept"
    
    qc_list[[i]] <- tibble::tibble(track   = id,
                                   n_fixes = nrow(trk),
                                   v_max   = v_max,
                                   speed   = sum(trk$out_speed),
                                   bridge  = sum(keep$out_bridge),
                                   detour  = sum(keep$out_detour),
                                   dropped = sum(trk$out_any),
                                   pct     = round(100 * mean(trk$out_any), 2))
    
    message(id, ": ", nrow(trk), " fixes",
            " | speed ",   sum(trk$out_speed),
            " | bridge ",  sum(keep$out_bridge),
            " | detour ",  sum(keep$out_detour),
            " | dropped ", sum(trk$out_any),
            " (", round(100 * mean(trk$out_any), 2), "%)")
    
    p1 <- ggplot() +
      theme_grey(base_size = 10) +
      geom_sf(data = trk |> filter(!out_any) |> mt_track_lines()) +
      ggtitle("cleaned")
    
    p2 <- ggplot() +
      theme_grey(base_size = 10) +
      geom_sf(data = mt_track_lines(trk), colour = "grey90") +
      geom_sf(data = trk |> filter(flag == "kept"), colour = "grey75", size = 0.2) +
      geom_sf(aes(colour = flag), data = trk |> filter(flag != "kept"), size = 0.8) +
      scale_colour_manual(values = cols, drop = FALSE) +
      ggtitle("dropped") +
      theme(legend.position = "none")
    
    ts <- tibble::tibble(time = mt_time(trk),
                         flag = trk$flag,
                         lon  = sf::st_coordinates(trk)[, 1],
                         lat  = sf::st_coordinates(trk)[, 2]) |>
      tidyr::pivot_longer(c(lon, lat), names_to = "coord", values_to = "value") |>
      arrange(flag)
    
    p3 <- ggplot() +
      theme_grey(base_size = 10) +
      geom_point(aes(time, value, colour = flag), data = ts, size = 0.3) +
      scale_colour_manual(values = cols, drop = FALSE) +
      facet_wrap(~ coord, ncol = 1, scales = "free_y") +
      labs(x = NULL, y = NULL)
    
    p <- (p1 + p2) / p3 +
      plot_annotation(title = id) +
      plot_layout(heights = c(2, 1), guides = "collect")
    
    if (is.null(plot_dir)) {
      print(p)
    } else {
      ggsave(file.path(plot_dir, paste0("qc_", id, ".png")),
             p,
             width = 20, 
             height = 15,
             dpi = 250,
             units = "cm")
    }
    
    out_list[[i]] <- trk |> filter(!out_any)
  }
  
  return(list(data = mt_stack(out_list), qc = dplyr::bind_rows(qc_list)))
}

# ends
