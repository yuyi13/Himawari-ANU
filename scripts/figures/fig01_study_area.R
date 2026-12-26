#!/usr/bin/env Rscript
# Script: fig01_study_area.R
# Objective: Draw Fig. 1: (a) Himawari-8 LST of the full disk, (b) land cover of Australia with the 20 OzFlux towers and (c) the land cover around each tower.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: scripts/figures/source_data/fig01_chiba_lst_20160101.tif, fig01_land_cover.tif, fig01_coastline.geojson; ancillary/ozflux_sites.csv, ancillary/australia_coastline.geojson
# Outputs: scripts/figures/outputs/fig01_study_area.png
# Usage: Rscript scripts/figures/fig01_study_area.R
# Dependencies: R package terra

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
# R writes a space in the path of the script as ~+~.
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# ----------------------------------------------------------------------------
# Geometry, in pixels from the top-left corner of the figure
# ----------------------------------------------------------------------------

PAGE       <- c(2954, 3052)
DISK_MAP   <- c(left = 113, right = 1138, top = 45, bottom = 1007)
COVER_MAP  <- c(left = 1350, right = 2945, top = 42, bottom = 1540)

# Windows around the towers: seven columns and three rows.
WINDOW_LEFT <- c(10, 430, 850, 1270, 1690, 2106, 2526)
WINDOW_TOP  <- c(1788, 2208, 2628)
WINDOW_SIZE <- 416

# Tower names on the land cover map: left end and middle height of each line.
SITE_LABELS <- data.frame(
  label = c(
    "Daly", "Uncleared", "Dry River", "Sturt Plains", "Cape Tribulation", "& Cow Bay", "Robson", "Creek",
    "Ti Tree East", "Alice Springs Mulga", "Samford", "Great Western Woodlands", "Gingin", "Ridgefield",
    "Calperum", "Cumberland", "Plain", "Yanco", "Tumbarumba", "Whroo", "Riggs Creek", "Wombat",
    "State Forest", "Warra"
  ),
  x = c(
    1928, 1928, 2150, 2154, 2495, 2495, 2671, 2671,
    2205, 1691, 2732, 1662, 1357, 1476,
    2284, 2688, 2688, 2520, 2672, 2459, 2632, 2362,
    2362, 2719
  ),
  y = c(
    115, 171, 277, 395, 194, 250, 365, 421,
    546, 578, 742, 848, 901, 1064,
    1027, 958, 1014, 1090, 1122, 1164, 1204, 1234,
    1290, 1472
  )
)

# ----------------------------------------------------------------------------
# Classes and inputs
# ----------------------------------------------------------------------------

# Land cover classes in the order of their codes, 101 to 107.
LAND_COVER <- data.frame(
  name   = c("Water", "Cropland", "Pasture", "Grassland", "Shrubland", "Woodland", "Urban"),
  colour = c("blue3", "lightgoldenrod", "lightgoldenrod3", "navajowhite2", "lemonchiffon", "mediumseagreen", "firebrick4")
)

# Range of the LST colours (K).
LST_LIMITS <- c(230, 330)

lst        <- terra::rast(source_data_path("fig01_chiba_lst_20160101.tif"))
land_cover <- terra::rast(source_data_path("fig01_land_cover.tif"))
sites      <- read_paper_sites()

# ----------------------------------------------------------------------------
# Panels
# ----------------------------------------------------------------------------

# Panel (a): LST of the full disk with the study area and the position of the
# satellite.
draw_disk_map <- function() {
  open_box(DISK_MAP, PAGE)
  draw_layer(lst, zlim = LST_LIMITS, col = temperature_ramp(64), max_cells = terra::ncell(lst))
  terra::lines(terra::vect(source_data_path("fig01_coastline.geojson")), lwd = 1.3)
  rect(112, -45, 154, -10, lwd = 4)
  abline(v = 140.7, col = "red", lwd = 4, lty = 2)
  points(140.7, 0, pch = 19, col = "red", cex = 4.4)

  axis(1, at = seq(100, 200, by = 20), cex.axis = text_cex(32), lwd = 1.4, tcl = -0.9, mgp = c(3, 1.7, 0))
  axis(2, at = seq(-60, 60, by = 20), cex.axis = text_cex(32), lwd = 1.4, tcl = -0.9, mgp = c(3, 1.6, 0))
  box(lwd = 1.4)
}

# Panel (b): land cover of Australia with the towers.
draw_cover_map <- function() {
  open_box(COVER_MAP, PAGE)
  draw_layer(land_cover, zlim = c(101, 107), col = LAND_COVER$colour)
  draw_coastline(lwd = 1.6)
  draw_scale_bar(cex = text_cex(50))
  points(sites$lon, sites$lat, pch = 17, col = "red", cex = 7.2)
  abline(v = 140.7, col = "red", lwd = 6.5, lty = 2)

  axis(1, at = seq(120, 150, by = 10), cex.axis = text_cex(50), lwd = 1.6, tcl = -1.2, mgp = c(3, 3, 0))
  axis(2, at = seq(-45, -10, by = 5), cex.axis = text_cex(50), lwd = 1.6, tcl = -1.2, mgp = c(3, 2.2, 0))
  box(lwd = 1.6)
}

# Panel (c): the land cover cells within 0.025 degrees of one tower.
draw_window <- function(site, left, top) {
  window <- terra::crop(
    land_cover,
    terra::ext(site$lon - 0.025, site$lon + 0.025, site$lat - 0.025, site$lat + 0.025)
  )
  open_box(c(left, left + WINDOW_SIZE, top, top + WINDOW_SIZE), PAGE)
  draw_layer(window, zlim = c(101, 107), col = LAND_COVER$colour)
  points(site$lon, site$lat, pch = 17, col = "red", cex = 6)
  box(lwd = 1.3)

  # The longest name takes a smaller size.
  limits <- par("usr")
  text(
    limits[1] + 0.07 * diff(limits[1:2]), limits[4] - 0.11 * diff(limits[3:4]),
    labels = site$sitename, adj = c(0, 0.5), cex = text_cex(ifelse(nchar(site$sitename) > 20, 33, 39))
  )
}

# ----------------------------------------------------------------------------
# Labels
# ----------------------------------------------------------------------------

draw_disk_labels <- function() {
  text(26, 520, labels = paste0("Latitude (", DEGREE, "N)"), srt = 90, cex = text_cex(53))
  text(595, 1086, labels = paste0("Longitude (", DEGREE, "E)"), cex = text_cex(53))
  text(135, 944, labels = "(a) 01/Jan/2016 00:00 GMT", adj = c(0, 0.5), cex = text_cex(53))
  text(
    626, c(417, 473, 529),
    labels = c("Himawari-8", "position", paste0("(140.7 ", DEGREE, "E, 0 ", DEGREE, ")")),
    adj = c(0, 0.5), col = "red", cex = text_cex(46)
  )
  text(1071, 95, labels = "(K)", cex = text_cex(47))
  draw_colour_bar(
    c(985, 1016), c(76, 950), temperature_ramp(64), LST_LIMITS,
    ticks = seq(240, 320, by = 20), cex = text_cex(28), tick_length = 17, label_gap = 17, lwd = 1.3
  )
}

draw_cover_labels <- function() {
  text(1220, 788, labels = paste0("Latitude (", DEGREE, "N)"), srt = 90, cex = text_cex(53))
  text(2160, 1641, labels = paste0("Longitude (", DEGREE, "E)"), cex = text_cex(53))
  text(1397, 97, labels = "(b)", adj = c(0, 0.5), cex = text_cex(52))
  text(2227, 1438, labels = paste0("140.7 ", DEGREE, "E"), adj = c(0, 0.5), col = "red", cex = text_cex(46))
  text(SITE_LABELS$x, SITE_LABELS$y, labels = SITE_LABELS$label, adj = c(0, 0.5), cex = text_cex(46))
  draw_north_arrow(1529, 125, 200)
}

# Key of the land cover classes and of the towers, in two columns.
draw_key <- function() {
  text(48, 1368, labels = "Land cover", srt = 90, cex = text_cex(66))

  key_x <- rep(c(186, 617), each = 4)
  key_y <- rep(c(1238, 1325, 1412, 1498), times = 2)
  shown <- seq_len(nrow(LAND_COVER))
  rect(key_x[shown] - 16, key_y[shown] - 17, key_x[shown] + 16, key_y[shown] + 17, col = LAND_COVER$colour, lwd = 2.6)
  points(key_x[8], key_y[8] + 3, pch = 17, col = "red", cex = 6.6)
  text(key_x + 59, key_y, labels = c(LAND_COVER$name, "OzFlux station"), adj = c(0, 0.5), cex = text_cex(63))
}

draw_figure <- function() {
  draw_disk_map()
  draw_cover_map()
  for (k in seq_len(nrow(sites))) {
    draw_window(sites[k, ], WINDOW_LEFT[(k - 1) %% 7 + 1], WINDOW_TOP[(k - 1) %/% 7 + 1])
  }

  open_overlay(PAGE)
  draw_disk_labels()
  draw_cover_labels()
  draw_key()
  text(
    1452, 1742,
    labels = "(c) Land cover information within a 5 \u00D7 5 km window surrounding each OzFlux site", cex = text_cex(60)
  )
}

save_png("fig01_study_area.png", width = PAGE[1], height = PAGE[2], draw = draw_figure)
