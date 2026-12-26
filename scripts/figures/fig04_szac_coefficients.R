#!/usr/bin/env Rscript
# Script: fig04_szac_coefficients.R
# Objective: Draw Fig. 4: map of the SZAC coefficients of Australia for 2016 to 2020.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: ancillary/SZAC_v1.4.1_log_2km_1to99percentile.tif, ancillary/australia_coastline.geojson
# Outputs: scripts/figures/outputs/fig04_szac_coefficients.png
# Usage: Rscript scripts/figures/fig04_szac_coefficients.R
# Dependencies: R package terra

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
# R writes a space in the path of the script as ~+~.
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Size of the figure and edges of the map in pixels from the top-left corner.
PAGE <- c(1765, 1470)
MAP  <- c(left = 177, right = 1568, top = 35, bottom = 1296)

# Range of the colours (K).
LIMITS <- c(2, 10)

szac <- terra::rast(ancillary_path("SZAC_v1.4.1_log_2km_1to99percentile.tif"))

draw_map <- function() {
  open_box(MAP, PAGE)
  draw_layer(szac, zlim = LIMITS, col = szac_ramp(64))
  draw_coastline(lwd = 1.4)
  abline(v = 140.7, col = "red", lwd = 4.2, lty = 2)
  draw_scale_bar(cex = text_cex(49))

  axis(1, at = seq(120, 150, by = 10), cex.axis = text_cex(47), lwd = 1.6, tcl = -1.9, mgp = c(3, 5, 0))
  axis(2, at = seq(-45, -10, by = 5), cex.axis = text_cex(47), lwd = 1.6, tcl = -1.9, mgp = c(3, 2.7, 0))
  box(lwd = 1.6)
}

draw_labels <- function() {
  open_overlay(PAGE)
  text(26, 665, labels = paste0("Latitude (", DEGREE, "N)"), srt = 90, cex = text_cex(53))
  text(933, 1438, labels = paste0("Longitude (", DEGREE, "E)"), cex = text_cex(53))
  text(1250, 135, labels = paste0("140.7 ", DEGREE, "E"), adj = c(0, 0.5), col = "red", cex = text_cex(52))
  draw_north_arrow(301, 90, 200)

  text(1632, 72, labels = "(K)", cex = text_cex(52))
  draw_colour_bar(
    c(1591, 1636), c(118, 1288), szac_ramp(64), LIMITS,
    ticks = seq(2, 10, by = 2), cex = text_cex(49), tick_length = 35, label_gap = 36, lwd = 1.6
  )
}

draw_figure <- function() {
  draw_map()
  draw_labels()
}

save_png("fig04_szac_coefficients.png", width = PAGE[1], height = PAGE[2], draw = draw_figure)
