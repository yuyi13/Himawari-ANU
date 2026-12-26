#!/usr/bin/env Rscript
# Script: plot_utils.R
# Objective: Draw the two figures of the demo: the four maps of the retrieval and the time series of land surface temperature (LST) maps.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-26
# Last updated: 2026-12-26
# Inputs: None; demo.R passes the maps and the coastline.
# Outputs: Helper functions only; plot_retrieval() and plot_lst_series() write the PNG file that demo.R names.
# Usage: source(file.path(repo_root, "demo", "plot_utils.R"))
# Dependencies: R package terra

# All positions and sizes are in image pixels, counted from the top left corner
# of the image.

PAGE_WIDTH  <- 2490
PAGE_MARGIN <- 28
LABEL_SIZE  <- 54
TICK_SIZE   <- 48

# ----------------------------------------------------------------------------
# Colours
# ----------------------------------------------------------------------------

# Emissivity runs from light blue to purple in one direction (after BuPu of
# ColorBrewer), so that no value stands out as a neutral middle.
EMISSIVITY_COLOURS <- colorRampPalette(c(
  "#C9D9E8", "#A9C1DB", "#939FCB", "#8E76B5", "#85509F", "#6B2C80"
))(64)

# The LST and the SZAC value keep the order of colours of Fig. 5 of the paper
# in softer tones. The white at the lower end of the original is left out,
# because white marks clouds in these maps.
TEMPERATURE_COLOURS <- colorRampPalette(c(
  "#2F3E8F", "#3550A8", "#4A7BD0", "#6CC5DB", "#F4E57A", "#F0A64B", "#DB5146", "#8E2323"
))(64)

# Scale of the LST maps in both figures (K). It holds the cold night in the
# south-east as well as the warm interior before the calibration.
LST_SCALE <- c(270, 340)

# ----------------------------------------------------------------------------
# Parts of both figures
# ----------------------------------------------------------------------------

# Open a PNG file with an empty page. The Cairo device writes the exact colours
# of the palettes. With 72 pixels per inch, one point of the font is one image
# pixel.
open_page <- function(path, height) {
  bitmap_type <- ifelse(isTRUE(capabilities("cairo")), "cairo", getOption("bitmapType"))
  png(path, width = PAGE_WIDTH, height = height, res = 72, family = "Arial", type = bitmap_type)
  par(mar = c(0, 0, 0, 0))
  plot.new()
  plot.window(xlim = c(0, PAGE_WIDTH), ylim = c(height, 0), xaxs = "i", yaxs = "i")
}

# Height of a map that is true to scale at its middle latitude.
map_height <- function(layer, width) {
  middle_latitude <- mean(c(ymin(layer), ymax(layer))) * pi / 180
  round(width * (ymax(layer) - ymin(layer)) / ((xmax(layer) - xmin(layer)) * cos(middle_latitude)))
}

# Draw a map with its coastline. The values are averaged to the pixels of the
# image, and missing values stay white. Values outside the limits take the
# colour of the nearest limit.
draw_map <- function(layer, coastline, left, top, width, colours, limits, line_width) {
  height       <- map_height(layer, width)
  image_grid   <- rast(ext(layer), nrows = height, ncols = width, crs = crs(layer))
  image_values <- as.matrix(resample(layer, image_grid, method = "average"), wide = TRUE)
  colour_class <- findInterval(image_values, seq(limits[1], limits[2], length.out = length(colours) + 1))
  colour_class <- pmin(pmax(colour_class, 1), length(colours))
  map_colours  <- matrix(colours[colour_class], nrow = height)
  rasterImage(as.raster(map_colours), left, top + height, left + width, top, interpolate = FALSE)

  # R counts line widths in 1/96 inch, and the image has 72 pixels per inch.
  shore     <- crds(crop(coastline, ext(layer)), list = TRUE)
  longitude <- shore[[1]]
  latitude  <- shore[[2]]
  lines(
    left + (longitude - xmin(layer)) / (xmax(layer) - xmin(layer)) * width,
    top + (ymax(layer) - latitude) / (ymax(layer) - ymin(layer)) * height,
    lwd = line_width * 96 / 72, col = "grey20"
  )
}

# Draw a black frame around an area.
draw_frame <- function(left, top, right, bottom, frame_width) {
  half_width <- frame_width / 2
  rect(
    left - half_width, bottom + half_width, right + half_width, top - half_width,
    lwd = frame_width * 96 / 72, ljoin = "mitre"
  )
}

# Write text with its baseline at y. A side of 0 starts the text at x, 0.5
# centres it and 1 ends it there.
draw_text <- function(x, y, labels, font_size, side = 0.5) {
  text(x, y, labels, cex = font_size / par("ps"), adj = c(side, 0))
}

# Draw a colour bar with its values and, below them, its name and unit.
draw_colour_bar <- function(centre, top, width, colours, limits, ticks, label, decimals = 0) {
  height <- 32
  left   <- centre - width / 2
  tick_x <- left + (ticks - limits[1]) / (limits[2] - limits[1]) * width
  rasterImage(as.raster(matrix(colours, nrow = 1)), left, top + height, left + width, top, interpolate = FALSE)
  rect(left, top + height, left + width, top, lwd = 2, border = "grey30")
  segments(tick_x, top + height, tick_x, top + height + 10, lwd = 3, col = "grey30")
  draw_text(tick_x, top + height + 58, format(ticks, nsmall = decimals), TICK_SIZE)
  draw_text(centre, top + height + 122, label, LABEL_SIZE)
}

# ----------------------------------------------------------------------------
# Step 1: the four maps of the retrieval
# ----------------------------------------------------------------------------

# Draw emissivity, SZAC value, baseline LST and calibrated LST side by side.
# The two LST maps share one colour bar.
plot_retrieval <- function(emissivity, szac, baseline, calibrated, coastline, path) {
  map_width  <- 580
  map_gap    <- 38
  map_left   <- PAGE_MARGIN + (0:3) * (map_width + map_gap)
  map_centre <- map_left + map_width / 2
  map_top    <- 96
  map_bottom <- map_top + map_height(emissivity, map_width)
  bar_top    <- map_bottom + 44
  bar_width  <- 460

  open_page(path, height = bar_top + 176)
  on.exit(dev.off())

  draw_text(map_centre, 64, c("Emissivity", "SZAC value", "Baseline LST", "Calibrated LST"), LABEL_SIZE)
  draw_map(emissivity, coastline, map_left[1], map_top, map_width, EMISSIVITY_COLOURS, c(0.92, 0.98), 2)
  draw_map(szac, coastline, map_left[2], map_top, map_width, TEMPERATURE_COLOURS, c(1, 7), 2)
  draw_map(baseline, coastline, map_left[3], map_top, map_width, TEMPERATURE_COLOURS, LST_SCALE, 2)
  draw_map(calibrated, coastline, map_left[4], map_top, map_width, TEMPERATURE_COLOURS, LST_SCALE, 2)
  for (left in map_left) {
    draw_frame(left, map_top, left + map_width, map_bottom, frame_width = 6)
  }

  draw_colour_bar(
    map_centre[1], bar_top, bar_width, EMISSIVITY_COLOURS, c(0.92, 0.98),
    ticks = seq(0.92, 0.98, by = 0.02), label = "Emissivity (\u2013)", decimals = 2
  )
  draw_colour_bar(
    map_centre[2], bar_top, bar_width, TEMPERATURE_COLOURS, c(1, 7),
    ticks = 1:7, label = "SZAC value (K)"
  )
  draw_colour_bar(
    mean(map_centre[3:4]), bar_top, 2 * bar_width, TEMPERATURE_COLOURS, LST_SCALE,
    ticks = seq(LST_SCALE[1], LST_SCALE[2], by = 10), label = "LST (K)"
  )
}

# ----------------------------------------------------------------------------
# Step 2: the time series of LST maps
# ----------------------------------------------------------------------------

# Draw the maps in two rows inside one frame, each with its local time.
plot_lst_series <- function(lst_series, local_times, coastline, title, path) {
  n_maps     <- nlyr(lst_series)
  n_columns  <- 6
  map_width  <- 404
  map_gap    <- 2
  height     <- map_height(lst_series, map_width)
  column     <- (seq_len(n_maps) - 1) %% n_columns
  row        <- (seq_len(n_maps) - 1) %/% n_columns
  maps_top   <- 128
  map_left   <- PAGE_MARGIN + column * (map_width + map_gap)
  map_top    <- maps_top + row * (height + map_gap)
  map_right  <- map_left + map_width
  map_bottom <- map_top + height

  open_page(path, height = max(map_bottom) + 220)
  on.exit(dev.off())

  draw_text(PAGE_WIDTH / 2, 84, title, 66)
  for (k in seq_len(n_maps)) {
    draw_map(lst_series[[k]], coastline, map_left[k], map_top[k], map_width, TEMPERATURE_COLOURS, LST_SCALE, 2)
    draw_text(map_left[k] + 20, map_bottom[k] - 22, format(local_times[k], "%H:%M"), TICK_SIZE, side = 0)
  }

  # Thin lines separate the maps inside the frame.
  segments(unique(map_right)[-n_columns] + map_gap / 2, maps_top, y1 = max(map_bottom), lwd = 3, col = "grey70")
  segments(PAGE_MARGIN, min(map_bottom) + map_gap / 2, max(map_right), lwd = 3, col = "grey70")
  draw_frame(PAGE_MARGIN, maps_top, max(map_right), max(map_bottom), frame_width = 6)

  draw_colour_bar(
    PAGE_WIDTH / 2, max(map_bottom) + 44, 1000, TEMPERATURE_COLOURS, LST_SCALE,
    ticks = seq(LST_SCALE[1], LST_SCALE[2], by = 10), label = "LST (K)"
  )
}
