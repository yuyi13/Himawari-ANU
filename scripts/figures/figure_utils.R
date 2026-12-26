#!/usr/bin/env Rscript
# Script: figure_utils.R
# Objective: Provide the paths, palettes, placement and map helpers shared by the figure scripts.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-24
# Last updated: 2026-12-24
# Inputs: None; the figure scripts source this file and read their own inputs from scripts/figures/source_data/ and ancillary/.
# Outputs: Helper functions only; figures are written by save_png() into scripts/figures/outputs/.
# Usage: sourced by the figure scripts, which find it from their own path (see the first lines of any of them)
# Dependencies: base R; R package terra for the map helpers

# ----------------------------------------------------------------------------
# Paths
# ----------------------------------------------------------------------------

# Locate the folder of the running figure script, so that every path works
# whatever the working directory of the caller.
get_script_dir <- function() {
  args     <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)

  if (length(file_arg) == 0) {
    stop("Run the figure scripts with Rscript, for example: Rscript scripts/figures/fig04_szac_coefficients.R")
  }

  # R writes a space in the path of the script as ~+~.
  script_file <- gsub("~+~", " ", sub("^--file=", "", file_arg[1]), fixed = TRUE)
  dirname(normalizePath(script_file, winslash = "/", mustWork = TRUE))
}

# Return the path of an input and stop early with a clear message when it is
# missing, because a missing input is the most likely failure.
existing_path <- function(path) {
  if (!file.exists(path)) {
    stop("Missing input file: ", path)
  }
  path
}

# Inputs of the figures: the compact source data, and the site table, SZAC
# coefficients and coastline in ancillary/.
source_data_path <- function(...) existing_path(file.path(get_script_dir(), "source_data", ...))
ancillary_path   <- function(...) existing_path(file.path(get_script_dir(), "..", "..", "ancillary", ...))

# The 20 towers of the paper, in alphabetical order. HowardSprings and
# Litchfield are in the site table but not in the paper.
read_paper_sites <- function() {
  sites <- utils::read.csv(ancillary_path("ozflux_sites.csv"), stringsAsFactors = FALSE)
  sites[!sites$sitename %in% c("HowardSprings", "Litchfield"), ]
}

# Open a PNG device, run the drawing function and always close the device,
# even when drawing fails. The figure goes to outputs/, which Git ignores, so
# running a script never changes a tracked file. Cairo is used where R has it,
# because it writes the exact sRGB colours of the palettes. Arial is the font
# of every figure; on Linux, fontconfig substitutes a metric-compatible font.
save_png <- function(file_name, width, height, draw, family = "Arial") {
  output_dir <- file.path(get_script_dir(), "outputs")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  path        <- file.path(output_dir, file_name)
  bitmap_type <- ifelse(isTRUE(capabilities("cairo")), "cairo", getOption("bitmapType"))
  grDevices::png(path, width = width, height = height, pointsize = 12, res = 72, family = family, type = bitmap_type)
  on.exit(grDevices::dev.off(), add = TRUE)

  par(mar = c(0, 0, 0, 0))
  plot.new()
  draw()
  message("Wrote ", path)
  invisible(path)
}

# ----------------------------------------------------------------------------
# Colours
# ----------------------------------------------------------------------------

# Colours of the four Himawari-8 products (NEJM palette of the R package
# ggsci), with the given opacity.
product_colours <- function(opacity) {
  colours        <- grDevices::adjustcolor(c("#BC3C29", "#0072B5", "#E18727", "#7876B1"), alpha.f = opacity)
  names(colours) <- c("baseline", "chiba", "copernicus", "anu_szac")
  colours
}

# Ramp of the land surface temperature maps.
temperature_ramp <- grDevices::colorRampPalette(c(
  "white", "darkblue", "darkblue", "blue", "cyan", "yellow", "orange", "red", "darkred"
))

# Ramp of the SZAC coefficients (ColorBrewer YlGnBu, 9 classes).
szac_ramp <- grDevices::colorRampPalette(c(
  "#FFFFD9", "#EDF8B1", "#C7E9B4", "#7FCDBB", "#41B6C4",
  "#1D91C0", "#225EA8", "#253494", "#081D58"
))

# Degree sign, written as an escape so that the scripts run in every locale.
DEGREE <- "\u00B0"

# ----------------------------------------------------------------------------
# Placement
# ----------------------------------------------------------------------------

# Text size for a font height in pixels: cex 1 is 12 pixels at 72 dpi.
text_cex <- function(pixels) pixels / 12

# Place the plot region of the next plot in a box of the figure: left, right,
# top and bottom edge in pixels from the top-left corner. page holds the width
# and height of the figure in pixels. The whole figure is the margin of the
# plot, so axes, titles and labels can fall outside the box.
open_box <- function(box, page) {
  par(
    cex = 1,
    fig = c(0, 1, 0, 1),
    plt = c(box[1:2] / page[1], 1 - box[4:3] / page[2]),
    new = TRUE
  )
}

# Open pixel coordinates over the whole figure, for the labels and keys that
# lie on top of the finished panels.
open_overlay <- function(page) {
  par(cex = 1, fig = c(0, 1, 0, 1), plt = c(0, 1, 0, 1), new = TRUE, xpd = NA)
  plot.new()
  plot.window(xlim = c(0, page[1]), ylim = c(page[2], 0), xaxs = "i", yaxs = "i")
}

# Name of the calibrated product with its subscript, as in the paper.
SZAC_LABEL <- expression(ANU[SZAC])

# ----------------------------------------------------------------------------
# Maps
# ----------------------------------------------------------------------------

# Draw one raster layer over the whole plot region: at most 500,000 regularly
# sampled cells, as raster::image() did for the paper. zlim and the colours
# decide the class of each cell; cells outside zlim stay blank.
draw_layer <- function(layer, ..., max_cells = 500000) {
  sampled   <- terra::spatSample(layer, size = max_cells, method = "regular", as.raster = TRUE, warn = FALSE)
  row_order <- rev(seq_len(nrow(sampled)))

  graphics::image(
    x         = terra::xFromCol(sampled, seq_len(ncol(sampled))),
    y         = terra::yFromRow(sampled, row_order),
    z         = t(terra::as.matrix(sampled, wide = TRUE)[row_order, , drop = FALSE]),
    useRaster = TRUE,
    xaxt      = "n",
    yaxt      = "n",
    xlab      = NA,
    ylab      = NA,
    ...
  )
}

# Coastline of Australia and its neighbours, from ancillary/.
draw_coastline <- function(...) {
  terra::lines(terra::vect(ancillary_path("australia_coastline.geojson")), ...)
}

# Scale bar of 1,000 km in four parts. Its length in degrees holds for the
# middle latitude of the map, and it starts at 5% of the map width and height.
draw_scale_bar <- function(cex) {
  limits <- par("usr")
  width  <- 1000 / (6378.137 * cos(mean(limits[3:4]) * pi / 180)) * 180 / pi
  height <- width / 25
  left   <- limits[1] + 0.05 * diff(limits[1:2])
  bottom <- limits[3] + 0.05 * diff(limits[3:4])
  edges  <- left + seq(0, 1, by = 0.25) * width

  rect(edges[1:4], bottom, edges[2:5], bottom + height, col = c("white", "black", "white", "black"))
  text(edges[c(1, 3, 5)], bottom, labels = c("0", "500", "1000"), adj = c(0.5, -1), cex = cex)
  text(edges[3], bottom, labels = "km", adj = c(0.5, 1), cex = cex)
}

# North arrow in pixel coordinates, given by its top-left corner and height.
# The letter takes a fifth of the height.
draw_north_arrow <- function(left, top, height) {
  x <- function(share) left + share * height * 0.387
  y <- function(share) top + share * height

  text(x(0.5), y(0.097), labels = "N", family = "serif", font = 2, cex = 0.194 * height / abs(strheight("N", family = "serif")))
  polygon(x(c(0.5, 0.01, 0.5)), y(c(0.22, 0.99, 0.79)), col = "white", border = "black", lwd = height / 60)
  polygon(x(c(0.5, 1, 0.5)), y(c(0.215, 1, 0.79)), col = "black", border = NA)
}

# Vertical colour bar in pixel coordinates: zlim[1] at the bottom, zlim[2] at
# the top, with tick marks and left-aligned labels on the right.
draw_colour_bar <- function(x_range, y_range, colours, zlim, ticks, cex, tick_length, label_gap, lwd = 1) {
  bottom_y <- max(y_range)
  top_y    <- min(y_range)
  edges_y  <- seq(bottom_y, top_y, length.out = length(colours) + 1)
  rect(x_range[1], edges_y[-length(edges_y)], x_range[2], edges_y[-1], col = colours, border = NA)
  rect(x_range[1], bottom_y, x_range[2], top_y, border = "black", lwd = lwd)

  tick_y <- bottom_y - (ticks - zlim[1]) / diff(zlim) * (bottom_y - top_y)
  segments(max(x_range), tick_y, max(x_range) + tick_length, tick_y, lwd = lwd)
  text(max(x_range) + tick_length + label_gap, tick_y, labels = ticks, adj = c(0, 0.5), cex = cex)
}
