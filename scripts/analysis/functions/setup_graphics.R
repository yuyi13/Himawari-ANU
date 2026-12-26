#!/usr/bin/env Rscript
# Script: setup_graphics.R
# Objective: Provide the map projection, the colour ramps and the two functions that the reference scripts share.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: None
# Outputs: PROJ_LATLON, vegeRamp(), spectralRamp(), TemperatureRamp(), getCellfromLocation() and addCoastLines()
# Usage: source("scripts/analysis/functions/setup_graphics.R")
# Dependencies: R packages ncdf4, raster, sp, maps, RColorBrewer

# The reference scripts source this helper under its original name, function_SetupForGraphics.R.
# Only the parts that they use are kept here.

library(ncdf4)
suppressMessages(library(raster))
suppressMessages(library(maps))

# Latitude and longitude, the projection of all products over Australia.
PROJ_LATLON <- "+proj=longlat +datum=WGS84"

# Colour ramps: SZAC coefficients, directionality weights, and temperature.
vegeRamp        <- colorRampPalette(RColorBrewer::brewer.pal(9, "YlGnBu"))
spectralRamp    <- colorRampPalette(RColorBrewer::brewer.pal(11, "Spectral"))
TemperatureRamp <- colorRampPalette(c(
  "white", "darkblue", "darkblue", "blue", "cyan", "yellow", "orange", "red", "darkred"
))

# Return the cell of a RasterLayer that holds a point given by latitude and longitude.
getCellfromLocation <- function(Lat, Long, Raster) {
  projinfo <- as.character(crs(Raster))
  ll       <- SpatialPoints(cbind(Long, Lat), proj4string = CRS(PROJ_LATLON))
  en       <- spTransform(ll, CRS(projinfo))
  return(cellFromXY(Raster, en))
}

# Add the coastlines of the world to a map in latitude and longitude.
addCoastLines <- function(Proj = PROJ_LATLON, Colour = "darkgrey") {
  coast <- map("world", plot = FALSE)
  known <- !is.na(coast$x)

  # Project the points and keep the gaps between the lines.
  points <- SpatialPoints(cbind(coast$x[known], coast$y[known]), proj4string = CRS(PROJ_LATLON))
  points <- coordinates(spTransform(points, CRS(Proj)))

  coast$x[known] <- points[, 1]
  coast$y[known] <- points[, 2]
  lines(coast$x, coast$y, col = Colour)
}
