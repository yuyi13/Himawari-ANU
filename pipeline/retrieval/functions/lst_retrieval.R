#!/usr/bin/env Rscript
# Script: lst_retrieval.R
# Objective: Provide the functions that retrieve Himawari-ANU land surface temperature (LST) for Australia: pixel selection, split-window algorithm, solar zenith angle-based calibration (SZAC) and cloud masking.
# Author: Yi Yu (with assistance from Claude); baseline retrieval by Luigi J. Renzullo
# Created: 2026-12-24
# Last updated: 2026-12-26
# Inputs: None; retrieve_himawari_lst.R and demo/demo.R source this file and pass the paths of the satellite and ancillary files.
# Outputs: Functions only.
# Usage: source("pipeline/retrieval/functions/lst_retrieval.R")
# Dependencies: R package terra

# ----------------------------------------------------------------------------
# Grids and constants
# ----------------------------------------------------------------------------

LST_VERSION <- "1.4.1"

# Full disk of the Advanced Himawari Imager (AHI): 5500 x 5500 pixels of 2 km,
# seen from the geostationary position at 140.7 degrees east.
FULL_DISK_CRS    <- "+proj=geos +lon_0=140.7 +h=35785863 +a=6378137.0 +b=6356752.3"
FULL_DISK_PIXELS <- 5500
FULL_DISK_EDGE   <- 5500000

# LST outside this range (K) is set to the nearest limit.
LST_LIMITS <- c(250, 350)

# Pixels with a solar zenith angle up to this value (degrees) count as daytime.
DAYTIME_LIMIT <- 85

# Grid of the collection: Australia at 0.02 degrees.
australia_grid <- function() {
  terra::rast(
    nrows = 1750, ncols = 2100,
    xmin = 112, xmax = 154, ymin = -45, ymax = -10,
    crs = "+proj=longlat +datum=WGS84"
  )
}

# Grid of the full-disk brightness temperatures, angles and emissivity.
full_disk_grid <- function() {
  terra::rast(
    nrows = FULL_DISK_PIXELS, ncols = FULL_DISK_PIXELS,
    xmin = -FULL_DISK_EDGE, xmax = FULL_DISK_EDGE,
    ymin = -FULL_DISK_EDGE, ymax = FULL_DISK_EDGE,
    crs = FULL_DISK_CRS
  )
}

# ----------------------------------------------------------------------------
# Pixel selection
# ----------------------------------------------------------------------------

# Find the full-disk pixel nearest to each requested cell of the Australian
# grid. Every later step works on these pixels alone, which gives the same
# values as calculating the full disk first and projecting the result, with a
# fraction of the memory. The result holds the block of rows and columns to
# read from a file and the position of each pixel in that block.
nearest_pixels <- function(source_grid, target_grid, target_cells) {
  target_xy  <- terra::xyFromCell(target_grid, target_cells)
  source_xy  <- terra::project(target_xy, from = terra::crs(target_grid), to = terra::crs(source_grid))
  cells      <- terra::cellFromXY(source_grid, source_xy)
  rows       <- terra::rowFromCell(source_grid, cells)
  cols       <- terra::colFromCell(source_grid, cells)
  row_limits <- range(rows, na.rm = TRUE)
  col_limits <- range(cols, na.rm = TRUE)
  n_cols     <- diff(col_limits) + 1

  list(
    first_row = row_limits[1],
    n_rows    = diff(row_limits) + 1,
    first_col = col_limits[1],
    n_cols    = n_cols,
    position  = (rows - row_limits[1]) * n_cols + (cols - col_limits[1]) + 1
  )
}

# Read the selected pixels of one layer. The argument variable names the
# NetCDF variable; leave it out for a GeoTIFF.
read_pixels <- function(file_path, pixels, variable = NULL) {
  if (is.null(variable)) {
    layer <- terra::rast(file_path)
  } else {
    layer <- terra::rast(file_path, subds = variable)
  }

  block <- terra::values(
    layer,
    mat   = FALSE,
    row   = pixels$first_row,
    nrows = pixels$n_rows,
    col   = pixels$first_col,
    ncols = pixels$n_cols
  )
  block[pixels$position]
}

# ----------------------------------------------------------------------------
# Retrieval
# ----------------------------------------------------------------------------

# Baseline LST (K) from the split-window algorithm for GOES-R, with the
# coefficients for a dry atmosphere in Table II of Yu et al. (2012,
# https://doi.org/10.1109/TGRS.2011.2162338). Eq. (2) of the Himawari-ANU
# paper prints the first daytime coefficient as 30.022546; the source and all
# versions of the collection have 35.022546. Inputs are the brightness
# temperatures of AHI bands 14 (11.2 um) and 15 (12.4 um) in K, the mean
# emissivity of the two bands, and the view and solar zenith angles in
# degrees. Day and night have separate coefficients.
split_window_lst <- function(bt_11um, bt_12um, emissivity, view_angle, solar_angle) {
  bt_difference <- bt_11um - bt_12um
  path_term     <- 1 / cos(pi * view_angle / 180) - 1

  lst_day   <- 35.022546 + 1.018212 * bt_11um + -39.387858 * emissivity +
    (1.263787 + 0.609744 * path_term) * bt_difference
  lst_night <- 36.160667 + 1.012895 * bt_11um + -38.909505 * emissivity +
    (1.022203 + 0.669541 * path_term) * bt_difference

  lst <- ifelse(solar_angle > DAYTIME_LIMIT, lst_night, lst_day)
  pmin(pmax(lst, LST_LIMITS[1]), LST_LIMITS[2])
}

# SZAC value (K): the systematic difference between the baseline and the MODIS
# LST at a given solar zenith angle. The coefficient (K) was fitted per pixel
# to the best-quality MODIS LST of 2016-2020.
szac_value <- function(szac_coefficient, solar_angle) {
  szac_coefficient * log(cos(solar_angle * pi / 180) + 1)
}

# Calibrated LST: the baseline minus the SZAC value by day, and the baseline
# itself by night.
apply_szac <- function(baseline, szac_coefficient, solar_angle) {
  daytime <- solar_angle <= DAYTIME_LIMIT
  ifelse(daytime, baseline - szac_value(szac_coefficient, solar_angle), baseline)
}

# ----------------------------------------------------------------------------
# Ancillary data
# ----------------------------------------------------------------------------

# Read what stays the same for a whole month: the SZAC coefficient, which also
# marks the land pixels, the view angles and the mean emissivity of the bands
# at 11 and 12 um. Pixels without an emissivity value take 1.
prepare_ancillary <- function(ancillary_dir, date) {
  grid        <- australia_grid()
  coefficient <- terra::values(terra::rast(file.path(ancillary_dir, "SZAC_v1.4.1_log_2km_1to99percentile.tif")), mat = FALSE)
  land_cells  <- which(!is.na(coefficient))
  pixels      <- nearest_pixels(full_disk_grid(), grid, land_cells)

  view_file   <- file.path(ancillary_dir, "20150127000000-P1S-ABOM_GEOM_SENSOR-PRJ_GEOS141_2000-HIMAWARI8-AHI.nc")
  view_angle  <- read_pixels(view_file, pixels, "sensor_zenith_angle")
  view_angle[which(view_angle < 0)] <- NA

  emissivity  <- lapply(c("11um", "12um"), function(band) {
    file_name <- paste0("global_emis_", band, "_monthly_2003-2016_", format(date, "%m"), ".tif")
    values    <- read_pixels(file.path(ancillary_dir, "UW_baseline_fit_emis", "update2021", band, file_name), pixels)
    ifelse(is.na(values), 1, values)
  })

  list(
    grid             = grid,
    land_cells       = land_cells,
    pixels           = pixels,
    szac_coefficient = coefficient[land_cells],
    view_angle       = view_angle,
    emissivity       = 0.5 * (emissivity[[1]] + emissivity[[2]])
  )
}

# ----------------------------------------------------------------------------
# One time step
# ----------------------------------------------------------------------------

# Retrieve one time step for the land pixels of Australia. Returns a data
# frame with the solar zenith angle, the SZAC value (0 at night), the baseline
# and the calibrated LST; the last two are masked for clouds (cma = 1).
retrieve_time_step <- function(inputs, ancillary) {
  bt_11um     <- read_pixels(inputs[["band14"]], ancillary$pixels, "channel_0014_brightness_temperature")
  bt_12um     <- read_pixels(inputs[["band15"]], ancillary$pixels, "channel_0015_brightness_temperature")
  solar_angle <- read_pixels(inputs[["solar_angles"]], ancillary$pixels, "solar_zenith_angle")

  # The cloud mask has its own grid, a few metres off that of the observations.
  mask_layer  <- terra::rast(inputs[["cloud_mask"]], subds = "cma")
  mask_pixels <- nearest_pixels(mask_layer, ancillary$grid, ancillary$land_cells)
  cloudy      <- read_pixels(inputs[["cloud_mask"]], mask_pixels, "cma") %in% 1

  baseline    <- split_window_lst(bt_11um, bt_12um, ancillary$emissivity, ancillary$view_angle, solar_angle)
  calibrated  <- apply_szac(baseline, ancillary$szac_coefficient, solar_angle)
  szac        <- ifelse(solar_angle <= DAYTIME_LIMIT, szac_value(ancillary$szac_coefficient, solar_angle), 0)

  baseline[cloudy]   <- NA
  calibrated[cloudy] <- NA

  data.frame(solar_angle = solar_angle, szac = szac, baseline = baseline, calibrated = calibrated)
}

# Put a vector of land pixels back on the Australian grid.
to_australia_grid <- function(land_values, ancillary) {
  layer         <- ancillary$grid
  grid_values   <- rep(NA_real_, terra::ncell(layer))
  grid_values[ancillary$land_cells] <- land_values
  terra::values(layer) <- grid_values
  layer
}

# Name the LST image of one time step as in the published collection.
lst_file_name <- function(time_utc) {
  paste0(format(time_utc, "%Y%m%d%H%M00", tz = "UTC"), "_AHI_ANU_LSTv", LST_VERSION, "_AusSubset.tif")
}

# Write one LST image (K) as a compressed GeoTIFF in single precision.
write_lst <- function(layer, file_path, time_utc) {
  names(layer)        <- "LST"
  terra::units(layer) <- "K"
  terra::time(layer)  <- time_utc

  # The image gets its final name when it is complete, so that a stopped run
  # leaves no broken image behind.
  partial_file <- sub("[.]tif$", ".part.tif", file_path)
  terra::writeRaster(layer, partial_file, overwrite = TRUE, datatype = "FLT4S", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))
  invisible(file.rename(partial_file, file_path))
}
