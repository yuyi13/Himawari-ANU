#!/usr/bin/env Rscript
# Script: step3.4_match_viirs_lst.R
# Objective: Match the VIIRS LST and its view zenith angle with the hours of Himawari-8, for the directionality analysis.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: VNP21A1D LST, view time and view zenith angle mosaics; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/hourly_comparison/VIIRS/{LST,VZA}/<year>/<month>/<day>/, one image per hour from 03 to 07 UTC
# Usage: Rscript scripts/analysis/step3.4_match_viirs_lst.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(48)
print(cl)
registerDoParallel(cl)

Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

# Input folders and output folder.
path2vii <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/VIIRS/"
outpath <- "/datasets/work/d61-af-soilmoisture/work/himawari/hourly_comparison/"

# Grid of the Himawari products over Australia (0.02 degrees).
tem <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# Longitude of each grid cell, needed to convert local solar time to UTC.
lon_mtx <- matrix(NA, nrow = 1750, ncol = 2100)
for (ll in seq_len(ncol(lon_mtx))) {
  lon_mtx[, ll] <- 112.01 + 0.02 * (ll - 1)
}
lon_rst <- raster(lon_mtx, xmn = 112, xmx = 154, ymn = -45, ymx = -10, crs = PROJ_LATLON)

# UTC hours of the VIIRS overpass over Australia.
time_range <- 3:7

# One worker per day.
foreach(k = seq_along(Dates), .packages = c("raster")) %dopar% {
  # Folders of the daily LST and view time.
  path2lst <- paste0(path2vii, format(Dates[k], "LST/%Y/"))
  path2time <- paste0(path2vii, format(Dates[k], "Time/%Y/"))
  path2vza <- paste0(path2vii, format(Dates[k], "VZA/%Y/"))

  # Files of this day.
  lst <- paste0(path2lst, format(Dates[k], "%Y%m%d_"), "VNP21A1D_LST_AusSubset.tif")
  time <- paste0(path2time, format(Dates[k], "%Y%m%d_"), "VNP21A1D_Time_AusSubset.tif")
  vza <- paste0(path2vza, format(Dates[k], "%Y%m%d_"), "VNP21A1D_VZA_AusSubset.tif")

  if (file.exists(lst)) {
    # Read the images and put them on the 0.02 degree grid (nearest neighbour).
    rst_lst <- raster(lst)
    rst_time <- raster(time)
    rst_vza <- raster(vza)

    rst_lst <- projectRaster(rst_lst, tem, method = "ngb")
    rst_time <- projectRaster(rst_time, tem, method = "ngb")
    rst_vza <- projectRaster(rst_vza, tem, method = "ngb")

    # Convert the view time from local solar time to UTC.
    viitime <- rst_time - lon_rst / 15
  } else {
    rst_lst <- tem
    viitime <- tem
    rst_vza <- tem
  }
  # Output folders of this day.
  outpath_lst <- paste0(outpath, "VIIRS/LST/", format(Dates[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_lst)) {
    dir.create(outpath_lst, recursive = TRUE)
  }

  outpath_vza <- paste0(outpath, "VIIRS/VZA/", format(Dates[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_vza)) {
    dir.create(outpath_vza, recursive = TRUE)
  }

  for (t in time_range) {
    # Pixels that VIIRS saw within 30 minutes of this hour.
    selected_time <- viitime
    selected_time[selected_time < t - 0.5 | selected_time > t + 0.5] <- NA

    # Keep these pixels in both images.
    vii_lst <- mask(rst_lst, selected_time)
    vii_vza <- mask(rst_vza, selected_time)

    # Write the images of this hour.
    writeRaster(vii_lst, paste0(outpath, "VIIRS/LST/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_VNP21A1D_LST_AusSubset.tif"), overwrite = TRUE)
    writeRaster(vii_vza, paste0(outpath, "VIIRS/VZA/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_VNP21A1D_VZA_AusSubset.tif"), overwrite = TRUE)
  }
}
