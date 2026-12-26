#!/usr/bin/env Rscript
# Script: step3.2_resample_copernicus.R
# Objective: Resample the hourly Copernicus LST from its 4.5 km pixels to the 2 km grid of the other products.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: Unknown
# Inputs: Copernicus Global Land Service hourly LST (version 1.2.1) over Australia; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/Copernicus/AusSubset_2km/<year>/<month>/<day>/
# Usage: Rscript scripts/analysis/step3.2_resample_copernicus.R
# Dependencies: R packages terra, raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(terra)
library(foreach)
library(doParallel)

cl <- makeCluster(48)
print(cl)
registerDoParallel(cl)

# Hourly time steps of 2016 to 2020.
TOIs <- seq(as.POSIXct("2016-01-01 00:00:00"), as.POSIXct("2020-12-31 23:00:00"), by = "hour")

# Input folder and output folder.
copernicus_path <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/Copernicus/AusSubset/"
output_path <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/Copernicus/AusSubset_2km/"

# Grid of the Himawari products over Australia (0.02 degrees).
aus_template <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

if (!dir.exists(output_path)) {
  dir.create(output_path, recursive = TRUE)
}

# One worker per hour.
foreach(k = seq_along(TOIs), .combine = cbind, .packages = c("terra", "raster")) %dopar% {
  cop_rst <- raster(paste0(copernicus_path, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H"), "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff"))
  cop_rst <- projectRaster(cop_rst, aus_template, method = "ngb")

  output <- paste0(output_path, format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(output)) {
    dir.create(output, recursive = TRUE)
  }

  writeRaster(cop_rst, paste0(output_path, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H"), "00_C_GLS_GEO_LSTv1.2.1_resampled_2km_AusSubset.tif"), overwrite = TRUE)
}
