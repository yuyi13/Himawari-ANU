#!/usr/bin/env Rscript
# Script: step3.3_prepare_solar_angles.R
# Objective: Project the hourly solar angles of the full disk to the Australian grid.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-02-11
# Inputs: Solar geometry files of the Himawari-8 observation archive; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/{SZA,SAA}/<year>/<month>/<day>/<date and hour>_Himawari_{SolarZenithAngle,SolarAzimuthAngle}_AusSubset.tif
# Usage: Rscript scripts/analysis/step3.3_prepare_solar_angles.R
# Dependencies: R packages raster, ncdf4, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The lines for the solar zenith angle are commented out, as in the last run, which added the
# azimuth angle. Later steps read both.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

# Hourly time steps of 2016 to 2020, in UTC.
TOIs <- seq(as.POSIXct("2016-01-01 00:00", tz = "GMT", format = "%Y-%m-%d %H:%M"),
  as.POSIXct("2020-12-31 23:00", tz = "GMT", format = "%Y-%m-%d %H:%M"),
  by = 3600
)

# Input folders and output folder.
path2angle <- "/g/data/ra22/satellite-products/arc/obs/himawari-ahi/fldk/latest/"
outpath <- "/scratch/os22/yy4778/"

# Grid of the Himawari products over Australia (0.02 degrees).
tem <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# One worker per hour.
foreach(k = seq_along(TOIs), .packages = c("raster", "ncdf4")) %dopar% {
  # Output folders of this day.
  outpath_sza <- paste0(outpath, "SZA/", format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_sza)) {
    dir.create(outpath_sza, recursive = TRUE)
  }

  outpath_saa <- paste0(outpath, "SAA/", format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_saa)) {
    dir.create(outpath_saa, recursive = TRUE)
  }

  # Solar geometry file of this hour. An hour without a file gets an empty image.
  solar_angle <- paste0(path2angle, format(TOIs[k], "%Y/%m/%d/%H%M/%Y%m%d%H%M"), "00-P1S-ABOM_GEOM_SOLAR-PRJ_GEOS141_2000-HIMAWARI8-AHI.nc")

  if (file.exists(solar_angle)) {
    # sza = raster(solar_angle, varname='solar_zenith_angle')
    # sza = projectRaster(sza, tem, method='ngb')

    saa <- raster(solar_angle, varname = "solar_azimuth_angle")
    saa <- projectRaster(saa, tem, method = "ngb")
  } else {
    # sza = tem
    saa <- tem
  }

  # Write the images of this hour.
  # writeRaster(sza, paste0(outpath, 'SZA/', format(TOIs[k], '%Y/%m/%d/%Y%m%d%H%M_Himawari_SolarZenithAngle_AusSubset.tif')), overwrite=TRUE)
  writeRaster(saa, paste0(outpath, "SAA/", format(TOIs[k], "%Y/%m/%d/%Y%m%d%H%M_Himawari_SolarAzimuthAngle_AusSubset.tif")), overwrite = TRUE)
}
