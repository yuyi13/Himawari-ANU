#!/usr/bin/env Rscript
# Script: step2.1_match_himawari_modis.R
# Objective: Match the hourly Himawari-8 baseline LST and solar zenith angle with the best-quality MODIS LST within 30 minutes of the overpass.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), solar zenith angle of the full disk, and the outputs of steps 1.1 and 1.2; scripts/analysis/functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/processed/{ANU,MODIS,SZA}/<year>/<month>/<day>/, one image per hour from 00 to 08 UTC
# Usage: Rscript pipeline/calibration/step2.1_match_himawari_modis.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# Terra and Aqua share the file name of 04:00 UTC, so the Aqua image replaces the Terra image of
# that hour.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

name_list <- c("MOD11A1", "MYD11A1")
Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

# Input folders and output folder.
path2anu <- "/g/data/dt1/SatelliteLST/H8_LST_ANU_baseline/"
path2angle <- "/g/data/ra22/satellite-products/arc/obs/himawari-ahi/fldk/latest/"
path2data <- "/g/data/dt1/SatelliteLST/MODIS_LST/"
outpath <- "/scratch/os22/yy4778/MODIS_data/processed/"

# Grid of the Himawari products over Australia (0.02 degrees).
tem <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# Longitude of each grid cell, needed to convert local solar time to UTC.
lon_mtx <- matrix(NA, nrow = 1750, ncol = 2100)
for (ll in seq_len(ncol(lon_mtx))) {
  lon_mtx[, ll] <- 112.01 + 0.02 * (ll - 1)
}
lon_rst <- raster(lon_mtx, xmn = 112, xmx = 154, ymn = -45, ymx = -10, crs = PROJ_LATLON)

for (m in 1:2) {
  # UTC hours of the daytime overpass over Australia: 00 to 04 for Terra, 04 to 08 for Aqua.
  if (m == 1) {
    time_range <- 0:4
  } else {
    time_range <- 4:8
  }

  print(paste0("start to do the ", name_list[m], " data"))

  # One worker per day.
  foreach(k = seq_along(Dates), .packages = c("raster")) %dopar% {
    # Folders of the daily LST and view time.
    path2lst_qc <- paste0(path2data, name_list[m], format(Dates[k], "/QualityControled_LST/%Y/"))
    path2time <- paste0(path2data, name_list[m], format(Dates[k], "/Time/%Y/"))

    # Files of this day.
    lst <- paste0(path2lst_qc, format(Dates[k], "%Y%m%d_"), name_list[m], "_QualityControled_LST_AusSubset.tif")
    time <- paste0(path2time, format(Dates[k], "%Y%m%d_"), name_list[m], "_Time_AusSubset.tif")

    if (file.exists(lst)) {
      # Read the images and put them on the 0.02 degree grid (nearest neighbour).
      rst_lst <- raster(lst)
      rst_time <- raster(time)
      rst_time <- mask(rst_time, rst_lst)

      rst_lst <- projectRaster(rst_lst, tem, method = "ngb")
      rst_time <- projectRaster(rst_time, tem, method = "ngb")

      # Convert the view time from local solar time to UTC.
      modtime <- rst_time - lon_rst / 15
    } else {
      rst_lst <- tem
      modtime <- tem
    }
    # Output folders of this day.
    outpath_anu <- paste0(outpath, "ANU/", format(Dates[k], "%Y/%m/%d/"))
    if (!dir.exists(outpath_anu)) {
      dir.create(outpath_anu, recursive = TRUE)
    }

    outpath_mod <- paste0(outpath, "MODIS/", format(Dates[k], "%Y/%m/%d/"))
    if (!dir.exists(outpath_mod)) {
      dir.create(outpath_mod, recursive = TRUE)
    }

    outpath_sza <- paste0(outpath, "SZA/", format(Dates[k], "%Y/%m/%d/"))
    if (!dir.exists(outpath_sza)) {
      dir.create(outpath_sza, recursive = TRUE)
    }

    for (t in time_range) {
      # Baseline LST of this hour.
      anu_lst <- paste0(path2anu, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.0_AusSubset.tif")

      # Solar zenith angle of this hour.
      zenith_angle <- paste0(
        path2angle, format(Dates[k], "%Y/%m/%d/0"), t, "00/",
        format(Dates[k], "%Y%m%d0"), t, "0000-P1S-ABOM_GEOM_SOLAR-PRJ_GEOS141_2000-HIMAWARI8-AHI.nc"
      )

      if (file.exists(anu_lst) & file.exists(zenith_angle)) {
        anu_lst <- raster(anu_lst)
        zen_ang <- raster(zenith_angle, varname = "solar_zenith_angle")
        zen_ang <- projectRaster(zen_ang, tem, method = "ngb")

        # Pixels that MODIS saw within 30 minutes of this hour.
        selected_time <- modtime
        selected_time[selected_time < t - 0.5 | selected_time > t + 0.5] <- NA

        # Keep the same pixels in the three images.
        anu_lst <- mask(anu_lst, selected_time)
        mod_lst <- mask(rst_lst, selected_time)
        zen_ang <- mask(zen_ang, selected_time)
      } else {
        anu_lst <- tem
        mod_lst <- tem
        zen_ang <- tem
      }

      # Write the images of this hour.
      writeRaster(anu_lst, paste0(outpath, "ANU/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_AHI_ANU_LSTv1.0_AusSubset.tif"), overwrite = TRUE)
      writeRaster(mod_lst, paste0(outpath, "MODIS/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_MODIS_LST_AusSubset.tif"), overwrite = TRUE)
      writeRaster(zen_ang, paste0(outpath, "SZA/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_Himawari_SolarZenithAngle_AusSubset.tif"), overwrite = TRUE)
    }
  }
}
