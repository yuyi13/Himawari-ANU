#!/usr/bin/env Rscript
# Script: step2.1_match_modis_hours.R
# Objective: Match the hourly calibrated LST with all MODIS LST of Terra and Aqua within 30 minutes of the overpass.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Himawari-ANU LST version 1.4.1 and the MODIS mosaics of pipeline/calibration/step1.1_mosaic_modis_lst.R; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/hourly_comparison/{ANUcalib,MOD11A1,MYD11A1}/<year>/<month>/<day>/
# Usage: Rscript scripts/analysis/step2.1_match_modis_hours.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

name_list <- c("MOD11A1", "MYD11A1")
Dates <- seq(as.Date("2016-01-01"), as.Date("2022-12-31"), by = "day")

# Input folders and output folder.
path2anu <- "/g/data/lr26/Himawari-AHI_LST_ANU/" # ANU_v1.4.1
path2modis <- "/g/data/dt1/SatelliteLST/MODIS_LST/"
outpath <- "/g/data/dt1/SatelliteLST/hourly_comparison/"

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
    path2lst <- paste0(path2modis, name_list[m], format(Dates[k], "/LST/%Y/"))
    path2time <- paste0(path2modis, name_list[m], format(Dates[k], "/Time/%Y/"))

    # Files of this day.
    lst <- paste0(path2lst, format(Dates[k], "%Y%m%d_"), name_list[m], "_LST_AusSubset.tif")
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
    outpath_anu <- paste0(outpath, "ANUcalib/", format(Dates[k], "%Y/%m/%d/"))
    if (!dir.exists(outpath_anu)) {
      dir.create(outpath_anu, recursive = TRUE)
    }

    outpath_mod <- paste0(outpath, name_list[m], "/", format(Dates[k], "%Y/%m/%d/"))
    if (!dir.exists(outpath_mod)) {
      dir.create(outpath_mod, recursive = TRUE)
    }

    for (t in time_range) {
      # Calibrated LST of this hour.
      anu_lst <- paste0(path2anu, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.4.1_AusSubset.tif")

      if (file.exists(anu_lst)) {
        anu_lst <- raster(anu_lst)

        # Pixels that MODIS saw within 30 minutes of this hour.
        selected_time <- modtime
        selected_time[selected_time < t - 0.5 | selected_time > t + 0.5] <- NA

        # Keep the same pixels in both images.
        anu_lst <- mask(anu_lst, selected_time)
        mod_lst <- mask(rst_lst, selected_time)
      } else {
        anu_lst <- tem
        mod_lst <- tem
      }

      # Write the images of this hour.
      writeRaster(anu_lst, paste0(outpath, "ANUcalib/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_AHI_ANU_LSTv1.4.1_AusSubset.tif"), overwrite = TRUE)
      writeRaster(mod_lst, paste0(
        outpath, name_list[m], "/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_",
        name_list[m], "_LST_AusSubset.tif"
      ), overwrite = TRUE)
    }
  }
}
