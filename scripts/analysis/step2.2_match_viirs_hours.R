#!/usr/bin/env Rscript
# Script: step2.2_match_viirs_hours.R
# Objective: Match the hourly Chiba and Copernicus LST with the VIIRS LST within 30 minutes of the overpass.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: VNP21A1D LST and view time mosaics, Chiba LST and Copernicus LST; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/hourly_comparison/{VIIRS,Chiba,Copernicus}/<year>/<month>/<day>/
# Usage: Rscript scripts/analysis/step2.2_match_viirs_hours.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

# Input folders and output folder.
path2vii <- "/g/data/dt1/SatelliteLST/VIIRS_LST/"
path2cop <- "/g/data/dt1/SatelliteLST/Copernicus_LST_AUS/"
path2chiba <- "/g/data/dt1/SatelliteLST/H8_LST_Chiba/"
outpath <- "/g/data/dt1/SatelliteLST/hourly_comparison/"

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
  path2lst <- paste0(path2vii, format(Dates[k], "/LST/%Y/"))
  path2time <- paste0(path2vii, format(Dates[k], "/Time/%Y/"))

  # Files of this day.
  lst <- paste0(path2lst, format(Dates[k], "%Y%m%d_"), "VNP21A1D_LST_AusSubset.tif")
  time <- paste0(path2time, format(Dates[k], "%Y%m%d_"), "VNP21A1D_Time_AusSubset.tif")

  if (file.exists(lst)) {
    # Read the images and put them on the 0.02 degree grid (nearest neighbour).
    rst_lst <- raster(lst)
    rst_time <- raster(time)
    rst_time <- mask(rst_time, rst_lst)

    rst_lst <- projectRaster(rst_lst, tem, method = "ngb")
    rst_time <- projectRaster(rst_time, tem, method = "ngb")

    # Convert the view time from local solar time to UTC.
    viitime <- rst_time - lon_rst / 15
  } else {
    rst_lst <- tem
    viitime <- tem
  }
  # Output folders of this day.
  outpath_vii <- paste0(outpath, "VIIRS/", format(Dates[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_vii)) {
    dir.create(outpath_vii, recursive = TRUE)
  }

  outpath_chiba <- paste0(outpath, "Chiba/", format(Dates[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_chiba)) {
    dir.create(outpath_chiba, recursive = TRUE)
  }

  outpath_cop <- paste0(outpath, "Copernicus/", format(Dates[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath_cop)) {
    dir.create(outpath_cop, recursive = TRUE)
  }

  for (t in time_range) {
    # Chiba and Copernicus LST of this hour.
    chiba_lst <- paste0(path2chiba, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_AHI_Chiba_LSTv0_AusSubset.tif")
    cop_lst <- paste0(path2cop, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff")

    if (file.exists(chiba_lst) & file.exists(cop_lst)) {
      # Copernicus is stored in 0.01 degrees Celsius on a coarser grid.
      chiba_lst <- raster(chiba_lst)
      cop_lst <- raster(cop_lst) * 0.01 + 273.15
      cop_lst <- projectRaster(cop_lst, tem, method = "ngb")

      # Pixels that VIIRS saw within 30 minutes of this hour.
      selected_time <- viitime
      selected_time[selected_time < t - 0.5 | selected_time > t + 0.5] <- NA

      # Keep the same pixels in the three images.
      chiba_lst <- mask(chiba_lst, selected_time)
      cop_lst <- mask(cop_lst, selected_time)
      vii_lst <- mask(rst_lst, selected_time)
    } else {
      chiba_lst <- tem
      cop_lst <- tem
      vii_lst <- tem
    }

    # Write the images of this hour.
    writeRaster(chiba_lst, paste0(outpath, "Chiba/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_AHI_Chiba_LSTv0_AusSubset.tif"), overwrite = TRUE)
    writeRaster(cop_lst, paste0(outpath, "Copernicus/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff"), overwrite = TRUE)
    writeRaster(vii_lst, paste0(outpath, "VIIRS/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_VNP21A1D_LST_AusSubset.tif"), overwrite = TRUE)
  }
}
