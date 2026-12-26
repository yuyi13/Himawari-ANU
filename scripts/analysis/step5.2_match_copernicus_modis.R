#!/usr/bin/env Rscript
# Script: step5.2_match_copernicus_modis.R
# Objective: Match the hourly Copernicus LST with the best-quality MODIS LST within 30 minutes of the overpass.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Copernicus Global Land Service hourly LST (version 1.2.1) and <store>/processed/MODIS/ of pipeline/calibration/step2.1_match_himawari_modis.R; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/processed/Copernicus/<year>/<month>/<day>/, one image per hour from 00 to 08 UTC
# Usage: Rscript scripts/analysis/step5.2_match_copernicus_modis.R
# Dependencies: R packages terra, raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(terra)
library(foreach)
library(doParallel)

cl <- makeCluster(40)
print(cl)
registerDoParallel(cl)

# Calibration period.
Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

# Input folders; the output goes beside the matched MODIS images.
processed_path <- "/datasets/work/d61-af-soilmoisture/work/himawari/processed/"
copernicus_path <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/Copernicus/AusSubset/"

# Grid of the Himawari products over Australia (0.02 degrees).
aus_template <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# UTC hours with a daytime overpass of Terra or Aqua.
time_range <- 0:8

# One worker per day.
foreach(k = seq_along(Dates), .combine = cbind, .packages = c("terra", "raster")) %dopar% {
  outpath <- paste0(processed_path, "Copernicus/", format(Dates[k], "%Y/%m/%d/"))
  if (!dir.exists(outpath)) {
    dir.create(outpath, recursive = TRUE)
  }

  for (j in seq_along(time_range)) {
    cop_lst <- paste0(copernicus_path, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), time_range[j], "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff")
    mod_lst <- paste0(processed_path, "MODIS/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), time_range[j], "00_MODIS_LST_AusSubset.tif")

    if (file.exists(cop_lst)) {
      # Resample Copernicus to 2 km and keep the pixels with a MODIS value.
      cop_rst <- raster(cop_lst)
      mod_rst <- raster(mod_lst)
      cop_rst <- projectRaster(cop_rst, aus_template, method = "ngb")
      cop_rst <- mask(cop_rst, mod_rst)

      writeRaster(cop_rst, paste0(processed_path, "Copernicus/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), time_range[j], "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tif"),
        overwrite = TRUE
      )
    } else {
      # An empty image keeps the hourly series complete.
      print(paste0("Copernicus file does not exist: ", cop_lst))
      writeRaster(aus_template, paste0(processed_path, "Copernicus/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), time_range[j], "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tif"),
        overwrite = TRUE
      )
    }
  }
}
