#!/usr/bin/env Rscript
# Script: step2.3_subtract_best_modis.R
# Objective: Calculate the hourly differences of the baseline and the calibrated LST from the best-quality MODIS LST that served the calibration.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), Himawari-ANU LST version 1.4.1 and <store>/processed/MODIS/ of pipeline/calibration/step2.1_match_himawari_modis.R; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/hourly_comparison/Diff/{ANU,ANUcalib}-MODISbest/, one image per hour
# Usage: Rscript scripts/analysis/step2.3_subtract_best_modis.R
# Dependencies: R packages terra, raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(terra)
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

# Input folders and output folder.
path2satelliteLST <- "/g/data/dt1/SatelliteLST/"
processed_path <- "/scratch/os22/yy4778/MODIS_data/processed/"
path2anucalib <- "/g/data/lr26/Himawari-AHI_LST_ANU/"
out_path <- "/g/data/dt1/SatelliteLST/hourly_comparison/Diff/"

if (!dir.exists(paste0(out_path, "ANU-MODISbest"))) {
  dir.create(paste0(out_path, "ANU-MODISbest"))
}
if (!dir.exists(paste0(out_path, "ANUcalib-MODISbest"))) {
  dir.create(paste0(out_path, "ANUcalib-MODISbest"))
}

aus_template <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# Calibration period (2016 to 2020) and UTC hours with a daytime overpass.
Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")
time_range <- 0:8

print("Start preparing data for 2016 - 2020")

# One worker per day.
foreach(k = seq_along(Dates), .packages = c("raster")) %dopar% {
  for (t in time_range) {
    anu_lst <- paste0(path2satelliteLST, "H8_LST_ANU_baseline/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.0_AusSubset.tif")
    anu_calib_lst <- paste0(path2anucalib, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.4.1_AusSubset.tif")
    mod_lst <- paste0(processed_path, "MODIS/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_MODIS_LST_AusSubset.tif")

    if (file.exists(anu_lst) & file.exists(anu_calib_lst) & file.exists(mod_lst)) {
      anu_lst <- raster(anu_lst)
      anu_calib_lst <- raster(anu_calib_lst)
      mod_lst <- raster(mod_lst)

      anu_minus_mod <- anu_lst - mod_lst
      anu_calib_minus_mod <- anu_calib_lst - mod_lst

      # Differences of more than 10 K are left out as outliers.
      anu_minus_mod[anu_minus_mod < -10 | anu_minus_mod > 10] <- NA
      anu_calib_minus_mod[anu_calib_minus_mod < -10 | anu_calib_minus_mod > 10] <- NA

      writeRaster(anu_minus_mod, paste0(out_path, "ANU-MODISbest/", format(Dates[k], "%Y%m%d0"), t, "00_ANU_minus_MODISbest.tif"), overwrite = TRUE)
      writeRaster(anu_calib_minus_mod, paste0(out_path, "ANUcalib-MODISbest/", format(Dates[k], "%Y%m%d0"), t, "00_ANUcalib_minus_MODISbest.tif"), overwrite = TRUE)
    }
  }
}
