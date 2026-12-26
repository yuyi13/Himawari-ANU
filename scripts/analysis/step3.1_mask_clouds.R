#!/usr/bin/env Rscript
# Script: step3.1_mask_clouds.R
# Objective: Apply the cloud mask of the Chiba LST to the hourly baseline and calibrated LST.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), Himawari-ANU LST version 1.4.1 and Chiba LST of step 1.3; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/{ANU_baseline_masked,ANU_calib_masked}/<year>/<month>/<day>/
# Usage: Rscript scripts/analysis/step3.1_mask_clouds.R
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

# Input folders and output folders.
path2baseline <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/ANU_baseline/"
path2chiba <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/Chiba/AusSubset/"
path2calib <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/ANU_calib/"

outpath_base <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/ANU_baseline_masked/"
outpath_calib <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/ANU_calib_masked/"

# Hourly time steps of 2016 to 2020.
TOIs <- seq(as.POSIXct("2016-01-01 00:00:00"), as.POSIXct("2020-12-31 23:00:00"), by = "hour")

# One worker per hour.
foreach(k = seq_along(TOIs), .combine = cbind, .packages = c("terra", "raster")) %dopar% {
  baseline_lst <- raster(paste0(path2baseline, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H0000_AHI_ANU_LSTv1.0_AusSubset.tif")))
  chiba_lst <- raster(paste0(path2chiba, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H00_AHI_Chiba_LSTv0_AusSubset.tif")))
  calib_lst <- raster(paste0(path2calib, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H0000_AHI_ANU_LSTv1.4.1_AusSubset.tif")))

  # Chiba has no value under cloud, so its image is the mask.
  baseline_lst <- mask(baseline_lst, chiba_lst)
  calib_lst <- mask(calib_lst, chiba_lst)

  # Output folders of this day.
  outdir_base <- paste0(outpath_base, format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(outdir_base)) {
    dir.create(outdir_base, recursive = TRUE)
  }

  outdir_calib <- paste0(outpath_calib, format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(outdir_calib)) {
    dir.create(outdir_calib, recursive = TRUE)
  }

  # Write the images.
  writeRaster(baseline_lst, paste0(outdir_base, format(TOIs[k], "%Y%m%d%H0000_AHI_ANU_LSTv1.0_AusSubset.tif")), overwrite = TRUE)
  writeRaster(calib_lst, paste0(outdir_calib, format(TOIs[k], "%Y%m%d%H0000_AHI_ANU_LSTv1.4.1_AusSubset.tif")), overwrite = TRUE)
}
