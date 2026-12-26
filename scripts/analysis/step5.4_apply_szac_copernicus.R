#!/usr/bin/env Rscript
# Script: step5.4_apply_szac_copernicus.R
# Objective: Apply the coefficients of step 5.3 to the hourly Copernicus LST by day.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Coefficients of step 5.3, Copernicus LST (version 1.2.1) and solar zenith angle of step 3.3; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/processed/Copernicus_SZAC/<year>/<month>/<day>/
# Usage: Rscript scripts/analysis/step5.4_apply_szac_copernicus.R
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

# Hourly time steps of 2016 to 2020.
TOIs <- seq(as.POSIXct("2016-01-01 00:00:00"), as.POSIXct("2020-12-31 23:00:00"), by = "hour")

# Coefficients, input folders and output folder.
szac_coeff <- raster("/datasets/work/d61-af-soilmoisture/work/himawari/Copernicus_ZAC/Brent/SZAC_Copernicus_log_par1_2km_1to99percentile.tif")

copernicus_path <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/Copernicus/AusSubset/"
sza_path <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/Himawari_SZA/"
output_path <- "/datasets/work/d61-af-soilmoisture/work/himawari/processed/Copernicus_SZAC/"

if (!dir.exists(output_path)) {
  dir.create(output_path, recursive = TRUE)
}

# One worker per hour.
foreach(k = seq_along(TOIs), .combine = cbind, .packages = c("terra", "raster")) %dopar% {
  # Resample Copernicus to 2 km.
  cop_rst <- raster(paste0(copernicus_path, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H"), "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff"))
  cop_rst <- projectRaster(cop_rst, szac_coeff, method = "ngb")

  # SZAC value of the hour; pixels with a solar zenith angle of more than 85 degrees get none.
  sza_rst <- raster(paste0(sza_path, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H"), "00_Himawari_SolarZenithAngle_AusSubset.tif"))
  sza_rst[sza_rst > 85] <- NA # only retain the data with solar zenith angle less than 85 degrees (daytime)
  szac_rst <- szac_coeff * log(cos(sza_rst * pi / 180) + 1)

  # Subtract the SZAC value and write the image.
  cop_calib <- cop_rst - szac_rst

  output <- paste0(output_path, format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(output)) {
    dir.create(output, recursive = TRUE)
  }

  writeRaster(cop_calib, paste0(output_path, format(TOIs[k], "%Y/%m/%d/%Y%m%d%H"), "00_C_GLS_GEO_LSTv1.2.1_SZAC_AusSubset.tif"), overwrite = TRUE)
}
