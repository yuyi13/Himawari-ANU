#!/usr/bin/env Rscript
# Script: step2.5_subtract_viirs.R
# Objective: Calculate the hourly differences of the four Himawari-8 LST products from the VIIRS LST.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), Himawari-ANU LST version 1.4.1, Chiba and Copernicus LST, and the matched VIIRS LST of step 2.2; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/hourly_comparison/Diff/{ANU,ANUcalib,Chiba,Copernicus}-VIIRS/, one image per hour
# Usage: Rscript scripts/analysis/step2.5_subtract_viirs.R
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
path2anucalib <- "/g/data/lr26/Himawari-AHI_LST_ANU/"
path2viirs <- "/g/data/dt1/SatelliteLST/hourly_comparison/VIIRS/"
out_path <- "/g/data/dt1/SatelliteLST/hourly_comparison/Diff/"

# Output folders.
if (!dir.exists(paste0(out_path, "ANU-VIIRS"))) {
  dir.create(paste0(out_path, "ANU-VIIRS"))
}
if (!dir.exists(paste0(out_path, "ANUcalib-VIIRS"))) {
  dir.create(paste0(out_path, "ANUcalib-VIIRS"))
}
if (!dir.exists(paste0(out_path, "Chiba-VIIRS"))) {
  dir.create(paste0(out_path, "Chiba-VIIRS"))
}
if (!dir.exists(paste0(out_path, "Copernicus-VIIRS"))) {
  dir.create(paste0(out_path, "Copernicus-VIIRS"))
}

aus_template <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# Comparison period (2016 to 2020).
Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

print("Start preparing data for 2016 - 2020")

# UTC hours of the VIIRS overpass over Australia.
time_range <- 3:7

# One worker per day.
foreach(k = seq_along(Dates), .packages = c("raster")) %dopar% {
  for (t in time_range) {
    anu_lst <- paste0(path2satelliteLST, "H8_LST_ANU_baseline/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.0_AusSubset.tif")
    chiba_lst <- paste0(path2satelliteLST, "H8_LST_Chiba/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_AHI_Chiba_LSTv0_AusSubset.tif")
    cop_lst <- paste0(path2satelliteLST, "Copernicus_LST_AUS/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff")
    anu_calib_lst <- paste0(path2anucalib, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.4.1_AusSubset.tif")
    vii_lst <- paste0(path2viirs, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_VNP21A1D_LST_AusSubset.tif")

    if (file.exists(anu_lst) & file.exists(chiba_lst) & file.exists(cop_lst) & file.exists(anu_calib_lst) & file.exists(vii_lst)) {
      # The baseline and the calibrated LST had no cloud mask of their own, so they take the mask of
      # Chiba. Copernicus has pixels of about 4.5 km and is resampled to 2 km.
      anu_lst <- raster(anu_lst)
      chiba_lst <- raster(chiba_lst)
      anu_lst <- mask(anu_lst, chiba_lst)
      cop_lst <- raster(cop_lst) * 0.01 + 273.15
      cop_lst <- projectRaster(cop_lst, aus_template, method = "ngb")
      anu_calib_lst <- raster(anu_calib_lst)
      anu_calib_lst <- mask(anu_calib_lst, chiba_lst)
      vii_lst <- raster(vii_lst)

      anu_minus_vii <- anu_lst - vii_lst
      chiba_minus_vii <- chiba_lst - vii_lst
      cop_minus_vii <- cop_lst - vii_lst
      anu_calib_minus_vii <- anu_calib_lst - vii_lst

      # Differences of more than 10 K are left out as outliers.
      anu_minus_vii[anu_minus_vii < -10 | anu_minus_vii > 10] <- NA
      chiba_minus_vii[chiba_minus_vii < -10 | chiba_minus_vii > 10] <- NA
      cop_minus_vii[cop_minus_vii < -10 | cop_minus_vii > 10] <- NA
      anu_calib_minus_vii[anu_calib_minus_vii < -10 | anu_calib_minus_vii > 10] <- NA

      writeRaster(anu_minus_vii, paste0(out_path, "ANU-VIIRS/", format(Dates[k], "%Y%m%d0"), t, "00_ANU_minus_VIIRS.tif"), overwrite = TRUE)
      writeRaster(chiba_minus_vii, paste0(out_path, "Chiba-VIIRS/", format(Dates[k], "%Y%m%d0"), t, "00_Chiba_minus_VIIRS.tif"), overwrite = TRUE)
      writeRaster(cop_minus_vii, paste0(out_path, "Copernicus-VIIRS/", format(Dates[k], "%Y%m%d0"), t, "00_Copernicus_minus_VIIRS.tif"), overwrite = TRUE)
      writeRaster(anu_calib_minus_vii, paste0(out_path, "ANUcalib-VIIRS/", format(Dates[k], "%Y%m%d0"), t, "00_ANUcalib_minus_VIIRS.tif"), overwrite = TRUE)
    }
  }
}

print("finish tasks.")
