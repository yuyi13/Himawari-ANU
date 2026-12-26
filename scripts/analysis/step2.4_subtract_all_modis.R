#!/usr/bin/env Rscript
# Script: step2.4_subtract_all_modis.R
# Objective: Calculate the hourly differences of the four Himawari-8 LST products from all MODIS LST of Terra and of Aqua.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), Himawari-ANU LST version 1.4.1, Chiba and Copernicus LST, and the matched MODIS LST of step 2.1; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/hourly_comparison/Diff/{ANU,ANUcalib,Chiba,Copernicus}-{MOD11A1,MYD11A1}all/, one image per hour
# Usage: Rscript scripts/analysis/step2.4_subtract_all_modis.R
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
path2MODISall <- "/g/data/dt1/SatelliteLST/hourly_comparison/"
out_path <- "/g/data/dt1/SatelliteLST/hourly_comparison/Diff/"

# Output folders for Terra.
if (!dir.exists(paste0(out_path, "ANU-MOD11A1all"))) {
  dir.create(paste0(out_path, "ANU-MOD11A1all"))
}
if (!dir.exists(paste0(out_path, "ANUcalib-MOD11A1all"))) {
  dir.create(paste0(out_path, "ANUcalib-MOD11A1all"))
}
if (!dir.exists(paste0(out_path, "Chiba-MOD11A1all"))) {
  dir.create(paste0(out_path, "Chiba-MOD11A1all"))
}
if (!dir.exists(paste0(out_path, "Copernicus-MOD11A1all"))) {
  dir.create(paste0(out_path, "Copernicus-MOD11A1all"))
}

# Output folders for Aqua.
if (!dir.exists(paste0(out_path, "ANU-MYD11A1all"))) {
  dir.create(paste0(out_path, "ANU-MYD11A1all"))
}
if (!dir.exists(paste0(out_path, "ANUcalib-MYD11A1all"))) {
  dir.create(paste0(out_path, "ANUcalib-MYD11A1all"))
}
if (!dir.exists(paste0(out_path, "Chiba-MYD11A1all"))) {
  dir.create(paste0(out_path, "Chiba-MYD11A1all"))
}
if (!dir.exists(paste0(out_path, "Copernicus-MYD11A1all"))) {
  dir.create(paste0(out_path, "Copernicus-MYD11A1all"))
}

aus_template <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# Comparison period (2016 to 2020).
Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

name_list <- c("MOD11A1", "MYD11A1")

print("Start preparing data for 2016 - 2020")

for (m in 1:2) {
  # UTC hours of the daytime overpass over Australia: 00 to 04 for Terra, 04 to 08 for Aqua.
  if (m == 1) {
    time_range <- 0:4
  } else {
    time_range <- 4:8
  }

  # One worker per day.
  foreach(k = seq_along(Dates), .packages = c("raster")) %dopar% {
    for (t in time_range) {
      anu_lst <- paste0(path2satelliteLST, "H8_LST_ANU_baseline/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.0_AusSubset.tif")
      chiba_lst <- paste0(path2satelliteLST, "H8_LST_Chiba/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_AHI_Chiba_LSTv0_AusSubset.tif")
      cop_lst <- paste0(path2satelliteLST, "Copernicus_LST_AUS/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff")
      anu_calib_lst <- paste0(path2anucalib, format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "0000_AHI_ANU_LSTv1.4.1_AusSubset.tif")
      mod_lst <- paste0(path2MODISall, name_list[m], "/", format(Dates[k], "%Y/%m/%d/%Y%m%d0"), t, "00_", name_list[m], "_LST_AusSubset.tif")

      if (file.exists(anu_lst) & file.exists(chiba_lst) & file.exists(cop_lst) & file.exists(anu_calib_lst) & file.exists(mod_lst)) {
        # The baseline and the calibrated LST had no cloud mask of their own, so they take the mask
        # of Chiba. Copernicus has pixels of about 4.5 km and is resampled to 2 km.
        anu_lst <- raster(anu_lst)
        chiba_lst <- raster(chiba_lst)
        anu_lst <- mask(anu_lst, chiba_lst)
        cop_lst <- raster(cop_lst) * 0.01 + 273.15
        cop_lst <- projectRaster(cop_lst, aus_template, method = "ngb")
        anu_calib_lst <- raster(anu_calib_lst)
        anu_calib_lst <- mask(anu_calib_lst, chiba_lst)
        mod_lst <- raster(mod_lst)

        anu_minus_mod <- anu_lst - mod_lst
        chiba_minus_mod <- chiba_lst - mod_lst
        cop_minus_mod <- cop_lst - mod_lst
        anu_calib_minus_mod <- anu_calib_lst - mod_lst

        # Differences of more than 10 K are left out as outliers.
        anu_minus_mod[anu_minus_mod < -10 | anu_minus_mod > 10] <- NA
        chiba_minus_mod[chiba_minus_mod < -10 | chiba_minus_mod > 10] <- NA
        cop_minus_mod[cop_minus_mod < -10 | cop_minus_mod > 10] <- NA
        anu_calib_minus_mod[anu_calib_minus_mod < -10 | anu_calib_minus_mod > 10] <- NA

        writeRaster(anu_minus_mod, paste0(out_path, "ANU-", name_list[m], "all/", format(Dates[k], "%Y%m%d0"), t, "00_ANU_minus_", name_list[m], "all.tif"), overwrite = TRUE)
        writeRaster(chiba_minus_mod, paste0(out_path, "Chiba-", name_list[m], "all/", format(Dates[k], "%Y%m%d0"), t, "00_Chiba_minus_", name_list[m], "all.tif"), overwrite = TRUE)
        writeRaster(cop_minus_mod, paste0(out_path, "Copernicus-", name_list[m], "all/", format(Dates[k], "%Y%m%d0"), t, "00_Copernicus_minus_", name_list[m], "all.tif"), overwrite = TRUE)
        writeRaster(anu_calib_minus_mod, paste0(out_path, "ANUcalib-", name_list[m], "all/", format(Dates[k], "%Y%m%d0"), t, "00_ANUcalib_minus_", name_list[m], "all.tif"), overwrite = TRUE)
      }
    }
  }
}
