#!/usr/bin/env Rscript
# Script: step1.2_mosaic_modis_quality.R
# Objective: Mosaic the MODIS LST tiles with their quality flags and keep the pixels whose LST error is at most 1 K.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: MOD11A1 and MYD11A1 (Collection 6) HDF tiles; scripts/analysis/functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/MODIS_LST/{MOD11A1,MYD11A1}/{QualityControled_LST,QC_flag}/<year>/<date>_<product>_{QualityControled_LST,QC}_AusSubset.tif
# Usage: Rscript pipeline/calibration/step1.2_mosaic_modis_quality.R
# Dependencies: R packages raster, gdalUtils, stringr, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(gdalUtils)
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

# Output grid: Australia at 0.01 degrees.
tem <- raster(extent(112, 154, -45, -10), res = 0.01, crs = PROJ_LATLON)

# Convert a quality flag to its bits (a helper to read the flags; the loop below does not call it).
# Source: https://www.r-bloggers.com/2012/12/modis-qc-bits/

number2binary <- function(number, noBits) {
  binary_vector <- rev(as.numeric(intToBits(number)))
  if (missing(noBits)) {
    return(binary_vector)
  } else {
    binary_vector[-(1:(length(binary_vector) - noBits))]
  }
}

name_list <- c("MOD11A1", "MYD11A1")

# Output folder.
outpath <- "/g/data/dt1/SatelliteLST/MODIS_LST/"

for (m in 1:2) {
  # Dates of the run for each satellite.
  if (m == 1) {
    Dates <- seq(as.Date("2015-01-01"), as.Date("2021-12-31"), by = "day")
  } else {
    Dates <- seq(as.Date("2015-01-01"), as.Date("2022-12-31"), by = "day")
  }

  # One worker per day.
  foreach(k = seq_along(Dates), .packages = c("raster", "gdalUtils", "stringr")) %dopar% {
    if (Dates[k] < as.Date("2019-11-01")) {
      # Tiles up to October 2019 come from the national archive.
      path2modis <- "/g/data/u39/public/data/modis/lpdaac-tiles-c6/"

      DOI <- paste0(path2modis, name_list[m], ".006/", format(Dates[k], "%Y.%m.%d/"))
      print(DOI)
      fl <- list.files(DOI, full.names = TRUE, pattern = ".hdf$")
    } else {
      # Later tiles were downloaded for the project.
      path2modis <- paste0("/scratch/os22/yy4778/MODIS_data/", name_list[m])

      DOI <- paste0(name_list[m], format(Dates[k], ".A%Y%j.h"))
      print(DOI)
      fl <- list.files(path2modis, pattern = DOI, full.names = TRUE)
    }

    # Output folders of this year.
    output_lst_qc <- paste0(outpath, name_list[m], format(Dates[k], "/QualityControled_LST/%Y/"))
    if (!dir.exists(output_lst_qc)) {
      dir.create(output_lst_qc, recursive = TRUE)
    }

    output_qc <- paste0(outpath, name_list[m], format(Dates[k], "/QC_flag/%Y/"))
    if (!dir.exists(output_qc)) {
      dir.create(output_qc, recursive = TRUE)
    }

    # Read the daytime LST (layer 1) and its quality flag (layer 2) of every tile.
    if (length(fl) > 0) {
      lst_list <- c()
      qc_list <- c()
      for (i in seq_along(fl)) {
        print(i)
        lst <- try(raster(get_subdatasets(fl[i])[1]))
        qc <- try(raster(get_subdatasets(fl[i])[2]))
        lst_list <- c(lst_list, lst)
        qc_list <- c(qc_list, qc)
      }

      # Mosaic the tiles in two halves.
      half1 <- lst_list[1:10]
      half1$fun <- "mean"
      aus_lst1 <- do.call(mosaic, half1)
      half2 <- lst_list[11:length(lst_list)]
      half2$fun <- "mean"
      aus_lst2 <- do.call(mosaic, half2)

      qc1 <- qc_list[1:10]
      qc1$fun <- "mean"
      aus_qc1 <- do.call(mosaic, qc1)
      qc2 <- qc_list[11:length(qc_list)]
      qc2$fun <- "mean"
      aus_qc2 <- do.call(mosaic, qc2)

      # Apply the scale factor of LST (0.02 K).
      ll <- mosaic(aus_lst1, aus_lst2, fun = "mean")
      ll <- ll * 0.02
      qq <- mosaic(aus_qc1, aus_qc2, fun = "mean")

      # Keep the flags with an LST error of at most 1 K (bits 7 and 6 are 00):
      # 0 (00000000) LST produced, good quality, good data, emissivity error <= 0.01
      # 5 (00000101) LST produced, other quality, other data quality, emissivity error <= 0.01
      # 17 (00010001) LST produced, other quality, good data, emissivity error <= 0.02
      # 21 (00010101) LST produced, other quality, other data quality, emissivity error <= 0.02

      qq[qq != 0 & qq != 5 & qq != 17 & qq != 21] <- NA

      ll <- mask(ll, qq)

      # Project from the sinusoidal grid of the tiles to latitude and longitude.
      ll <- projectRaster(ll, tem,
        method = "ngb",
        filename = paste0(output_lst_qc, format(Dates[k], "%Y%m%d_"), name_list[m], "_QualityControled_LST_AusSubset.tif"), overwrite = TRUE
      )

      qq <- projectRaster(qq, tem,
        method = "ngb",
        filename = paste0(output_qc, format(Dates[k], "%Y%m%d_"), name_list[m], "_QC_AusSubset.tif"), overwrite = TRUE
      )
    } else {
      # Empty images keep the daily series complete.
      writeRaster(tem, paste0(output_lst_qc, format(Dates[k], "%Y%m%d_"), name_list[m], "_QualityControled_LST_AusSubset.tif"), overwrite = TRUE)
      writeRaster(tem, paste0(output_qc, format(Dates[k], "%Y%m%d_"), name_list[m], "_QC_AusSubset.tif"), overwrite = TRUE)
    }
  }
}
