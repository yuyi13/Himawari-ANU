#!/usr/bin/env Rscript
# Script: step1.1_mosaic_modis_lst.R
# Objective: Mosaic the daily MODIS LST tiles of Terra and Aqua over Australia, with the view time of each pixel, on a 0.01 degree grid.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: MOD11A1 and MYD11A1 (Collection 6) HDF tiles; scripts/analysis/functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/MODIS_LST/{MOD11A1,MYD11A1}/{LST,Time}/<year>/<date>_<product>_{LST,Time}_AusSubset.tif
# Usage: Rscript pipeline/calibration/step1.1_mosaic_modis_lst.R
# Dependencies: R packages raster, gdalUtils, stringr, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The satellite loop and the dates are those of the last run, which added Terra for 2013 and 2014.
# The study uses both satellites from 2016 to 2020.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(gdalUtils)
library(foreach)
library(doParallel)

cl <- makeCluster(24)
print(cl)
registerDoParallel(cl)

# Output grid: Australia at 0.01 degrees.
tem <- raster(extent(112, 154, -45, -10), res = 0.01, crs = PROJ_LATLON)

name_list <- c("MOD11A1", "MYD11A1")

# Output folder.
outpath <- "/g/data/dt1/SatelliteLST/MODIS_LST/"

for (m in 1:1) {
  # Dates of the run for each satellite.
  if (m == 1) {
    Dates <- seq(as.Date("2013-01-01"), as.Date("2014-12-31"), by = "day")
  } else {
    Dates <- seq(as.Date("2013-01-01"), as.Date("2014-12-31"), by = "day")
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
    output_lst <- paste0(outpath, name_list[m], format(Dates[k], "/LST/%Y/"))
    if (!dir.exists(output_lst)) {
      dir.create(output_lst, recursive = TRUE)
    }

    output_time <- paste0(outpath, name_list[m], format(Dates[k], "/Time/%Y/"))
    if (!dir.exists(output_time)) {
      dir.create(output_time, recursive = TRUE)
    }

    # Read the daytime LST (layer 1) and its view time (layer 3) of every tile.
    if (length(fl) > 0) {
      lst_list <- c()
      time_list <- c()
      for (i in seq_along(fl)) {
        print(i)
        lst <- try(raster(get_subdatasets(fl[i])[1]))
        view_time <- try(raster(get_subdatasets(fl[i])[3]))
        lst_list <- c(lst_list, lst)
        time_list <- c(time_list, view_time)
      }

      # Mosaic the tiles in two halves. Days with 11 tiles or fewer are incomplete and get an empty
      # image.
      if (length(lst_list) > 11) {
        half1 <- lst_list[1:10]
        half1$fun <- "mean"
        aus_lst1 <- do.call(mosaic, half1)
        half2 <- lst_list[11:length(lst_list)]
        half2$fun <- "mean"
        aus_lst2 <- do.call(mosaic, half2)

        time1 <- time_list[1:10]
        time1$fun <- "mean"
        aus_time1 <- do.call(mosaic, time1)
        time2 <- time_list[11:length(time_list)]
        time2$fun <- "mean"
        aus_time2 <- do.call(mosaic, time2)

        # Apply the scale factors: 0.02 K for LST and 0.1 hours for the view time.
        ll <- mosaic(aus_lst1, aus_lst2, fun = "mean")
        ll <- ll * 0.02
        tt <- mosaic(aus_time1, aus_time2, fun = "mean")
        tt <- tt * 0.1

        # Project from the sinusoidal grid of the tiles to latitude and longitude.
        ll <- projectRaster(ll, tem,
          method = "ngb",
          filename = paste0(output_lst, format(Dates[k], "%Y%m%d_"), name_list[m], "_LST_AusSubset.tif"), overwrite = TRUE
        )

        tt <- projectRaster(tt, tem,
          method = "ngb",
          filename = paste0(output_time, format(Dates[k], "%Y%m%d_"), name_list[m], "_Time_AusSubset.tif"), overwrite = TRUE
        )
      } else {
        # Empty images keep the daily series complete.
        writeRaster(tem, paste0(output_lst, format(Dates[k], "%Y%m%d_"), name_list[m], "_LST_AusSubset.tif"), overwrite = TRUE)
        writeRaster(tem, paste0(output_time, format(Dates[k], "%Y%m%d_"), name_list[m], "_Time_AusSubset.tif"), overwrite = TRUE)
      }
    } else {
      writeRaster(tem, paste0(output_lst, format(Dates[k], "%Y%m%d_"), name_list[m], "_LST_AusSubset.tif"), overwrite = TRUE)
      writeRaster(tem, paste0(output_time, format(Dates[k], "%Y%m%d_"), name_list[m], "_Time_AusSubset.tif"), overwrite = TRUE)
    }
  }
}
