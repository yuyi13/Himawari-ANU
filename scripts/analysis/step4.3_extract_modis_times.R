#!/usr/bin/env Rscript
# Script: step4.3_extract_modis_times.R
# Objective: Extract the LST and the exact view time of Terra and Aqua at the 22 towers.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: Unknown
# Inputs: MODIS mosaics of pipeline/calibration/step1.1_mosaic_modis_lst.R and the site table; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/in_situ_evaluations/extracted_modis/<site>_extracted_modis_data.csv
# Usage: Rscript scripts/analysis/step4.3_extract_modis_times.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(22)
print(cl)
registerDoParallel(cl)

name_list <- c("MOD11A1", "MYD11A1")
Dates <- seq(as.Date("2016-01-01"), as.Date("2020-12-31"), by = "day")

# Input folders and output folder.
path2modis <- "/datasets/work/d61-af-soilmoisture/work/SatelliteLST/MODIS/"
outpath <- "/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/extracted_modis/"

ozfluxLL <- read.csv("/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/emis_lookup.csv")

# Hourly time steps of the evaluation period, in UTC.
TOIs <- seq(ISOdatetime(2016, 1, 1, 1, 0, 0, tz = "GMT"), ISOdatetime(2020, 12, 31, 23, 0, 0, tz = "GMT"), 3600)

# Grid of the Himawari products over Australia (0.02 degrees).
tem <- raster(extent(112, 154, -45, -10), res = 0.02, crs = PROJ_LATLON)

# Longitude of each grid cell, needed to convert local solar time to UTC.
lon_mtx <- matrix(NA, nrow = 1750, ncol = 2100)
for (ll in seq_len(ncol(lon_mtx))) {
  lon_mtx[, ll] <- 112.01 + 0.02 * (ll - 1)
}
lon_rst <- raster(lon_mtx, xmn = 112, xmx = 154, ymn = -45, ymx = -10, crs = PROJ_LATLON)

# One worker per tower.
foreach(i = seq_len(nrow(ozfluxLL)), .combine = cbind, .packages = c("raster")) %dopar% {
  source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")

  print(paste0("start extracting value for site ", ozfluxLL$sitename[i]))

  # Start the output table of the tower.
  ofile <- paste0(outpath, ozfluxLL$sitename[i], "_extracted_modis_data.csv")
  basic <- data.frame(matrix(nrow = 0, ncol = 5))
  colnames(basic) <- c("date", "terra_time_utc", "terra_lst", "aqua_time_utc", "aqua_lst")
  write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

  for (k in seq_along(Dates)) {
    val_row <- cbind()

    # Terra first, then Aqua.
    for (m in 1:2) {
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

      # Values of the pixel that holds the tower.
      lst_val <- rst_lst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], rst_lst)]
      time_val <- modtime[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], modtime)]

      if (!is.na(lst_val)) {
        lst_val <- round(lst_val, 3)
      }
      if (!is.na(time_val)) {
        time_val <- round(time_val, 3)
      }

      val_row <- cbind(val_row, time_val, lst_val)
    }

    # Append the day.
    write.table(cbind(format(Dates[k], "%Y-%m-%d"), val_row),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
