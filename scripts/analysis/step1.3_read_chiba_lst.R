#!/usr/bin/env Rscript
# Script: step1.3_read_chiba_lst.R
# Objective: Convert the hourly Himawari-8 LST of Chiba University from its binary format to images of Australia.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2023-02-24
# Inputs: AHILST.v0.<date and hour>.dat.gz files of the Center for Environmental Remote Sensing (CEReS), Chiba University; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/H8_LST_Chiba/<year>/<month>/<day>/<date and hour>_AHI_Chiba_LSTv0_AusSubset.tif
# Usage: Rscript scripts/analysis/step1.3_read_chiba_lst.R
# Dependencies: R packages raster, R.utils, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The dates are those of the last run. The study uses the product from 2016 to 2020.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(R.utils)
library(foreach)
library(doParallel)

cl <- makeCluster(30)
registerDoParallel(cl)

# Folders of the downloads, of temporary files and of the output.
chiba_path <- "/scratch/os22/yy4778/SatelliteLST/LST_Chiba_AUS/ftp_files/"
tmp_path <- "/scratch/os22/yy4778/tmp/"
out_path <- "/g/data/dt1/SatelliteLST/H8_LST_Chiba/"

# Hourly time steps of the run, in UTC.
TOIs <- seq(as.POSIXct("2016-01-01 00:00", tz = "GMT"), as.POSIXct("2017-06-30 23:50", tz = "GMT"), by = 3600)

# Grid of the Himawari products over Australia (0.02 degrees), and the size of the source images.
aus_template <- raster(matrix(NA, nrow = 1750, ncol = 2100), xmn = 112, xmx = 154, ymn = -45, ymx = -10, crs = PROJ_LATLON)
NROWS <- 6000
NCOLS <- 6000 # the dim of the Chiba original data

# One worker per hour.
foreach(k = seq_along(TOIs), .combine = cbind) %dopar% {
  source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
  library(R.utils)

  # Source file and output folder of this hour.
  chiba_data <- paste0(chiba_path, format(TOIs[k], "%Y%m/AHILST.v0.%Y%m%d%H%M.dat.gz"))
  output <- paste0(out_path, format(TOIs[k], "%Y/%m/%d/"))
  if (!dir.exists(output)) {
    dir.create(output, recursive = TRUE)
  }

  if (file.exists(chiba_data)) {
    extr_path <- paste0(tmp_path, format(TOIs[k], "AHILST.v0.%Y%m%d%H%M.dat"))

    # Unpack into the temporary folder.
    gunzip(chiba_data, extr_path, remove = FALSE)

    # Read the values in single precision and remove the temporary file.
    x <- readBin(extr_path, "numeric", size = 4, n = NROWS * NCOLS)
    file.remove(extr_path)
    x_mat <- matrix(x, NROWS, NCOLS, byrow = TRUE) # convert flat array to matrix
    x_mat[x_mat <= -99] <- NA # remove the fill value (cloud)

    LST_rst <- raster(x_mat, crs = PROJ_LATLON, 85, 205, -60, 60) # extent from Chiba's readme
    LST_AusSubset <- crop(LST_rst, extent(112, 154, -45, -10)) + 273.15 # get Oz subset and convert to Kelvin
    LST_AusSubset[LST_AusSubset < 250] <- 250
    LST_AusSubset[LST_AusSubset > 350] <- 350

    writeRaster(LST_AusSubset, paste0(output, format(TOIs[k], "%Y%m%d%H%M_AHI_Chiba_LSTv0_AusSubset.tif")),
      overwrite = TRUE
    )
  } else {
    # An empty image keeps the hourly series complete.
    writeRaster(aus_template, paste0(output, format(TOIs[k], "%Y%m%d%H%M_AHI_Chiba_LSTv0_AusSubset.tif")),
      overwrite = TRUE
    )
  }
}
