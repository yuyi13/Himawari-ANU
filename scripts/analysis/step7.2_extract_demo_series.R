#!/usr/bin/env Rscript
# Script: step7.2_extract_demo_series.R
# Objective: Extract the data of the demo from the public Himawari-ANU collection: the 12 images of 14 September 2019 (Australian Eastern Standard Time, AEST), averaged from 2 km to 10 km, and the image of 04:00 UTC at 2 km.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-26
# Last updated: 2026-12-26
# Inputs: Daily files of the collection on the public server of TERN (https://doi.org/10.25901/1hww-x877), read over the network without an account
# Outputs: ancillary/demo_lst_series_20190914.tif (step 2 of the demo), demo/reference/20190914040000_AHI_ANU_LSTv1.4.1_AusSubset.tif (reference of step 1)
# Usage: Rscript scripts/analysis/step7.2_extract_demo_series.R
# Dependencies: R package terra, with the HDF5 driver of GDAL

# This step runs on any computer with a network connection. It reads only the
# parts of the files that it needs, about 60 MB. GDAL reads a NetCDF file over
# the network with its HDF5 driver, so the NetCDF driver is switched off. The
# setting has to come before terra is loaded.
Sys.setenv(GDAL_SKIP = "netCDF", GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", CPL_VSIL_CURL_CHUNK_SIZE = "1048576")
suppressPackageStartupMessages(library(terra))

# Locate the repository from the path of this script. R writes a space in that
# path as ~+~.
file_arg    <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]
script_file <- gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE)
repo_root   <- normalizePath(file.path(dirname(script_file), "..", ".."), mustWork = TRUE)

COLLECTION <- paste0(
  "/vsicurl/https://dap.tern.org.au/thredds/fileServer/",
  "landscapes/remote_sensing/himawari/v2024_0/HIM_SUR_LST"
)

# 14 September 2019 is one of the clearest days of the collection: each of the
# 12 images holds values for more than 90% of the land. They come every two
# hours, from 00:00 to 22:00 AEST. AEST is ten hours ahead of UTC, so the first
# five images are in the file of the day before.
image_times <- seq(as.POSIXct("2019-09-13 14:00", tz = "UTC"), by = "2 hours", length.out = 12)

# Step 1 of the demo retrieves the image of 14:00 AEST.
reference_time <- as.POSIXct("2019-09-14 04:00", tz = "UTC")

# Grid of the collection. The HDF5 driver leaves it out.
australia_grid <- rast(
  nrows = 1750, ncols = 2100,
  xmin = 112, xmax = 154, ymin = -45, ymax = -10,
  crs = "EPSG:4326"
)

# Read one image in K. A daily file holds 144 images, one every 10 minutes
# from 00:00 UTC. It stores hundredths of a kelvin as integers up to 65535,
# which marks missing values.
read_image <- function(time_utc) {
  file_name    <- format(time_utc, "HIM_SUR_LST_%Y%m%dUTC_2km_10min.nc", tz = "UTC")
  daily_file   <- suppressWarnings(rast(file.path(COLLECTION, format(time_utc, "%Y/%m", tz = "UTC"), file_name)))
  hour         <- as.integer(format(time_utc, "%H", tz = "UTC"))
  minute       <- as.integer(format(time_utc, "%M", tz = "UTC"))
  image_number <- 6 * hour + minute / 10 + 1

  stored  <- values(daily_file[[image_number]], mat = FALSE)
  missing <- stored >= 65535 | stored == 655.35
  stored[which(missing)] <- NA
  if (max(stored, na.rm = TRUE) > 1000) {
    stored <- stored / 100
  }

  image         <- australia_grid
  values(image) <- stored
  image
}

# Write LST in K. The collection stores hundredths of a kelvin, so more
# decimals would hold no information.
write_image <- function(image, ...) {
  output_file <- file.path(repo_root, ...)
  writeRaster(
    round(image, 2), output_file,
    overwrite = TRUE, datatype = "FLT4S",
    gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9")
  )
  message("Wrote ", output_file)
}

# The mean of the clear pixels in each block of 5 x 5 pixels gives 10 km.
series <- rast(lapply(as.list(image_times), function(time_utc) {
  message("Reading the image of ", format(time_utc, "%Y-%m-%d %H:%M UTC", tz = "UTC"))
  image <- read_image(time_utc)

  if (time_utc == reference_time) {
    names(image) <- "LST_K"
    write_image(image, "demo", "reference", format(time_utc, "%Y%m%d%H%M00_AHI_ANU_LSTv1.4.1_AusSubset.tif", tz = "UTC"))
  }
  aggregate(image, fact = 5, fun = "mean", na.rm = TRUE)
}))
names(series) <- format(image_times, "%Y-%m-%dT%H:%MZ", tz = "UTC")

write_image(series, "ancillary", "demo_lst_series_20190914.tif")
