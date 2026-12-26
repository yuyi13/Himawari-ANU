#!/usr/bin/env Rscript
# Script: step1.6_extract_szac_lst.R
# Objective: Extract the calibrated LST (ANU_SZAC, version 1.4.1) at the 22 towers.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: Himawari-ANU LST version 1.4.1 and the emissivity table of step 1.2; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/evaluations/anu_v1.4.1/<site>_extracted_data.csv
# Usage: Rscript scripts/analysis/step1.6_extract_szac_lst.R
# Dependencies: R packages raster, foreach, doParallel, lubridate

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The hours are labelled in the local time of each site, which includes daylight saving where it
# applies. The later steps join the tables by row, so the labels do not matter. The first published
# version of this script lacked the line that defines TZ; it is restored here from the script that
# was run.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(22)
registerDoParallel(cl)

# Input folders, output folder and site table.
path2anu <- "/g/data/lr26/Himawari-AHI_LST_ANU/"
path2chiba <- "/g/data/dt1/SatelliteLST/H8_LST_Chiba/"
output <- "/g/data/os22/users/yu/himawari/evaluations/anu_v1.4.1/"

if (!dir.exists(output)) {
  dir.create(output)
}

ozfluxLL <- read.csv("/g/data/os22/users/yu/himawari/0_code/emis_lookup.csv")

# Hourly time steps of the evaluation period, in UTC.
TOIs <- seq(ISOdatetime(2016, 1, 1, 1, 0, 0, tz = "GMT"), ISOdatetime(2020, 12, 31, 23, 0, 0, tz = "GMT"), 3600)

# One worker per tower.
foreach(i = seq_len(nrow(ozfluxLL)), .combine = cbind, .packages = c("lubridate", "raster")) %dopar% {
  # Cell of a raster that holds a point given by latitude and longitude.
  getCellfromLocation <- function(Lat, Long, Raster) {
    # Raster must be a RasterLayer.
    projinfo <- as.character(crs(Raster))
    ProjLatLon <- "+proj=longlat +datum=WGS84"
    ll <- SpatialPoints(cbind(Long, Lat), proj4string = CRS(ProjLatLon))
    en <- spTransform(ll, CRS(projinfo))
    return(cellFromXY(Raster, en))
  }

  print(paste0("start extracting value for site ", ozfluxLL$sitename[i]))

  longwaveRad <- read.csv(paste0("/g/data/fj4/himawari/OzFluxData/0_LongwaveRadiation_UseThis/", ozfluxLL$sitename[i], "_longwaveRad.csv"))

  # Start the output table of the tower.
  ofile <- paste0(output, ozfluxLL$sitename[i], "_extracted_data.csv")
  basic <- data.frame(matrix(nrow = 0, ncol = 2))
  colnames(basic) <- c("local_time", "anu_v1.4.1")
  write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

  TZ <- ozfluxLL$timezone[i]

  for (k in seq_along(TOIs)) {
    # The emissivity is not used in this step.
    month_colval <- as.numeric(format(TOIs[k], "%m")) + 4
    emis_Ts <- ozfluxLL[i, month_colval]

    # Calibrated LST of the pixel that holds the tower.
    lstdate <- format(TOIs[k], "%Y/%m/%d/")
    lstfile <- paste0(path2anu, lstdate, format(TOIs[k], "%Y%m%d%H%M"), "00_AHI_ANU_LSTv1.4.1_AusSubset.tif")

    if (!file.exists(lstfile)) {
      print(paste(" ---- No file for ANU LST at ", TOIs[k]))
      LST_anu <- NA
    } else {
      lst <- raster(lstfile)
      LST_anu <- lst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], lst)]
      print(LST_anu)
    }

    # Append the hour.
    local_time <- TOIs[k]
    attr(local_time, "tzone") <- TZ

    write.table(cbind(format(local_time, "%Y-%m-%d %H:%M"), LST_anu),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
