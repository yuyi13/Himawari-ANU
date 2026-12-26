#!/usr/bin/env Rscript
# Script: step1.7_extract_copernicus_lst.R
# Objective: Extract the Copernicus geostationary LST at the 22 towers.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2023-07-10
# Inputs: Copernicus Global Land Service hourly LST (version 1.2.1) over Australia and the site table; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/evaluations/copernicus/<site>_extracted_data.csv
# Usage: Rscript scripts/analysis/step1.7_extract_copernicus_lst.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The hours are labelled in the local time of each site, which includes daylight saving where it
# applies. The later steps join the tables by row, so the labels do not matter.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(22)
registerDoParallel(cl)

# Input folder, output folder and site table.
path2cop <- "/g/data/dt1/SatelliteLST/Copernicus_LST_AUS/"
output <- "/g/data/os22/users/yu/himawari/evaluations/copernicus/"

if (!dir.exists(output)) {
  dir.create(output)
}

ozfluxLL <- read.csv("/g/data/os22/users/yu/himawari/0_code/emis_lookup.csv")

# Hourly time steps of the evaluation period, in UTC.
TOIs <- seq(ISOdatetime(2016, 1, 1, 1, 0, 0, tz = "GMT"), ISOdatetime(2020, 12, 31, 23, 0, 0, tz = "GMT"), 3600)

# One worker per tower.
foreach(i = seq_len(nrow(ozfluxLL)), .combine = cbind, .packages = c("raster")) %dopar% {
  source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")

  print(paste0("start extracting value for site ", ozfluxLL$sitename[i]))

  longwaveRad <- read.csv(paste0("/g/data/fj4/himawari/OzFluxData/0_LongwaveRadiation_UseThis/", ozfluxLL$sitename[i], "_longwaveRad.csv"))

  # Start the output table of the tower.
  ofile <- paste0(output, ozfluxLL$sitename[i], "_extracted_data.csv")
  basic <- data.frame(matrix(nrow = 0, ncol = 2))
  colnames(basic) <- c("local_time", "copernicus")
  write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

  # The tower record is read but not used in this step.
  L_u <- longwaveRad$LW_u
  L_d <- longwaveRad$LW_d

  TZ <- ozfluxLL$timezone[i]
  tower_times <- ISOdatetime(1800, 1, 1, 0, 0, 0, tz = TZ) + longwaveRad$time_x * 3600 * 24

  for (k in seq_along(TOIs)) {
    # Copernicus LST of the pixel that holds the tower, converted to K.
    lstdate <- format(TOIs[k], "%Y/%m/%d/")
    lstfile <- paste0(path2cop, lstdate, format(TOIs[k], "%Y%m%d%H%M"), "_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff")

    if (!file.exists(lstfile)) {
      print(paste(" ---- No file for Copernicus LST at ", TOIs[k]))
      LST_cop <- NA
    } else {
      lst <- raster(lstfile)
      LST_cop <- lst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], lst)]
      LST_cop <- LST_cop * 0.01 + 273.15
      print(LST_cop)
    }

    # Append the hour.
    local_time <- TOIs[k]
    attr(local_time, "tzone") <- TZ

    write.table(cbind(format(local_time, "%Y-%m-%d %H:%M"), LST_cop),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
