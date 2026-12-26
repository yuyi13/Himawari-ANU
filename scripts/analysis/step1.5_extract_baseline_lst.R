#!/usr/bin/env Rscript
# Script: step1.5_extract_baseline_lst.R
# Objective: Extract the baseline LST, the Chiba LST, the solar zenith angle and the in-situ LST at the 22 towers.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), Chiba LST of step 1.3, solar zenith angle of the full disk, longwave radiation and emissivity of the towers; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/evaluations/anu_baseline_for_fitting_updated/<site>_extracted_data.csv
# Usage: Rscript scripts/analysis/step1.5_extract_baseline_lst.R
# Dependencies: R packages raster, foreach, doParallel, lubridate

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)
library(lubridate)

cl <- makeCluster(22)
registerDoParallel(cl)

# Input folders, output folder and site table.
path2anu <- "/g/data/dt1/SatelliteLST/H8_LST_ANU_baseline/"
path2chiba <- "/g/data/dt1/SatelliteLST/H8_LST_Chiba/"
output <- "/g/data/os22/users/yu/himawari/evaluations/anu_baseline_for_fitting_updated/"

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
  basic <- data.frame(matrix(nrow = 0, ncol = 5))
  colnames(basic) <- c("local_time", "flux", "anu", "chiba", "solar_angle")
  write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

  # Upward and downward longwave radiation of the tower (W m-2).
  L_u <- longwaveRad$LW_u
  L_d <- longwaveRad$LW_d

  # Time stamps of the tower record: days since 1800-01-01 in local standard time.
  TZ <- ozfluxLL$standard_timezone[i]
  tower_times <- ISOdatetime(1800, 1, 1, 0, 0, 0, tz = TZ) + seconds(longwaveRad$time_x * 3600 * 24)

  for (k in seq_along(TOIs)) {
    # Emissivity of this month; the monthly values start in column 6 of the site table.
    month_colval <- as.numeric(format(TOIs[k], "%m")) + 5
    emis_Ts <- ozfluxLL[i, month_colval]

    # Baseline LST of the pixel that holds the tower.
    lstdate <- format(TOIs[k], "%Y/%m/%d/")
    lstfile <- paste0(path2anu, lstdate, format(TOIs[k], "%Y%m%d%H%M"), "00_AHI_ANU_LSTv1.0_AusSubset.tif")

    if (!file.exists(lstfile)) {
      print(paste(" ---- No file for ANU LST at ", TOIs[k]))
      LST_anu <- NA
    } else {
      lst <- raster(lstfile)
      LST_anu <- lst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], lst)]
      print(LST_anu)
    }

    # Chiba LST of the same pixel; it is missing under cloud.
    lstdate <- format(TOIs[k], "%Y/%m/%d/")
    lstfile <- paste0(path2chiba, lstdate, format(TOIs[k], "%Y%m%d%H%M"), "_AHI_Chiba_LSTv0_AusSubset.tif")

    if (!file.exists(lstfile)) {
      print(paste(" ---- No file for Chiba LST at ", TOIs[k]))
      LST_chiba <- NA
    } else {
      lst <- raster(lstfile)
      LST_chiba <- lst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], lst)]
      print(LST_chiba)
    }

    # In-situ LST: mean radiation within 30 minutes of the hour, converted with the Stefan-Boltzmann
    # law.
    timeInterval <- c(TOIs[k] - 1800, TOIs[k] + 1800)
    attr(timeInterval, "tzone") <- TZ
    whichT <- which(tower_times > timeInterval[1] & tower_times < timeInterval[2])
    rad_u_TOI <- mean(L_u[whichT], na.rm = TRUE)
    rad_d_TOI <- mean(L_d[whichT], na.rm = TRUE)

    flux_ts <- ((rad_u_TOI - (1 - emis_Ts) * rad_d_TOI) / (5.670374e-8 * emis_Ts))^(1 / 4)

    # Solar zenith angle of the pixel.
    flSOLDir <- paste0(
      "/g/data/ra22/satellite-products/arc/obs/himawari-ahi/fldk/latest/",
      format(TOIs[k], "%Y/%m/%d/%H%M/")
    )
    flSOL <- paste0(flSOLDir, format(TOIs[k], "%Y%m%d%H%M"), "00-P1S-ABOM_GEOM_SOLAR-PRJ_GEOS141_2000-HIMAWARI8-AHI.nc")

    if (!file.exists(flSOL)) {
      print(paste(" ---- No file for solar zenith angle at ", TOIs[k]))
      sol_ang <- NA
    } else {
      rst <- raster(flSOL, varname = "solar_zenith_angle")
      sol_ang <- rst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], rst)]
    }

    # Append the hour, labelled in local standard time.
    local_time <- TOIs[k]
    attr(local_time, "tzone") <- TZ

    write.table(cbind(format(local_time, "%Y-%m-%d %H:%M"), flux_ts, LST_anu, LST_chiba, sol_ang),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
