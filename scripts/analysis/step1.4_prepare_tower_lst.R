#!/usr/bin/env Rscript
# Script: step1.4_prepare_tower_lst.R
# Objective: Calculate the hourly in-situ LST of the 22 towers from longwave radiation and emissivity, labelled in local standard time.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2023-10-29
# Inputs: Longwave radiation of step 1.1 and the emissivity table of step 1.2; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/evaluations/0_in_situ_lst_standard_time/<site>_extracted_data.csv
# Usage: Rscript scripts/analysis/step1.4_prepare_tower_lst.R
# Dependencies: R packages foreach, doParallel, lubridate, raster

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)
library(lubridate)

cl <- makeCluster(22)
registerDoParallel(cl)

# Output folder and site table.
output <- "/g/data/os22/users/yu/himawari/evaluations/0_in_situ_lst_standard_time/"

if (!dir.exists(output)) {
  dir.create(output)
}

ozfluxLL <- read.csv("/g/data/os22/users/yu/himawari/0_code/emis_lookup.csv")

# Hourly time steps of the evaluation period, in UTC.
TOIs <- seq(ISOdatetime(2016, 1, 1, 1, 0, 0, tz = "GMT"), ISOdatetime(2020, 12, 31, 23, 0, 0, tz = "GMT"), 3600)

# One worker per tower.
foreach(i = seq_len(nrow(ozfluxLL)), .combine = cbind, .packages = c("lubridate")) %dopar% {
  source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")

  print(paste0("start extracting value for site ", ozfluxLL$sitename[i]))

  longwaveRad <- read.csv(paste0("/g/data/fj4/himawari/OzFluxData/0_LongwaveRadiation_UseThis/", ozfluxLL$sitename[i], "_longwaveRad.csv"))

  # Start the output table of the tower.
  ofile <- paste0(output, ozfluxLL$sitename[i], "_extracted_data.csv")
  basic <- data.frame(matrix(nrow = 0, ncol = 2))
  colnames(basic) <- c("local_time", "flux")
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

    # In-situ LST: mean radiation within 30 minutes of the hour, converted with the Stefan-Boltzmann
    # law.
    timeInterval <- c(TOIs[k] - 1800, TOIs[k] + 1800)
    attr(timeInterval, "tzone") <- TZ
    whichT <- which(tower_times > timeInterval[1] & tower_times < timeInterval[2])
    rad_u_TOI <- mean(L_u[whichT], na.rm = TRUE)
    rad_d_TOI <- mean(L_d[whichT], na.rm = TRUE)

    flux_ts <- ((rad_u_TOI - (1 - emis_Ts) * rad_d_TOI) / (5.670374e-8 * emis_Ts))^(1 / 4)

    # Append the hour, labelled in local standard time.
    local_time <- TOIs[k]
    attr(local_time, "tzone") <- TZ

    write.table(cbind(format(local_time, "%Y-%m-%d %H:%M"), flux_ts),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
