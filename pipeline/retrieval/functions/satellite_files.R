#!/usr/bin/env Rscript
# Script: satellite_files.R
# Objective: Find the four satellite files of one time step on disk, and download the missing ones from the public data server of the National Computational Infrastructure (NCI).
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-26
# Last updated: 2026-12-27
# Inputs: None; retrieve_himawari_lst.R and demo/demo.R source this file and pass the folder of the satellite files.
# Outputs: Functions only; list_inputs() stores downloaded files in that folder.
# Usage: source("pipeline/retrieval/functions/satellite_files.R")
# Dependencies: base R

# The data server of the NCI needs no account. It holds the observations in
# the collection ra22 (https://doi.org/10.25914/61A609F9E7FFA) and the cloud
# masks in the collection rv74 (https://doi.org/10.25914/az79-5z81). Both come
# from the Bureau of Meteorology.
NCI_SERVER   <- "https://thredds.nci.org.au/thredds/fileServer"
OBSERVATIONS <- "ra22/satellite-products/arc/obs/himawari-ahi/fldk/latest"
CLOUD_MASKS  <- "rv74/satellite-products/arc/der/himawari-ahi/cloud/cma/latest"

# First image of Himawari-9 in the Himawari-ANU collection (UTC). All images
# before it come from Himawari-8.
HIMAWARI9_START <- as.POSIXct("2022-12-13 05:00", tz = "UTC")

# Describe the four files of one time step: brightness temperatures of bands
# 14 and 15, solar angles and cloud mask. The archive keeps the observations
# in one folder per time step and the masks in one folder per day.
describe_files <- function(time_utc) {
  satellite   <- ifelse(time_utc < HIMAWARI9_START, 8, 9)
  stamp       <- format(time_utc, "%Y%m%d%H%M00", tz = "UTC")
  suffix      <- paste0("PRJ_GEOS141_2000-HIMAWARI", satellite, "-AHI.nc")
  day_folder  <- format(time_utc, "%Y/%m/%d", tz = "UTC")
  step_folder <- format(time_utc, "%Y/%m/%d/%H%M", tz = "UTC")

  data.frame(
    input      = c("band14", "band15", "solar_angles", "cloud_mask"),
    collection = c(OBSERVATIONS, OBSERVATIONS, OBSERVATIONS, CLOUD_MASKS),
    folder     = c(step_folder, step_folder, step_folder, day_folder),
    name       = c(
      paste0(stamp, "-P1S-ABOM_OBS_B14-", suffix),
      paste0(stamp, "-P1S-ABOM_OBS_B15-", suffix),
      paste0(stamp, "-P1S-ABOM_GEOM_SOLAR-", suffix),
      paste0("S_NWC_CMA_HIMA0", satellite, "_HIMA-N-NR_", format(time_utc, "%Y%m%dT%H%M00Z", tz = "UTC"), ".nc")
    )
  )
}

# Download one file. The function returns FALSE when the server does not have
# the file, which is a gap in the archive. Any other failure is tried again
# and then stops the run, so that a broken connection never looks like a gap.
download_file <- function(url, file_path) {
  partial_file <- paste0(file_path, ".part")
  old_options  <- options(timeout = max(600, getOption("timeout")))
  on.exit({
    options(old_options)
    unlink(partial_file)
  })
  dir.create(dirname(file_path), recursive = TRUE, showWarnings = FALSE)

  for (attempt in 1:3) {
    problem <- tryCatch(
      {
        utils::download.file(url, partial_file, mode = "wb", quiet = TRUE)
        ""
      },
      warning = conditionMessage,
      error   = conditionMessage
    )
    if (problem == "") {
      return(file.rename(partial_file, file_path))
    }
    if (grepl("404", problem, fixed = TRUE)) {
      return(FALSE)
    }
  }
  stop("The download failed three times: ", url, "\n", problem, call. = FALSE)
}

# Give the paths of the four files of one time step. A file may lie directly
# in the input folder or in the folders of the archive. A missing file is
# downloaded when download = TRUE; otherwise its path is NA.
list_inputs <- function(input_dir, time_utc, download = FALSE) {
  files        <- describe_files(time_utc)
  paths        <- rep(NA_character_, nrow(files))
  names(paths) <- files$input

  for (k in seq_len(nrow(files))) {
    archive_path <- file.path(input_dir, files$folder[k], files$name[k])
    candidates   <- c(file.path(input_dir, files$name[k]), archive_path)
    paths[k]     <- candidates[file.exists(candidates)][1]

    if (is.na(paths[k]) && download) {
      url <- paste(NCI_SERVER, files$collection[k], files$folder[k], files$name[k], sep = "/")
      if (download_file(url, archive_path)) {
        paths[k] <- archive_path
      }
    }
  }
  paths
}
