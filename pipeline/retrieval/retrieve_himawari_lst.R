#!/usr/bin/env Rscript
# Script: retrieve_himawari_lst.R
# Objective: Retrieve the calibrated, cloud-masked Himawari-ANU land surface temperature (LST) of Australia for every 10-minute time step of a period.
# Author: Yi Yu (with assistance from Claude); baseline retrieval by Luigi J. Renzullo
# Created: Unknown
# Last updated: 2026-12-26
# Inputs: Brightness temperatures (bands 14 and 15), solar angles and cloud masks of the Bureau of Meteorology in --input, which --download yes fetches from the National Computational Infrastructure (NCI); ancillary/ of this repository.
# Outputs: One GeoTIFF per time step in --output, <YYYYMMDDHHMM>00_AHI_ANU_LSTv1.4.1_AusSubset.tif, LST in K at 0.02 degrees.
# Usage: Rscript pipeline/retrieval/retrieve_himawari_lst.R --start 2019-12-20T00:00 --end 2019-12-20T10:00 --step 120 --download yes
# Dependencies: R package terra

USAGE <- paste(
  "Usage: Rscript pipeline/retrieval/retrieve_himawari_lst.R [options]",
  "  --start      first time step in UTC, YYYY-MM-DDTHH:MM (default 2019-09-14T04:00)",
  "  --end        last time step in UTC (default the value of --start)",
  "  --step       minutes between the time steps, a multiple of 10 (default 10)",
  "  --download   yes to fetch missing satellite files, about 100 MB per time step (default no)",
  "  --input      folder of the satellite files (default pipeline/retrieval/inputs with --download yes,",
  "               otherwise the time step in ancillary/demo_himawari8)",
  "  --output     folder for the LST images (default pipeline/retrieval/outputs)",
  "  --ancillary  folder with the SZAC coefficients, view angles and emissivity (default ancillary)",
  sep = "\n"
)

# Stop early with one clear message when the package is missing. The script
# does not install anything itself, so it never changes the user's R library.
if (!requireNamespace("terra", quietly = TRUE)) {
  stop("Missing R package: terra\nInstall it with: install.packages(\"terra\")")
}

# ----------------------------------------------------------------------------
# Command line
# ----------------------------------------------------------------------------

# Locate the repository from the path of this script, so that the defaults
# work from any folder. R writes a space in that path as ~+~.
file_arg    <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]
script_file <- gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE)
script_dir  <- dirname(normalizePath(script_file, mustWork = TRUE))
repo_root   <- normalizePath(file.path(script_dir, "..", ".."), mustWork = TRUE)
source(file.path(script_dir, "functions", "satellite_files.R"))
source(file.path(script_dir, "functions", "lst_retrieval.R"))

# Read the options as pairs of a name and a value.
read_options <- function(args) {
  settings <- list(
    start     = "2019-09-14T04:00",
    end       = NA,
    step      = "10",
    download  = "no",
    input     = NA,
    output    = file.path(script_dir, "outputs"),
    ancillary = file.path(repo_root, "ancillary")
  )

  if (length(args) %% 2 != 0) {
    stop("Every option needs a value.\n", USAGE, call. = FALSE)
  }

  for (k in seq_len(length(args) / 2)) {
    name <- sub("^--", "", args[2 * k - 1])
    if (!startsWith(args[2 * k - 1], "--") || !(name %in% names(settings))) {
      stop("Unknown option: ", args[2 * k - 1], "\n", USAGE, call. = FALSE)
    }
    settings[[name]] <- args[2 * k]
  }
  settings
}

# Convert a time of the command line, in UTC, and refuse anything that is not
# on a 10-minute step.
read_time <- function(text, name) {
  time_utc <- as.POSIXct(text, format = "%Y-%m-%dT%H:%M", tz = "UTC")

  if (is.na(time_utc) || as.numeric(time_utc) %% 600 != 0) {
    stop("--", name, " is not a 10-minute time step in the form YYYY-MM-DDTHH:MM: ", text, call. = FALSE)
  }
  time_utc
}

# Convert the minutes between two time steps. The satellite scans the disk
# every 10 minutes.
read_step <- function(text) {
  minutes <- suppressWarnings(as.numeric(text))

  if (is.na(minutes) || minutes < 10 || minutes %% 10 != 0) {
    stop("--step is not a multiple of 10 minutes: ", text, call. = FALSE)
  }
  minutes
}

args <- commandArgs(trailingOnly = TRUE)
if (any(args %in% c("--help", "-h"))) {
  cat(USAGE, "\n")
  quit(status = 0)
}

settings <- read_options(args)
if (is.na(settings$end)) {
  settings$end <- settings$start
}

start_time   <- read_time(settings$start, "start")
end_time     <- read_time(settings$end, "end")
step_minutes <- read_step(settings$step)
download     <- settings$download == "yes"

if (end_time < start_time) {
  stop("--end lies before --start.", call. = FALSE)
}
if (!(settings$download %in% c("yes", "no"))) {
  stop("--download is yes or no.", call. = FALSE)
}

# One time step is bundled for a first run. Downloaded files get a folder of
# their own, which Git ignores, so that a run never adds files to ancillary/.
if (is.na(settings$input)) {
  settings$input <- ifelse(
    download,
    file.path(script_dir, "inputs"),
    file.path(repo_root, "ancillary", "demo_himawari8")
  )
}
if (!dir.exists(settings$input) && !download) {
  stop("The input folder does not exist: ", settings$input, call. = FALSE)
}
dir.create(settings$output, recursive = TRUE, showWarnings = FALSE)

# ----------------------------------------------------------------------------
# Retrieval
# ----------------------------------------------------------------------------

ancillary       <- NULL
ancillary_month <- ""
n_images        <- 0
missing_steps   <- 0

for (time_utc in as.list(seq(start_time, end_time, by = 60 * step_minutes))) {
  label       <- format(time_utc, "%Y-%m-%d %H:%M UTC", tz = "UTC")
  output_file <- file.path(settings$output, lst_file_name(time_utc))

  # A finished image is kept, so that the same command continues a stopped run.
  if (file.exists(output_file)) {
    n_images <- n_images + 1
    message(label, "  kept ", basename(output_file))
    next
  }

  # The archive has gaps, for example when the satellite is serviced. Such a
  # time step gets no image.
  inputs <- list_inputs(settings$input, time_utc, download)
  if (anyNA(inputs)) {
    missing_steps <- missing_steps + 1
    message(label, "  no image, missing input: ", paste(names(inputs)[is.na(inputs)], collapse = ", "))
    next
  }

  # The emissivity changes with the month; the other ancillary data are fixed.
  month <- format(time_utc, "%m", tz = "UTC")
  if (month != ancillary_month) {
    ancillary       <- prepare_ancillary(settings$ancillary, time_utc)
    ancillary_month <- month
  }

  time_step <- retrieve_time_step(inputs, ancillary)
  write_lst(to_australia_grid(time_step$calibrated, ancillary), output_file, time_utc)

  n_images    <- n_images + 1
  valid_share <- 100 * mean(!is.na(time_step$calibrated))
  message(label, "  ", basename(output_file), sprintf("  (%.1f%% of the land clear)", valid_share))
}

if (missing_steps > 0) {
  message(missing_steps, " time step(s) without an image.")
  if (!download) {
    message("Add --download yes to fetch missing satellite files from the NCI.")
  }
}
if (n_images == 0) {
  stop("No image was written.", call. = FALSE)
}
message(n_images, " image(s) in ", normalizePath(settings$output))
