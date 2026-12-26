#!/usr/bin/env Rscript
# Script: tabS01_S03_supplement_tables.R
# Objective: Rebuild Tables S1 to S3 of the supplement, with the rounding of the paper.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-26
# Last updated: 2026-12-26
# Inputs: scripts/figures/source_data/{tabS01_time_window,fig09_tower_metrics}.csv
# Outputs: scripts/figures/outputs/{tabS01_time_window,tabS02_tower_bias,tabS03_tower_ubrmse}.csv
# Usage: Rscript scripts/figures/tabS01_S03_supplement_tables.R
# Dependencies: base R; figure_utils.R

# R writes a space in the path of the script as ~+~.
script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Towers with less than 80% of one land cover class in the 5 x 5 km around
# them (Table 3 of the paper). The other 12 towers are homogeneous.
HETEROGENEOUS_SITES <- c(
  "Calperum", "CumberlandPlain", "GreatWesternWoodlands", "Ridgefield",
  "Samford", "SturtPlains", "Warra", "Yanco"
)

# The rows of the tables are the 20 towers, followed by three groups of towers.
site_names    <- read_paper_sites()$sitename
heterogeneous <- site_names %in% HETEROGENEOUS_SITES
groups        <- list(
  "Homogeneous sites"   = which(!heterogeneous),
  "Heterogeneous sites" = which(heterogeneous),
  "All"                 = seq_along(site_names)
)

# Site names with spaces, as in the paper.
row_labels <- c(gsub("([a-z])([A-Z])", "\\1 \\2", site_names), names(groups))

# Add the groups to a metric: the mean of their towers, weighted by the number
# of hours.
add_group_means <- function(values, n_hours) {
  c(values, sapply(groups, function(group) weighted.mean(values[group], n_hours[group])))
}

# Add the groups to the number of hours: the sum of their towers.
add_group_sums <- function(n_hours) {
  c(n_hours, sapply(groups, function(group) sum(n_hours[group])))
}

# Numbers with two decimals, as in the paper.
fixed <- function(values) {
  sprintf("%.2f", values)
}

# Table S1: baseline against MODIS LST in four time windows around the
# overpass.
table_s01 <- function() {
  metrics <- read.csv(source_data_path("tabS01_time_window.csv"), stringsAsFactors = FALSE)
  table   <- data.frame(site = row_labels)

  for (window in c(30, 20, 10, 5)) {
    part <- metrics[metrics$window_min == window, ]
    part <- part[match(site_names, part$site), ]
    table[[paste0("bias_", window, "min")]]    <- fixed(add_group_means(part$bias_k, part$n_hours))
    table[[paste0("ubrmse_", window, "min")]]  <- fixed(add_group_means(part$ubrmse_k, part$n_hours))
    table[[paste0("n_hours_", window, "min")]] <- add_group_sums(part$n_hours)
  }
  table
}

# Tables S2 and S3: one metric of the four Himawari-8 products against the
# in-situ LST of 2016-2020, by day and by night.
tower_table <- function(metric) {
  metrics <- read.csv(source_data_path("fig09_tower_metrics.csv"), stringsAsFactors = FALSE)
  metrics <- metrics[metrics$season == "annual", ]
  table   <- data.frame(site = row_labels)

  for (period in c("daytime", "nighttime")) {
    for (product in c("baseline", "chiba", "copernicus", "anu_szac")) {
      part <- metrics[metrics$period == period & metrics$product == product, ]
      part <- part[match(site_names, part$site), ]
      table[[paste(period, product, sep = "_")]] <- fixed(add_group_means(part[[metric]], part$n_hours))
    }
    table[[paste0(period, "_n_hours")]] <- add_group_sums(part$n_hours)
  }
  table
}

tables <- list(
  tabS01_time_window  = table_s01(),
  tabS02_tower_bias   = tower_table("bias_k"),
  tabS03_tower_ubrmse = tower_table("ubrmse_k")
)

output_dir <- file.path(get_script_dir(), "outputs")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
for (table_name in names(tables)) {
  file_path <- file.path(output_dir, paste0(table_name, ".csv"))
  write.csv(tables[[table_name]], file_path, row.names = FALSE, quote = FALSE)
  message("Wrote ", file_path)
}
