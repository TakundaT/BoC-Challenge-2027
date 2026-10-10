# CCUI project setup
# Run this file first in RStudio before any other scripts.

# Install packages if needed
packages <- c(
  "readr",
  "dplyr",
  "tidyr",
  "lubridate",
  "ggplot2",
  "stringr",
  "here",
  "testthat"
)

installed <- rownames(installed.packages())
missing <- setdiff(packages, installed)

if (length(missing) > 0) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}

# Load packages
for (pkg in packages) {
  library(pkg, character.only = TRUE)
}

# Project folders
project_root <- here::here()
ccui_root <- file.path(project_root, "CCUI")
raw_dir <- file.path(ccui_root, "data", "raw")
processed_dir <- file.path(ccui_root, "data", "processed")
output_dir <- file.path(ccui_root, "output")
fig_dir <- file.path(output_dir, "figures")

# Create folders if needed
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# Helpful message
message("CCUI project folders ready.")
message("Project root: ", project_root)
message("Raw data folder: ", raw_dir)
message("Processed data folder: ", processed_dir)
message("Output folder: ", output_dir)
