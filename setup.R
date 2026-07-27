# =============================================================================
#  setup.R — one-time environment setup for the replication code.
#  Run once with:  source("setup.R")
#
#  Replaces the per-script install.packages() preambles in the original code.
#  Run this from the repository root.
# =============================================================================

# --- 1. Packages ------------------------------------------------------------
pkgs <- c(
  # data handling
  "dplyr", "tidyr", "readr", "readxl", "haven", "data.table", "stringr",
  "lubridate", "purrr", "zoo", "reshape2",
  # estimation
  "fixest", "AER", "systemfit", "micEconCES", "minpack.lm",
  "sandwich", "lmtest", "car", "plm", "broom", "stargazer", "MASS",
  # spatial
  "sf", "spdep", "spatialreg", "terra",
  # plotting
  "ggplot2", "viridis", "patchwork", "gridExtra", "scales", "cowplot"
)

installed <- rownames(installed.packages())
missing   <- setdiff(pkgs, installed)
if (length(missing) > 0) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
} else {
  message("All required packages already installed.")
}

# --- 2. Data location -------------------------------------------------------
# Point this at the directory holding the (private) data — see
# DATA_AVAILABILITY.md for the expected sub-layout. Scripts should read data
# relative to DATA_DIR rather than using absolute machine paths.
DATA_DIR <- Sys.getenv("HOUSING_DATA_DIR", unset = file.path(getwd(), "Data"))
if (!dir.exists(DATA_DIR)) {
  warning("DATA_DIR does not exist: ", DATA_DIR,
          "\nSet it via  Sys.setenv(HOUSING_DATA_DIR = '/path/to/data')  ",
          "or place data under ./Data (see DATA_AVAILABILITY.md).")
}
message("DATA_DIR = ", DATA_DIR)
