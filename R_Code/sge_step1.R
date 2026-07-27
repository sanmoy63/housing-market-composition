# --- STEP 1: SETUP & CONSTANTS ---

# 1. Clear out any new lock directories that formed from the recent failures
lock_dirs <- c(
  "/home/sanmoy/R/x86_64-pc-linux-gnu-library/4.6/00LOCK-dplyr",
  "/home/sanmoy/R/x86_64-pc-linux-gnu-library/4.6/00LOCK-tidyverse",
  "/home/sanmoy/R/x86_64-pc-linux-gnu-library/4.6/00LOCK-haven"
)
for (dir in lock_dirs) {
  if (file.exists(dir)) {
    unlink(dir, recursive = TRUE)
    message("Removed lock: ", dir)
  }
}

# 2. Force reinstall 'vctrs' from source to fix the SETLENGTH error
message("Reinstalling 'vctrs' from source...")
# install.packages("vctrs", type = "source", dependencies = TRUE)

# 3. Try to reinstall your target packages now
message("Attempting to reinstall target packages...")
# install.packages(c("haven", "fixest", "dplyr", "tidyverse"))

# 1. Load Libraries
library(dplyr)
library(tidyverse)  # For data manipulation (dplyr, tidyr)
library(haven)      # To read Stata (.dta) files
library(fixest)     # For Gravity Model

# 2. Define Global Constants (matching your Stata globals and IV estimates)
epsilon <- 4.0      # Frechet shape parameter (commuting elasticity)
gamma   <- 0.0002    # Agglomeration elasticity (Stata baseline)
alpha   <- 0.40      # Housing expenditure share (Stata baseline)
rho     <- 2.00      # Elasticity of substitution (Stata baseline)

# 3. Define Populations (Baseline: 3 household types)
N_subgroups <- list(
  hh1 = 3371162,
  hh2 = 2481342,
  hh3 = 2437364
)

# 4. Income scaling factors
ratio_work_to_old <- 0.7
mwage_hh1 <- 42

print("Step 1 Complete: Parameters defined.")