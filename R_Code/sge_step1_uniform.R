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

# ---------------------------------------------------------------------------------------------

# 1. Load Libraries
# install.packages(c("haven", "fixest", "tidyverse","dplyr"))
library(dplyr)
library(tidyverse)  # For data manipulation (dplyr, tidyr)
library(haven)      # To read Stata (.dta) files
library(fixest)     # For Gravity Model (replaces 'ppmlhdfe')

# 2. Define Global Constants (matching your Stata globals)
# global epsilon 4
epsilon <- 4.0      # Frechet shape parameter (commuting elasticity)
# global gamma 0.02
gamma   <- 0.02     # Agglomeration elasticity
# global alpha 0.3
alpha   <- 0.3      # Housing expenditure share
# global rho 1.11 but for unifrom case it is 1.19
rho     <- 1.19     # Elasticity of substitution between house types

# 3. Define Populations (Combined to a uniform household type)
# 3371162 + 2481342 + 2437364 = 8289868
N_subgroups <- list(
  hh_uniform = 8289868
)

# 4. Income scaling factors
ratio_work_to_old <- 0.7
mwage_hh1 <- 42

print("Step 1 Complete: Parameters defined.")
