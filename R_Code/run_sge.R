# --- MASTER EXECUTION SCRIPT FOR SPATIAL GENERAL EQUILIBRIUM MODEL ---

cat("\n=================================================================================\n")
cat("  SPATIAL GENERAL EQUILIBRIUM MODEL SIMULATION (3 HH Types, 3 Housing Categories)\n")
cat("  WITH EMPIRICAL PREFERENCES & SUBSTITUTION ELASTICITY\n")
cat("=================================================================================\n")

# Clean environment
rm(list = ls())

# Set working directory to the workspace
# getwd() should be "c:/Users/MUKHERJEE/OneDrive - unige.it/Sanmoy_ESE-20260526T091754Z-3-001/Sanmoy_ESE"
message("Working Directory: ", getwd())

# Execute the 5 SGE Steps in sequence
message("\n>>> Running STEP 1: Setup & Global Parameters...")
source("R_Code/sge_step1.R", local = FALSE)

message("\n>>> Running STEP 2: Loading Data & Gravity Inversion...")
source("R_Code/sge_step2.R", local = FALSE)

message("\n>>> Running STEP 3: Recover Fundamentals (Wages & Amenities)...")
source("R_Code/sge_step3.R", local = FALSE)

message("\n>>> Running STEP 4: Setup SGE Solver Functions...")
source("R_Code/sge_step4.R", local = FALSE)

message("\n>>> Running STEP 5: Run Baseline, Apply Counterfactual Shock, & Analyze...")
source("R_Code/sge_step5.R", local = FALSE)

cat("\n=================================================================================\n")
cat("  MASTER SGE SIMULATION COMPLETE!\n")
cat("=================================================================================\n")
