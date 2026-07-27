# --- STEP 2: DATA LOADING & GRAVITY INVERSION ---

# 1. Load Additional Libraries
library(dplyr)
library(tidyr)
library(haven)
library(fixest)

# 2. Set Local Data Path
# We try loading the complete baselineOD_thin.csv first, then fallback to baselineOD.dta
csv_path <- file.path(getwd(), "baselineOD_thin.csv")
dta_path <- file.path(getwd(), "baselineOD.dta")

if (file.exists(csv_path)) {
  message("Loading complete dataset baselineOD_thin.csv...")
  df <- readr::read_csv(csv_path)
} else {
  message("baselineOD_thin.csv not found. Loading baselineOD.dta...")
  df <- read_dta(dta_path)
}

# INSPECTION: Print column names to debug "object not found" errors
print("Columns in dataset:")
print(colnames(df))

# 4. Pre-processing for Gravity Model
# Stata specifically reshapes the data to distinguish between households with and without kids.
# We pivot `flow_hh1` and `flow_hh2` into a long format to allow household-specific Origin FEs.
df_gravity <- df %>%
  dplyr::select(homeloc, workloc, distanceGIS, flow_hh1, flow_hh2) %>%
  mutate(
    raw_dist = as.numeric(distanceGIS),
    # CRITICAL FIX: Use pmax to enforce a minimum distance of 1.0 km.
    distance_final = pmax(raw_dist, 1.0, na.rm = TRUE),
    ldistance = log(distance_final)
  ) %>%
  pivot_longer(
    cols = c(flow_hh1, flow_hh2),
    names_to = "hhtype",
    values_to = "flow"
  ) %>%
  filter(!is.na(flow), flow >= 0)

# 6. Run Gravity Model (PPML)
# Matches Stata line 80: ppmlhdfe flowCBS c.ldistanceGIS, absorb(i.workid i.homeid#i.children, savefe)
message("Running Disaggregated Gravity Model (Common distance decay, Type-specific Origin FEs)...")
gravity_model <- fepois(flow ~ ldistance | workloc + homeloc^hhtype, data = df_gravity)

# 7. Extract Fundamentals
dist_decay_coef <- coef(gravity_model)["ldistance"]
df_gravity$lvldistdecay <- exp(df_gravity$ldistance * dist_decay_coef)

# Extract Fixed Effects
fixed_effects <- fixef(gravity_model)

# Extracting vectors for later steps
if (!is.null(fixed_effects$workloc)) {
  fe_work_df <- data.frame(
    workloc = names(fixed_effects$workloc),
    FE_c = as.numeric(fixed_effects$workloc)
  )
} else {
  message("Warning: Work location fixed effects not found in expected format.")
}

if (!is.null(fixed_effects$`homeloc^hhtype`)) {
  # The fixed effects for homeloc^hhtype are named like "GM0014_flow_hh1"
  home_fe <- fixed_effects$`homeloc^hhtype`
  
  fe_home_df <- data.frame(
    name = names(home_fe),
    fe = as.numeric(home_fe)
  ) %>%
    extract(name, into = c("homeloc", "hhtype"), regex = "^(.*)_(flow_hh[12])$") %>%
    pivot_wider(names_from = hhtype, values_from = fe) %>%
    rename(homefe1 = flow_hh1, homefe2 = flow_hh2)
    
} else {
  message("Warning: Home location fixed effects not found in expected format.")
}

print("Step 2 Complete: Data downloaded, Gravity model estimated, Fixed Effects recovered.")
