# --- STEP 2: DATA LOADING & GRAVITY INVERSION ---

# 1. Load Additional Libraries
library(dplyr)
library(tidyr)
library(haven)
library(fixest)

# 2. Set Local Data Path
csv_path <- file.path(getwd(), "baselineOD_thin.csv")
dta_path <- file.path(getwd(), "baselineOD.dta")

# 3. Read the Data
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

# 4. Pre-processing (Cleaning zeros/missing as per Stata code)
if (!("flow" %in% colnames(df)) && !("flowall" %in% colnames(df))) {
  message("Creating 'flowall' by summing 'flow_hh1' and 'flow_hh2'...")
  df <- df %>% mutate(flowall = flow_hh1 + flow_hh2)
}
flow_var <- if ("flow" %in% colnames(df)) "flow" else "flowall"

df <- df %>%
  filter(!is.na(hhover65)) %>%
  group_by(workloc) %>%
  mutate(empl = sum(.data[[flow_var]], na.rm = TRUE)) %>%
  ungroup() %>%
  filter(empl > 0) #%>% select(-empl) # Cleanup

# 5. Prepare for Gravity Model
# Check if 'distanceGIS' exists, otherwise use 'distance'
dist_var <- if ("distanceGIS" %in% colnames(df)) "distanceGIS" else "distance"

# CRITICAL FIX for Infinite Values: Handle Zero Distances Robustly
internal_dist_proxy <- 1.0 

df_gravity <- df %>%
  dplyr::select(homeloc, workloc, !!sym(dist_var), flow = !!sym(flow_var)) %>%
  mutate(
    # Force distance to be numeric to avoid type errors
    raw_dist = as.numeric(!!sym(dist_var)),
    # Use pmax to enforce a minimum distance of 1.0 km.
    # This handles 0, negative values, and NAs (na.rm=TRUE treats NAs as the proxy value)
    distance_final = pmax(raw_dist, internal_dist_proxy, na.rm = TRUE),
    ldistance = log(distance_final)
  ) %>%
  filter(flow >= 0) # Ensure non-negative flows for PPML

# 6. Run Gravity Model (PPML)
# In R (fixest): flow ~ ldistance | workloc + homeloc
message("Running Gravity Model...")
gravity_model <- fepois(flow ~ ldistance | workloc + homeloc, data = df_gravity)

# 7. Extract Fundamentals
# Distance Decay (Coefficient on log distance)
dist_decay_coef <- coef(gravity_model)["ldistance"]

# Construct the Distance Decay matrix elements (L x L)
# fixest absorbs the constant, so we focus on the decay part
df_gravity$lvldistdecay <- exp(df_gravity$ldistance * dist_decay_coef)

# Extract Fixed Effects
# FE_c (Workplace FE) and FE_r (Residence FE)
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

if (!is.null(fixed_effects$homeloc)) {
  fe_home_df <- data.frame(
    homeloc = names(fixed_effects$homeloc),
    FE_r_val = as.numeric(fixed_effects$homeloc)
  )
} else {
  message("Warning: Home location fixed effects not found in expected format.")
}

print("Step 2 Complete: Data downloaded, Gravity model estimated, Fixed Effects recovered.")
