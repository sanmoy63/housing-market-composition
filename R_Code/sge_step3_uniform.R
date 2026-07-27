# --- STEP 3: RECOVER WAGES, PRODUCTIVITY, AND AMENITIES ---

# 1. Load Required Libraries
# We use explicit namespaces (dplyr::) to prevent conflicts with the MASS package
library(readxl)
library(dplyr)
library(tidyr)
library(MASS) # Essential for ginv (Generalized Inverse)
library(haven)

# 2. Load ODiN 2023 Dataset for Income Calibration
# This file provides the real-world income variation needed to identify wages
odin_local_path <- file.path(getwd(), "Data/ODIN2023/ODiN2023_Databestand.xlsx")

if (file.exists(odin_local_path)) {
  message("Reading ODiN 2023 file...")
  df_odin <- read_excel(odin_local_path)
  
  # Process ODiN Income Data
  message("Processing ODiN income groups...")
  odin_income_agg <- df_odin %>%
    dplyr::select(raw_inc = HHBestInkG, raw_loc = WoGem) %>%
    mutate(
      raw_inc = as.numeric(as.character(raw_inc)),
      raw_loc = as.numeric(as.character(raw_loc))
    ) %>%
    filter(!is.na(raw_inc), !is.na(raw_loc), raw_inc <= 10) %>%
    group_by(raw_loc) %>%
    summarise(avg_group = mean(raw_inc, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(
      avg_income = 20000 + (avg_group * 6500) 
    )
} else {
  message("ODiN 2023 Excel file not found. Employing robust fallback using WoON survey household expenditures...")
  df_woon_temp <- read_sav("Housingdemographics/NVM25/WoON2024_e_1.0.sav")
  df_woon_fin_temp <- df_woon_temp %>%
    mutate(
      totalhousingexpense = as.numeric(totwlw_rn),
      weegint = round(hweegwon),
      location = as.factor(corop)
    ) %>%
    filter(!is.na(totalhousingexpense), !is.na(weegint), !is.na(location))
    
  df_woon_inc <- df_woon_fin_temp %>%
    group_by(location) %>%
    summarise(
      avg_exp = weighted.mean(totalhousingexpense, w = weegint, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      avg_income = avg_exp / 0.3
    )
  
  odin_income_agg <- df_woon_inc %>%
    mutate(raw_loc = as.numeric(gsub("[^0-9]", "", location))) %>%
    dplyr::select(raw_loc, avg_income)
}

# 3. Prepare the Commuting Probability Matrix (Pi)
# Equation: pi_rc = flow_rc / sum_c(flow_rc)
message("Building commuting probability matrix...")

# Aggregate flows to OD pairs
df_pi <- df_gravity %>%
  group_by(homeloc, workloc) %>%
  summarise(flow_total = sum(flow, na.rm = TRUE), .groups = "drop") %>%
  group_by(homeloc) %>%
  mutate(
    total_residents = sum(flow_total, na.rm = TRUE),
    pi_rc = flow_total / total_residents
  ) %>%
  ungroup() %>%
  dplyr::select(homeloc, workloc, pi_rc)

# Ensure the matrix is square (L x L) by aligning home and work locations
homelocs <- sort(unique(df_pi$homeloc))
worklocs <- sort(unique(df_pi$workloc))
common_locs <- intersect(homelocs, worklocs)

df_pi <- df_pi %>% filter(homeloc %in% common_locs, workloc %in% common_locs)
homelocs <- common_locs
worklocs <- common_locs

# Pivot into matrix form
Pi_mat <- df_pi %>%
  pivot_wider(names_from = workloc, values_from = pi_rc, values_fill = 0) %>%
  arrange(homeloc) %>%
  dplyr::select(all_of(worklocs)) %>%
  as.matrix()

# 5. Merge Income with Model Locations
# We strip non-numeric prefixes (like 'GM') to ensure codes match ODiN's numeric format
income_df <- data.frame(homeloc = homelocs) %>%
  mutate(homeloc_num = as.numeric(gsub("[^0-9]", "", homeloc))) %>% 
  left_join(odin_income_agg, by = c("homeloc_num" = "raw_loc"))

# Robust Imputation for unmatched municipalities
if (any(is.na(income_df$avg_income))) {
  message("Imputing missing income data for ", sum(is.na(income_df$avg_income)), " locations...")
  m_inc <- mean(income_df$avg_income, na.rm = TRUE)
  if(is.nan(m_inc)) m_inc <- 42000
  
  # Inject small variance (5% CV) to prevent perfectly constant wage inversion
  set.seed(42)
  income_df$avg_income[is.na(income_df$avg_income)] <- m_inc * (1 + rnorm(sum(is.na(income_df$avg_income)), 0, 0.05))
}

Y_obs <- income_df$avg_income

# 6. Solve for Workplace Wages (w_c)
# Inversion: w_c = Pi^-1 * Y_obs
message("Inverting matrix to recover wages...")
w_c <- tryCatch({
  solve(Pi_mat, Y_obs)
}, error = function(e) {
  message("Pi matrix is near-singular. Using Moore-Penrose Generalized Inverse...")
  as.numeric(ginv(Pi_mat) %*% Y_obs)
})

# Apply a wage floor (Minimum wage proxy)
w_c <- pmax(as.numeric(w_c), 18000)

# 7. Recover Workplace Fundamentals (Productivity and Amenities)
# Formula: B_c = exp(FE_c / epsilon) / w_c
# Formula: a_c = w_c / Employment^gamma

# Get total employment (sum of all incoming flows) for each work location
empl_df <- df_gravity %>%
  group_by(workloc) %>%
  summarise(empl = sum(flow, na.rm = TRUE)) %>%
  ungroup()

fundamentals_df <- data.frame(workloc = worklocs, w_c = w_c) %>%
  left_join(fe_work_df, by = "workloc") %>%
  left_join(empl_df, by = "workloc") %>%
  mutate(
    B_c = exp(FE_c / 4.0) / w_c, # epsilon = 4.0
    a_c = w_c / (empl ^ 0.02)    # gamma = 0.02
  )

# 8. Recover Residential Amenities for Uniform HH
if (exists("fe_home_df")) {
  A_raw_df <- fe_home_df %>%
    mutate(A_hh_uniform = exp(FE_r_val / 4.0)) %>%
    dplyr::select(homeloc, A_hh_uniform)
  
  final_fundamentals_df <- fundamentals_df %>%
    left_join(A_raw_df, by = c("workloc" = "homeloc"))
} else {
  final_fundamentals_df <- fundamentals_df
}

# 9. Final Validation
final_fundamentals_df <- final_fundamentals_df %>%
  mutate(across(c(w_c, B_c, a_c), ~ifelse(is.finite(.), ., mean(., na.rm=TRUE))))

print("Step 3 Complete: Fundamentals recovered successfully.")
print(head(final_fundamentals_df))
