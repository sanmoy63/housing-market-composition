# --- STEP 5: MASTER EXECUTION & COUNTERFACTUAL ---

# This script runs the Baseline model, applies a housing supply shock,
# and compares the results.

# 1. Prepare Matrices for the Solver
message("Assembling and sanitizing matrices for the GE Solver...")

# A. Data Alignment & Validation (STRENGTHENED FIX)
if (!exists("final_fundamentals_df")) stop("final_fundamentals_df is missing. Please run Step 3 first.")

# --- 2. Robust Cleaning of Fundamentals ---
final_fundamentals_df <- final_fundamentals_df %>%
  # 1. Ensure column names are correct
  rename(any_of(c(
    A_hh1 = "A_hh1", A_hh2 = "A_hh2", A_hh3 = "A_hh3"
  ))) %>%
  # 2. Drop any rows where the location ID is NA (CRITICAL)
  filter(!is.na(workloc)) %>%
  # 3. Fill missing numeric values with column medians
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(is.na(.), median(., na.rm = TRUE), .))) %>%
  # 4. Ensure no zeros or negatives in variables that enter logs/denominators
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(. <= 0, 1e-6, .)))

# Refresh master location lists based on the final cleaned set
homelocs <- sort(unique(final_fundamentals_df$workloc))
worklocs <- homelocs
L <- length(homelocs)

# Re-filter and sort fundamentals to match our clean location list
final_fundamentals_df <- final_fundamentals_df %>%
  filter(workloc %in% homelocs) %>%
  arrange(match(workloc, homelocs))

# B. Distance/Friction Matrix (d_rc)
message("Building sanitized Distance Matrix...")
dist_matrix_df <- df_gravity %>%
  mutate(homeloc = as.character(homeloc), workloc = as.character(workloc)) %>%
  dplyr::select(homeloc, workloc, lvldistdecay) %>%
  distinct() %>%
  filter(homeloc %in% homelocs, workloc %in% worklocs)

dist_matrix <- expand.grid(homeloc = homelocs, workloc = worklocs) %>%
  mutate(homeloc = as.character(homeloc), workloc = as.character(workloc)) %>%
  left_join(dist_matrix_df, by = c("homeloc", "workloc")) %>%
  mutate(lvldistdecay = if_else(is.na(lvldistdecay), 1e6, lvldistdecay)) %>%
  pivot_wider(names_from = workloc, values_from = lvldistdecay) %>%
  arrange(match(homeloc, homelocs)) %>%
  dplyr::select(all_of(homelocs)) %>%
  as.matrix()

# C. Housing Supply Matrix (H_supply: J x L)
message("Building sanitized Housing Supply Matrix...")
has_floorspace <- all(c("floorspace1", "floorspace2", "floorspace3") %in% colnames(df))

if (has_floorspace) {
  H_supply_df <- df %>%
    mutate(homeloc = as.character(homeloc)) %>%
    filter(homeloc %in% homelocs) %>%
    dplyr::select(homeloc, floorspaceCBS, floorspace1, floorspace2, floorspace3) %>%
    distinct() %>%
    arrange(match(homeloc, homelocs)) %>%
    mutate(
      fs_sum = floorspace1 + floorspace2 + floorspace3,
      f1 = (floorspace1 / fs_sum) * floorspaceCBS,
      f2 = (floorspace2 / fs_sum) * floorspaceCBS,
      f3 = (floorspace3 / fs_sum) * floorspaceCBS
    ) %>%
    dplyr::select(f1, f2, f3)
} else {
  H_supply_df <- df %>%
    mutate(homeloc = as.character(homeloc)) %>%
    filter(homeloc %in% homelocs) %>%
    group_by(homeloc) %>%
    summarise(
      total_hh = mean(hhunder65total + hhover65, na.rm = TRUE), 
      .groups = "drop"
    ) %>%
    arrange(match(homeloc, homelocs)) %>%
    mutate(
      f1 = total_hh * 0.33 * 81.3,
      f2 = total_hh * 0.33 * 112.0,
      f3 = total_hh * 0.34 * 201.0 
    ) %>%
    dplyr::select(f1, f2, f3)
}

H_supply_baseline <- t(as.matrix(H_supply_df))
H_supply_baseline[is.na(H_supply_baseline) | H_supply_baseline <= 0] <- 1e-6


# FINAL SANITY CHECK - Verbose error reporting
na_fund <- any(is.na(final_fundamentals_df %>% dplyr::select(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3)))
na_dist <- any(is.na(dist_matrix))
na_supp <- any(is.na(H_supply_baseline))

if (na_fund | na_dist | na_supp) {
  cat("\n--- FATAL ERROR DEBUG INFO ---\n")
  cat("NA in Fundamentals: ", na_fund, "\n")
  cat("NA in Distance Matrix: ", na_dist, "\n")
  cat("NA in Housing Supply: ", na_supp, "\n")
  stop("FATAL: NA values detected in solver inputs. Check the debug info above.")
}

# 2. Set Solver Parameters
params <- list(
  epsilon = epsilon,
  gamma = gamma,
  alpha = alpha,
  rho = rho,
  N_i = list(N_subgroups$hh1, N_subgroups$hh2, N_subgroups$hh3)
)

# 3. Run Baseline Equilibrium
message("Running Baseline Equilibrium (3 types)...")
baseline_results <- solve_ge_equilibrium(
  fundamentals = final_fundamentals_df,
  dist_matrix = dist_matrix,
  H_supply = H_supply_baseline,
  params = params,
  max_iter = 150,
  tol = 1e-6,
  damping = 0.5
)

# 4. Apply Counterfactual Shock: Rotterdam Housing Expansion
message("Applying Counterfactual Shock: +50,000 m2 Small, No Garden Housing in Rotterdam (GM0599)...")

shock_loc_name <- "GM0599"
shock_loc_idx <- which(homelocs == shock_loc_name)
if (length(shock_loc_idx) == 0) {
  shock_loc_idx <- which(as.numeric(gsub("[^0-9]", "", homelocs)) == 599)
}

H_supply_cf <- H_supply_baseline
if (length(shock_loc_idx) > 0) {
  total_floorspace <- sum(H_supply_baseline[, shock_loc_idx])
  share_cat1 <- H_supply_baseline[1, shock_loc_idx] / total_floorspace
  
  # Reallocate +10 percentage points of total floorspace to Category 1, conserving total floorspace
  H_supply_cf[1, shock_loc_idx] <- H_supply_baseline[1, shock_loc_idx] * (1 + 0.1 / share_cat1)
  H_supply_cf[2, shock_loc_idx] <- H_supply_baseline[2, shock_loc_idx] * (1 - 0.1 / (1 - share_cat1))
  H_supply_cf[3, shock_loc_idx] <- H_supply_baseline[3, shock_loc_idx] * (1 - 0.1 / (1 - share_cat1))
  
  cat(sprintf("\nRotterdam Housing Stock Reallocation Shock (+10%% points to Category 1):\n"))
  cat(sprintf("  Baseline Stocks (sqm):     Cat 1 = %12.1f, Cat 2 = %12.1f, Cat 3 = %12.1f (Total = %12.1f)\n", 
              H_supply_baseline[1, shock_loc_idx], H_supply_baseline[2, shock_loc_idx], H_supply_baseline[3, shock_loc_idx], total_floorspace))
  cat(sprintf("  Counterfactual Stocks:     Cat 1 = %12.1f, Cat 2 = %12.1f, Cat 3 = %12.1f (Total = %12.1f)\n", 
              H_supply_cf[1, shock_loc_idx], H_supply_cf[2, shock_loc_idx], H_supply_cf[3, shock_loc_idx], sum(H_supply_cf[, shock_loc_idx])))
  cat(sprintf("  Baseline Shares:           Cat 1 = %5.2f%%, Cat 2 = %5.2f%%, Cat 3 = %5.2f%%\n", 
              share_cat1*100, H_supply_baseline[2, shock_loc_idx]/total_floorspace*100, H_supply_baseline[3, shock_loc_idx]/total_floorspace*100))
  cat(sprintf("  Counterfactual Shares:     Cat 1 = %5.2f%%, Cat 2 = %5.2f%%, Cat 3 = %5.2f%%\n", 
              H_supply_cf[1, shock_loc_idx]/total_floorspace*100, H_supply_cf[2, shock_loc_idx]/total_floorspace*100, H_supply_cf[3, shock_loc_idx]/total_floorspace*100))
} else {
  warning("Shock location Rotterdam not found!")
}

# 5. Run Counterfactual Equilibrium
message("Running Counterfactual Equilibrium (3 types)...")
cf_results <- solve_ge_equilibrium(
  fundamentals = final_fundamentals_df,
  dist_matrix = dist_matrix,
  H_supply = H_supply_cf,
  params = params,
  max_iter = 150,
  tol = 1e-6,
  damping = 0.5
)

# 6. Analyze and Compare Results
message("\n--- RESULTS ANALYSIS ---")

if (length(shock_loc_idx) > 0) {
  p_base <- baseline_results$prices[, shock_loc_idx]
  p_cf <- cf_results$prices[, shock_loc_idx]
  p_change <- (p_cf / p_base - 1) * 100
  
  cat(sprintf("\nPrice Effects in %s:\n", shock_loc_name))
  cat(sprintf("  Category 1 (Small, No Garden):   %.2f%%\n", p_change[1]))
  cat(sprintf("  Category 2 (Small, With Garden): %.2f%%\n", p_change[2]))
  cat(sprintf("  Category 3 (Large):              %.2f%%\n", p_change[3]))
}

pop_base_r <- (colSums(baseline_results$flows[1,,]) * params$N_i[[1]] +
               colSums(baseline_results$flows[2,,]) * params$N_i[[2]] +
               colSums(baseline_results$flows[3,,]) * params$N_i[[3]])
               
pop_cf_r <- (colSums(cf_results$flows[1,,]) * params$N_i[[1]] +
             colSums(cf_results$flows[2,,]) * params$N_i[[2]] +
             colSums(cf_results$flows[3,,]) * params$N_i[[3]])

total_pop_change <- (pop_cf_r / pop_base_r - 1) * 100

results_summary <- data.frame(
  Location = homelocs,
  Base_Price_Cat1 = baseline_results$prices[1, ],
  CF_Price_Cat1 = cf_results$prices[1, ],
  Price_Change_Cat1_Pct = (cf_results$prices[1, ] / baseline_results$prices[1, ] - 1) * 100,
  Base_Price_Cat2 = baseline_results$prices[2, ],
  CF_Price_Cat2 = cf_results$prices[2, ],
  Price_Change_Cat2_Pct = (cf_results$prices[2, ] / baseline_results$prices[2, ] - 1) * 100,
  Base_Price_Cat3 = baseline_results$prices[3, ],
  CF_Price_Cat3 = cf_results$prices[3, ],
  Price_Change_Cat3_Pct = (cf_results$prices[3, ] / baseline_results$prices[3, ] - 1) * 100,
  Base_Wage = baseline_results$wages,
  CF_Wage = cf_results$wages,
  Wage_Change_Pct = (cf_results$wages / baseline_results$wages - 1) * 100,
  Pop_Change_Pct = total_pop_change
)

print("Top 10 Locations by Population Change:")
print(head(results_summary[order(-abs(results_summary$Pop_Change_Pct)), ], 10))

# Save results to a CSV file
readr::write_csv(results_summary, "results/sge_equilibrium_results.csv")
message("Saved equilibrium housing prices and wages to 'results/sge_equilibrium_results.csv'")

message("\nFull simulation complete.")