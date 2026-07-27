# --- replicate_table3_4.R ---
# Replicates Table 3.4 of the ESE paper: Welfare Effects of Expanding Housing Supply by Segment

library(dplyr)
library(tidyr)
library(readr)

# 1. SETUP: Source the core SGE scripts to load parameters, fundamentals, and solver
cat("Loading Base SGE Framework...\n")
source("R_Code/sge_step1.R", local = TRUE)
source("R_Code/sge_step2.R", local = TRUE)
source("R_Code/sge_step3.R", local = TRUE)
source("R_Code/sge_step4.R", local = TRUE)

# Prepare Clean Inputs (mirroring sge_step5.R setup)
final_fundamentals_df <- final_fundamentals_df %>%
  rename(any_of(c(A_hh1 = "A_hh1", A_hh2 = "A_hh2", A_hh3 = "A_hh3"))) %>%
  filter(!is.na(workloc)) %>%
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(is.na(.), median(., na.rm = TRUE), .))) %>%
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(. <= 0, 1e-6, .)))

homelocs <- sort(unique(final_fundamentals_df$workloc))
worklocs <- homelocs
L <- length(homelocs)

final_fundamentals_df <- final_fundamentals_df %>%
  filter(workloc %in% homelocs) %>%
  arrange(match(workloc, homelocs))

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

H_supply_baseline <- t(as.matrix(H_supply_df))
H_supply_baseline[is.na(H_supply_baseline) | H_supply_baseline <= 0] <- 1e-6

params <- list(
  epsilon = epsilon,
  gamma = gamma,
  alpha = alpha,
  rho = rho,
  N_i = list(N_subgroups$hh1, N_subgroups$hh2, N_subgroups$hh3)
)

# 2. BASELINE GE
cat("\nRunning Baseline Equilibrium...\n")
base_res <- solve_ge_equilibrium(
  fundamentals = final_fundamentals_df,
  dist_matrix = dist_matrix,
  H_supply = H_supply_baseline,
  params = params,
  max_iter = 250,
  tol = 1e-6,
  damping = 0.5
)

# Function to compute population-weighted metrics (matches Stata modelOCT25.do logic)
compute_welfare_metrics <- function(res, is_baseline = FALSE) {
  flows <- res$flows
  prices <- res$prices
  wages <- res$wages
  b_c <- final_fundamentals_df$B_c
  A_ir <- rbind(final_fundamentals_df$A_hh1, final_fundamentals_df$A_hh2, final_fundamentals_df$A_hh3)
  
  # Compute R_ir (Price Index)
  R_ir <- matrix(0, nrow = 3, ncol = L)
  # beta_ij is hardcoded in sge_step4.R, let's redefine it here to be safe
  beta_ij <- matrix(c(
    0.110, 0.545, 0.345,   # Type 1: Singles/Couples <65
    0.024, 0.463, 0.513,   # Type 2: Families <65
    0.189, 0.350, 0.461    # Type 3: Seniors >=65
  ), nrow = 3, ncol = 3, byrow = TRUE)
  
  for (i in 1:3) {
    sum_term <- colSums(beta_ij[i, ] * (prices ^ (1 - rho)))
    R_ir[i, ] <- sum_term ^ (1 / (1 - rho))
  }
  
  metrics <- list()
  for (hh in 1:3) {
    if (hh %in% 1:2) {
      # For workers: sum over r, c
      # Total Utility U
      # According to Stata, Uhh1 = sum( flow * lvldistdecay * b_c^eps * w_c^eps * Ahh^eps * R^(-alpha*eps) )
      U_mat <- matrix(0, L, L)
      for (r in 1:L) {
        for (c in 1:L) {
          U_mat[r, c] <- flows[hh, r, c] * dist_matrix[r, c] * (b_c[c]^epsilon) * (wages[c]^epsilon) * (A_ir[hh, r]^epsilon) * (R_ir[hh, r]^(-alpha*epsilon))
        }
      }
      metrics[[paste0("U_", hh)]] <- sum(U_mat)
      
      # R (House Price Index) weighted
      R_mat <- matrix(0, L, L)
      for(r in 1:L) R_mat[r, ] <- flows[hh, r, ] * R_ir[hh, r]
      metrics[[paste0("R_", hh)]] <- sum(R_mat)
      
      # A (Residential Amenity) weighted
      A_mat <- matrix(0, L, L)
      for(r in 1:L) A_mat[r, ] <- flows[hh, r, ] * (A_ir[hh, r]^epsilon)
      metrics[[paste0("A_", hh)]] <- sum(A_mat)
      
      # Y (Wage) weighted
      Y_mat <- matrix(0, L, L)
      for(c in 1:L) Y_mat[, c] <- flows[hh, , c] * wages[c]
      metrics[[paste0("Y_", hh)]] <- sum(Y_mat)
      
      # B (Job Amenity) weighted
      B_mat <- matrix(0, L, L)
      for(c in 1:L) B_mat[, c] <- flows[hh, , c] * (b_c[c]^epsilon)
      metrics[[paste0("B_", hh)]] <- sum(B_mat)
      
      # kappa (Commuting) weighted
      kappa_mat <- flows[hh, , ] * dist_matrix
      metrics[[paste0("kappa_", hh)]] <- sum(kappa_mat)
      
    } else {
      # For Seniors (hh=3)
      U_vec <- rep(0, L)
      for (r in 1:L) {
        U_vec[r] <- flows[hh, r, 1] * (A_ir[hh, r]^epsilon) * (R_ir[hh, r]^(-alpha*epsilon))
      }
      metrics[[paste0("U_", hh)]] <- sum(U_vec)
      
      R_vec <- flows[hh, , 1] * R_ir[hh, ]
      metrics[[paste0("R_", hh)]] <- sum(R_vec)
      
      A_vec <- flows[hh, , 1] * (A_ir[hh, ]^epsilon)
      metrics[[paste0("A_", hh)]] <- sum(A_vec)
      
      # Fill with NA for non-applicable components
      metrics[[paste0("Y_", hh)]] <- NA
      metrics[[paste0("B_", hh)]] <- NA
      metrics[[paste0("kappa_", hh)]] <- NA
    }
  }
  return(metrics)
}

base_metrics <- compute_welfare_metrics(base_res, is_baseline = TRUE)

# 3. COUNTERFACTUAL SCENARIOS
welfare_table <- data.frame()

# Total aggregate housing supply in the nation
aggregate_supply <- sum(H_supply_baseline)

for (space in 1:3) {
  cat(sprintf("\n--- Running Counterfactual: Expansion of Type %d ---\n", space))
  
  # Calculate scalar factor to increase segment 'space' such that aggregate supply increases by 1%
  target_addition <- 0.01 * aggregate_supply
  segment_supply <- sum(H_supply_baseline[space, ])
  factor_increase <- target_addition / segment_supply
  
  cat(sprintf("Total Aggregate Housing: %.0f\n", aggregate_supply))
  cat(sprintf("Segment %d Supply: %.0f\n", space, segment_supply))
  cat(sprintf("Multiplier to achieve +1%% aggregate: %.4f (+%.2f%% segment growth)\n", 1+factor_increase, factor_increase*100))
  
  # Apply shock
  H_supply_cf <- H_supply_baseline
  H_supply_cf[space, ] <- H_supply_baseline[space, ] * (1 + factor_increase)
  
  # Solve GE
  cf_res <- solve_ge_equilibrium(
    fundamentals = final_fundamentals_df,
    dist_matrix = dist_matrix,
    H_supply = H_supply_cf,
    params = params,
    max_iter = 250,
    tol = 1e-6,
    damping = 0.5
  )
  
  cf_metrics <- compute_welfare_metrics(cf_res)
  
  # Construct row for each demographic
  for (hh in 1:3) {
    if (hh %in% 1:2) {
      row <- data.frame(
        Scenario = space,
        HH_Type = hh,
        U = (cf_metrics[[paste0("U_", hh)]] / base_metrics[[paste0("U_", hh)]] - 1) * 100,
        R = (cf_metrics[[paste0("R_", hh)]] / base_metrics[[paste0("R_", hh)]] - 1) * 100,
        A = (cf_metrics[[paste0("A_", hh)]] / base_metrics[[paste0("A_", hh)]] - 1) * 100,
        Y = (cf_metrics[[paste0("Y_", hh)]] / base_metrics[[paste0("Y_", hh)]] - 1) * 100,
        B = (cf_metrics[[paste0("B_", hh)]] / base_metrics[[paste0("B_", hh)]] - 1) * 100,
        kappa = (cf_metrics[[paste0("kappa_", hh)]] / base_metrics[[paste0("kappa_", hh)]] - 1) * 100
      )
    } else {
      row <- data.frame(
        Scenario = space,
        HH_Type = hh,
        U = (cf_metrics[[paste0("U_", hh)]] / base_metrics[[paste0("U_", hh)]] - 1) * 100,
        R = (cf_metrics[[paste0("R_", hh)]] / base_metrics[[paste0("R_", hh)]] - 1) * 100,
        A = (cf_metrics[[paste0("A_", hh)]] / base_metrics[[paste0("A_", hh)]] - 1) * 100,
        Y = NA,
        B = NA,
        kappa = NA
      )
    }
    welfare_table <- rbind(welfare_table, row)
  }
}

# 4. FORMAT AND EXPORT
welfare_table <- welfare_table %>%
  mutate(across(c(U, R, A, Y, B, kappa), ~round(., 2)))

cat("\n\n=======================================================\n")
cat("          WELFARE DECOMPOSITION TABLE (TABLE 3.4)      \n")
cat("=======================================================\n")
print(welfare_table)

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
write_csv(welfare_table, "results/tables/Table3_4_Replication.csv")
cat("\nSaved formatted table to results/tables/Table3_4_Replication.csv\n")
