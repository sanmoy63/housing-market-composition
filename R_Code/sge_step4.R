# --- STEP 4: SPATIAL EQUILIBRIUM SOLVER ---

# This script defines the functions required to find the equilibrium 
# prices and populations. It uses a Fixed-Point Iteration method.

# 1. Load Libraries
library(dplyr)
library(tidyr)

# 2. Define Housing Preference Matrix (Beta_ij)
# Structurally calibrated preferences beta_ij from Transaction Value spec
  beta_ij <- matrix(c(
    0.110, 0.545, 0.345,   # Type 1: Singles/Couples <65
    0.024, 0.463, 0.513,   # Type 2: Families <65
    0.189, 0.350, 0.461    # Type 3: Seniors >=65
  ), nrow = 3, ncol = 3, byrow = TRUE)

# 3. Define Housing Expenditure Shares (Alpha_j)
# From Stata global alpha estimates (used indirectly if needed)
alpha_vec <- c(0.2, 0.2, 0.6) 

# 4. Vectorized General Equilibrium Solver
# Implements correct structural economics: Seniors (Type 3) do not commute and receive transfer income.
# Uses full matrix vectorization for optimal speed and numerical stability.

solve_ge_equilibrium <- function(
    fundamentals,      # The 'final_fundamentals_df' from Step 3
    dist_matrix,       # The commuting decay matrix (L x L)
    H_supply,          # Matrix (J x L) of housing supply
    params,            # List of epsilon, gamma, alpha, rho, N_i
    max_iter = 250,
    tol = 1e-6,
    damping = 0.5
) {
  
  L <- nrow(fundamentals)
  I <- 3 # 3 demographic types
  J <- 3 # 3 Housing types
  
  w_c_curr <- fundamentals$w_c
  
  # Starting prices: winsorized prices from Step 3
  # If df is in memory, we winsorize pricem21-3 to get starting values
  if (exists("df_price") && nrow(df_price) == L) {
    winsorize <- function(x, prob = 0.025) {
      q_low <- quantile(x, prob, na.rm = TRUE)
      q_high <- quantile(x, 1 - prob, na.rm = TRUE)
      pmax(pmin(x, q_high), q_low)
    }
    r_jr_curr <- rbind(
      winsorize(df_price$pricem21),
      winsorize(df_price$pricem22),
      winsorize(df_price$pricem23)
    )
  } else {
    r_jr_curr <- matrix(100.0, nrow = J, ncol = L)
  }
  
  a_c <- fundamentals$a_c
  b_c <- fundamentals$B_c
  
  A_ir <- rbind(fundamentals$A_hh1, fundamentals$A_hh2, fundamentals$A_hh3)
  
  total_hh1 <- params$N_i[[1]]
  total_hh2 <- params$N_i[[2]]
  total_hh3 <- params$N_i[[3]]
  
  # Flat transfer wage for Seniors (Type 3)
  # Stata: gen w_hh3_transfer = $ratioworktoold * mwageyoung * 1000
  # We compute it based on the baseline wages and employment weights
  if (exists("empl_base") && exists("w_c_base")) {
    flow2_total <- sum(df$flow_hh1 + df$flow_hh2, na.rm = TRUE)
    mwageyoung <- sum(w_c_base * empl_base) / flow2_total
    w_hh3_transfer <- ratio_work_to_old * mwageyoung
  } else {
    w_hh3_transfer <- 0.7 * mean(w_c_curr)
  }
  
  message("Starting Master GE Solver...")
  
  for (iter in 1:max_iter) {
    w_prev <- w_c_curr
    r_prev <- r_jr_curr
    
    # 1. Price Index Rhh
    R_ir <- matrix(0, nrow = I, ncol = L)
    for (i in 1:I) {
      sum_term <- colSums(beta_ij[i, ] * (r_jr_curr ^ (1 - params$rho)))
      R_ir[i, ] <- sum_term ^ (1 / (1 - params$rho))
    }
    
    # 2. Vectorized Flows & Residential Choice
    # Workers Type 1
    A_R_1 <- A_ir[1, ] / (R_ir[1, ] ^ params$alpha)
    B_w <- b_c * w_prev
    V_1 <- outer(A_R_1^params$epsilon, B_w^params$epsilon, "*") * dist_matrix
    pi_1 <- V_1 / sum(V_1, na.rm = TRUE)
    flow_1 <- pi_1 * total_hh1
    
    # Workers Type 2
    A_R_2 <- A_ir[2, ] / (R_ir[2, ] ^ params$alpha)
    V_2 <- outer(A_R_2^params$epsilon, B_w^params$epsilon, "*") * dist_matrix
    pi_2 <- V_2 / sum(V_2, na.rm = TRUE)
    flow_2 <- pi_2 * total_hh2
    
    # Seniors Type 3 (No commute)
    V_3 <- (A_ir[3, ] * (R_ir[3, ] ^ (-params$alpha))) ^ params$epsilon
    pi_3 <- V_3 / sum(V_3, na.rm = TRUE)
    flow_3 <- pi_3 * total_hh3
    
    # 3. Labor Market Clearing (Update Wages)
    # Summing only workers (Type 1 & 2) in workplace c
    empl_c <- colSums(flow_1) + colSums(flow_2)
    w_new <- a_c * (pmax(empl_c, 1) ^ params$gamma)
    
    # 4. Income updates
    y_hh1_r <- rowSums(flow_1 * matrix(w_c_curr, L, L, byrow = TRUE))
    y_hh2_r <- rowSums(flow_2 * matrix(w_c_curr, L, L, byrow = TRUE))
    y_hh3_r <- flow_3 * w_hh3_transfer
    
    # 5. Price updates (Correct economic indexing)
    r_new <- matrix(0, J, L)
    for (j in 1:J) {
      spending_j <- 0
      # i = 1 (Type 1)
      spending_j <- spending_j + params$alpha * y_hh1_r * (beta_ij[1, j] * r_jr_curr[j, ] ^ (1 - params$rho)) / (R_ir[1, ] ^ (1 - params$rho))
      # i = 2 (Type 2)
      spending_j <- spending_j + params$alpha * y_hh2_r * (beta_ij[2, j] * r_jr_curr[j, ] ^ (1 - params$rho)) / (R_ir[2, ] ^ (1 - params$rho))
      # i = 3 (Type 3)
      spending_j <- spending_j + params$alpha * y_hh3_r * (beta_ij[3, j] * r_jr_curr[j, ] ^ (1 - params$rho)) / (R_ir[3, ] ^ (1 - params$rho))
      
      r_new[j, ] <- spending_j / pmax(H_supply[j, ], 0.01)
    }
    
    # 6. Apply Damping and Check Convergence
    w_c_curr <- (1 - damping) * w_prev + damping * w_new
    r_jr_curr <- (1 - damping) * r_prev + damping * r_new
    
    diff <- max(abs(r_jr_curr - r_prev) / r_prev, na.rm = TRUE)
    if (iter %% 10 == 0) message(sprintf("Iter %d: Convergence = %.8f", iter, diff))
    
    if (diff < tol) {
      message("Convergence achieved in ", iter, " iterations!")
      break
    }
  }
  
  # Format flows as a 3D array [I, L, L] for downstream compatibility
  flows_3d <- array(0, dim = c(I, L, L))
  flows_3d[1, , ] <- pi_1
  flows_3d[2, , ] <- pi_2
  flows_3d[3, , 1] <- pi_3 # Represent Seniors in first column for compatibility
  
  return(list(prices = r_jr_curr, wages = w_c_curr, flows = flows_3d))
}

print("Step 4 Complete: Solver function defined.")