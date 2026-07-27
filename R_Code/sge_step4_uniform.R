# --- STEP 4: SPATIAL EQUILIBRIUM SOLVER ---

# This script defines the functions required to find the equilibrium 
# prices and populations. It uses a Fixed-Point Iteration method.

# 1. Load Libraries
library(dplyr)
library(tidyr)

# 2. Define Housing Preference Matrix (Beta_ij)
# Calculated as population-weighted average of the original 3 household types
# Weights: 3371162, 2481342, 2437364 -> proportions ~0.407, 0.299, 0.294
# HH1 betas: c(0.4, 0.4, 0.2)
# HH2 betas: c(0.3, 0.1, 0.6)
# HH3 betas: c(0.5, 0.2, 0.3)
# Weighted average:
beta_ij <- matrix(c(
  0.3857632, 0.4378309, 0.1764060
), nrow = 1, ncol = 3, byrow = TRUE)

# 3. Define Housing Expenditure Shares (Alpha_j)
# From Stata global alpha estimates (used indirectly if needed)
alpha_vec <- 0.3 

# 4. Define Solver Helper Functions

# 4.1. Housing Price Index (R_ir)
# R_ir = [ sum_j (beta_ij * r_jr^(1-rho)) ] ^ (1/(1-rho))
calculate_R_index <- function(r_jr, beta_ij, rho) {
  I <- nrow(beta_ij)
  L <- ncol(r_jr)
  R_ir <- matrix(0, nrow = I, ncol = L)
  
  for (i in 1:I) {
    # Calculate weighted sum for each residence location r
    sum_term <- colSums(beta_ij[i, ] * (r_jr ^ (1 - rho)))
    R_ir[i, ] <- sum_term ^ (1 / (1 - rho))
  }
  return(R_ir)
}

# 4.2. Commuting & Location Choice (Pi_irc)
# Pi_irc = V_irc^epsilon / Sum(V^epsilon)
calculate_location_probs <- function(w_c, R_ir, A_ir, B_c, d_rc, epsilon, alpha_total, I, L) {
  pi_irc <- array(0, dim = c(I, L, L))
  
  for (i in 1:I) {
    # Numerator components: A_ir[r] * B_c[c] * w_c[c]
    # Denominator components: d_rc[r,c] * R_ir[i,r]^alpha
    
    # Vectorized matrix construction
    A_R_term <- A_ir[i, ] / (R_ir[i, ] ^ alpha_total)
    B_w_term <- B_c * w_c
    
    V_pow <- (outer(A_R_term, B_w_term, "*") / d_rc) ^ epsilon
    
    # Normalize to probabilities
    total_utility <- sum(V_pow, na.rm = TRUE)
    if (total_utility > 0) {
      pi_irc[i, , ] <- V_pow / total_utility
    }
  }
  return(pi_irc)
}

# 5. Main Solver Function
solve_ge_equilibrium <- function(
    fundamentals,      # The 'final_fundamentals_df' from Step 3
    dist_matrix,       # The 'd_rc_inv' matrix
    H_supply,          # Matrix (J x L) of housing supply
    params,            # List of epsilon, gamma, alpha, rho, N_i
    max_iter = 100,
    tol = 1e-6,
    damping = 0.5
) {
  
  L <- nrow(fundamentals)
  I <- 1 # Uniform demographic
  J <- 3 # 3 Housing types
  
  # Extract fundamentals into vectors/matrices
  w_c_current <- fundamentals$w_c
  a_c <- fundamentals$a_c
  B_c <- fundamentals$B_c
  # Residential amenities matrix
  A_ir <- matrix(0, nrow = I, ncol = L)
  A_ir[1, ] <- fundamentals$A_hh_uniform
  
  # Initialize prices
  r_jr_current <- matrix(100, nrow = J, ncol = L) 
  
  message("Starting GE Solver...")
  
  for (iter in 1:max_iter) {
    w_prev <- w_c_current
    r_prev <- r_jr_current
    
    # 1. Update Price Index
    R_ir <- calculate_R_index(r_jr_current, beta_ij, params$rho)
    
    # 2. Update Flows
    pi_irc <- calculate_location_probs(
      w_c_current, R_ir, A_ir, B_c, dist_matrix, 
      params$epsilon, params$alpha, I, L
    )
    
    # 3. Labor Market Clearing (Update Wages)
    L_c <- params$N_i[1] * colSums(pi_irc[1, , ])
    w_new <- a_c * (pmax(L_c, 1) ^ params$gamma)
    
    # 4. Housing Market Clearing (Update Prices)
    r_new <- matrix(0, J, L)
    for (r in 1:L) {
      # Income of residents in r
      inc_r <- numeric(I)
      inc_r[1] <- sum(pi_irc[1, r, ] * params$N_i[1] * w_c_current)
      
      for (j in 1:J) {
        # Total spending on housing type j in location r
        spending_j <- 0
        for (i in 1:I) {
          # CES demand share
          share_j <- (beta_ij[i, j] * r_jr_current[j, r]^(1 - params$rho)) / (R_ir[i, r]^(1 - params$rho))
          spending_j <- spending_j + (params$alpha * inc_r[i] * share_j)
        }
        # Price = Spending / Supply
        r_new[j, r] <- spending_j / pmax(H_supply[j, r], 0.01)
      }
    }
    
    # 5. Apply Damping and Check Convergence
    w_c_current <- (1 - damping) * w_prev + damping * w_new
    r_jr_current <- (1 - damping) * r_prev + damping * r_new
    
    diff <- max(abs(r_jr_current - r_prev) / r_prev, na.rm = TRUE)
    if (iter %% 5 == 0) message(sprintf("Iter %d: Convergence = %.8f", iter, diff))
    
    if (diff < tol) {
      message("Convergence achieved!")
      break
    }
  }
  
  return(list(prices = r_jr_current, wages = w_c_current, flows = pi_irc))
}

print("Step 4 Complete: Solver function defined.")
