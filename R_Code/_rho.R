#### Import Library ####
myPACs <- c('dplyr', 'haven', 'fixest', 'tidyr')
InstalledPACs <- names(installed.packages()[,'Package'])
InstallThesePACs <- myPACs[!myPACs %in% InstalledPACs]
if (length(InstallThesePACs) > 0) install.packages(InstallThesePACs, repos = "http://cran.us.r-project.org")

library(dplyr)
library(haven)
library(fixest)
library(tidyr)



# 1. LOAD THE .SAV FILE OF THE NVM ---------------------------------------------
df_woon <- read_sav("Housingdemographics/NVM25/WoON2024_e_1.0.sav")


# 2. CREATE HOUSING TYPE CATEGORIES (j)----------------------------------

df_woon <- df_woon %>%
  mutate(
    hous_typ = case_when(
      # Modern (1995+) with good space (100m²+) OR any era with large space (150m²+)
      (bouwjaar12 >= 9 & OPPW >= 4) | (OPPW >= 5) ~ "Family_Housing",
      
      # Medium era (1945-1995) with manageable size (75-150m²)
      bouwjaar12 %in% 4:8 & OPPW %in% 3:4 ~ "Retiree_Housing",
      
      
      TRUE ~ "Single_Housing"
    )
  )


table(df_woon$hous_typ)



# 3. CREATE HOUSEHOLD TYPE CATEGORIES (i) -------------------------------------
table(df_woon$kind)
table(df_woon$lfthh7)

# Create a single household type variable
df_woon <- df_woon %>% 
  mutate(
    hh_kids = ifelse(kind == 1, 1, 0),
    hh_nokids = ifelse(kind == 0 & lfthh7 %in% c(1,2,3,4,5), 1, 0),
    pensioners = ifelse(kind == 0 & lfthh7 %in% c(6,7), 1, 0)
  )


df_woon <- df_woon %>% 
  mutate(hh_typ = case_when(
    hh_kids == 1 ~ "hh_kids",
    hh_nokids == 1 ~ "hh_nokids",
    pensioners == 1 ~ "pensioners",
    TRUE ~ "NA"
  ))


table(df_woon$hh_typ)

xtabs(~ hous_typ + hh_typ, data = df_woon)

# 4. CALCULATE HOUSEHOLD EXPENDITURE SHARES (s_ijr) ---------------------------------------


# This is how we defined approx_sq_m earlier:
df_woon <- df_woon %>%
  mutate(
    approx_sq_m = case_when(
      OPPW == 1 ~ 37.5,    # <50 m² -> midpoint 37.5
      OPPW == 2 ~ 62.5,    # 50-75 m² -> midpoint 62.5
      OPPW == 3 ~ 87.5,    # 75-100 m² -> midpoint 87.5
      OPPW == 4 ~ 125,     # 100-150 m² -> midpoint 125
      OPPW == 5 ~ 200,     # 150-250 m² -> midpoint 200
      OPPW == 6 ~ 300,     # >=250 m² -> assume 300
      TRUE ~ NA_real_
    )
  )





# Calculate precise expenditure using OPPW category midpoints
df_estimation <- df_woon %>%
  filter(!is.na(hh_typ) & !is.na(hous_typ) & !is.na(aankprs) & !is.na(OPPW)) %>%
  mutate(
    # Calculate price per square meter from purchase price and OPPW midpoint
    price_m2 = aankprs / approx_sq_m,
    log_price_m2 = log(price_m2),
    
    # Calculate total expenditure using OPPW midpoint × price per m²
    total_expenditure = price_m2 * approx_sq_m
  )

print("Data preparation summary:")
cat("Total households:", nrow(df_estimation), "\n")
cat("Average price per m²:", mean(df_estimation$price_m2, na.rm = TRUE), "\n")
cat("Average total expenditure:", mean(df_estimation$total_expenditure, na.rm = TRUE), "\n")

# Check distribution by OPPW categories
oppw_summary <- df_estimation %>%
  group_by(OPPW) %>%
  summarise(
    n = n(),
    avg_price_m2 = mean(price_m2, na.rm = TRUE),
    avg_total_exp = mean(total_expenditure, na.rm = TRUE),
    avg_sq_m = mean(approx_sq_m, na.rm = TRUE),
    .groups = 'drop'
  )

print("OPPW category summary:")
print(oppw_summary)











# Calculate total expenditure by household type × region
total_expenditure_ir <- df_estimation %>%
  group_by(hh_typ, corop) %>%
  summarise(
    total_expenditure_ir = sum(total_expenditure, na.rm = TRUE),
    .groups = 'drop'
  )

# Calculate expenditure by household type, region, and housing type
expenditure_ijr <- df_estimation %>%
  group_by(hh_typ, corop, hous_typ) %>%
  summarise(
    expenditure_ijr = sum(total_expenditure, na.rm = TRUE),
    n_households = n(),
    avg_price_m2 = mean(price_m2, na.rm = TRUE),
    avg_sq_m = mean(approx_sq_m, na.rm = TRUE),
    .groups = 'drop'
  )

# Merge to calculate expenditure shares
df_estimation_shares <- expenditure_ijr %>%
  left_join(total_expenditure_ir, by = c("hh_typ", "corop")) %>%
  mutate(
    s_ijr = expenditure_ijr / total_expenditure_ir,
    log_s_ijr = log(s_ijr),
    log_price = log(avg_price_m2)
  ) %>%
  filter(s_ijr > 0 & !is.na(s_ijr) & is.finite(log_s_ijr))  # Remove problematic observations

print("Expenditure shares dataset:")
cat("Observations:", nrow(df_estimation_shares), "\n")
cat("Average expenditure share:", mean(df_estimation_shares$s_ijr), "\n")
cat("Range of expenditure shares: [", min(df_estimation_shares$s_ijr), ",", max(df_estimation_shares$s_ijr), "]\n")












# Create fixed effects
df_estimation_shares <- df_estimation_shares %>%
  mutate(
    fe_ij = as.factor(paste(hh_typ, hous_typ, sep = "::")),
    fe_ir = as.factor(paste(hh_typ, corop, sep = "::"))
  )

# Run the regression
model_opwp <- feols(
  log_s_ijr ~ log_price | fe_ij + fe_ir,
  cluster = ~ corop,
  data = df_estimation_shares
)

# Display results
summary(model_opwp)

# Extract ρ estimate
if(length(coef(model_opwp)) > 0) {
  # In the CES specification, expenditure share is: s = beta * (p/R)^(1-rho)
  # Taking logs: log(s) = (1-rho)*log(p) + log(beta) - (1-rho)*log(R)
  # So the price coefficient is theta = 1 - rho, meaning rho = 1 - theta.
  theta <- coef(model_opwp)[1]
  rho_estimate <- 1 - theta
  rho_se <- sqrt(vcov(model_opwp)[1,1])
  rho_ci_lower <- rho_estimate - 1.96 * rho_se
  rho_ci_upper <- rho_estimate + 1.96 * rho_se
  
  print("=== ρ ESTIMATION RESULTS (USING OPPW MIDPOINTS) ===")
  print(paste("Recovered coefficient theta (1 - rho):", round(theta, 3)))
  print(paste("ρ (elasticity of substitution = 1 - theta):", round(rho_estimate, 3)))
  print(paste("Standard error:", round(rho_se, 3)))
  print(paste("95% CI: [", round(rho_ci_lower, 3), ",", round(rho_ci_upper, 3), "]"))
  print(paste("t-statistic:", round(theta/rho_se, 3)))
  print(paste("p-value:", round(2 * pt(-abs(theta/rho_se), df = nrow(df_estimation_shares) - 1), 4)))
} else {
  print("Model did not converge")
  rho_estimate <- NA
}









# Extract β parameters from fixed effects
fixed_effects <- fixef(model_opwp)

# Fix the rename issue - use a more robust approach
if("fe_ij" %in% names(fixed_effects)) {
  # Process fixed effects to get β - USING CORRECT DOUBLE COLON SEPARATOR
  beta_from_fe <- data.frame(
    fe_ij = names(fixed_effects$fe_ij),
    gamma_ij = as.numeric(fixed_effects$fe_ij),
    stringsAsFactors = FALSE
  )
  
  beta_from_fe <- beta_from_fe %>%
    separate(fe_ij, into = c("hh_typ", "hous_typ"), sep = "::") %>%
    mutate(
      beta_unnormalized = exp(gamma_ij)
    ) %>%
    group_by(hh_typ) %>%
    mutate(
      beta_normalized = beta_unnormalized / sum(beta_unnormalized)
    ) %>%
    ungroup()
  
  # Create beta matrix
  beta_matrix <- beta_from_fe %>%
    select(hh_typ, hous_typ, beta_normalized) %>%
    pivot_wider(
      names_from = hous_typ,
      values_from = beta_normalized
    )
  
  print("β matrix from fixed effects (using OPPW midpoints):")
  print(beta_matrix)
  
  # Validate sums to 1
  validation <- beta_from_fe %>%
    group_by(hh_typ) %>%
    summarise(sum_beta = sum(beta_normalized))
  
  print("Validation (should sum to 1):")
  print(validation)
  
} else {
  print("Fixed effects for fe_ij not found - using direct calculation")
  
  # Fallback: direct calculation from expenditure shares
  beta_direct <- df_estimation_shares %>%
    group_by(hh_typ, hous_typ) %>%
    summarise(
      avg_share = mean(s_ijr, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    group_by(hh_typ) %>%
    mutate(
      beta_normalized = avg_share / sum(avg_share)
    ) %>%
    ungroup()
  
  beta_matrix <- beta_direct %>%
    select(hh_typ, hous_typ, beta_normalized) %>%
    pivot_wider(
      names_from = hous_typ,
      values_from = beta_normalized
    )
  
  print("β matrix from direct calculation:")
  print(beta_matrix)
  
  beta_from_fe <- beta_direct
}
