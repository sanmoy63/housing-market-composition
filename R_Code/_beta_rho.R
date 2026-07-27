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
cat("\n--- Loading WoON 2024 Microdata ---\n")
df_woon <- read_sav("Housingdemographics/NVM25/WoON2024_e_1.0.sav")

# --- Step 1: Categorize Households and Housing Types ---
df_woon_fin <- df_woon %>%
  mutate(
    # 1. Household Types (i) 
    # lfthh7 <= 5 is age < 65.
    # kind: 0 = no minor kids, 1 = minor kids.
    hhtype = case_when(
      lfthh7 <= 5 & kind == 0 ~ 1, # <65, no children
      lfthh7 <= 5 & kind == 1 ~ 2, # <65, children
      lfthh7 > 5              ~ 3, # >=65 (Seniors)
      TRUE ~ NA_integer_
    ),
    
    # 2. Housing Categories (j) 
    # Category 1: Small (<150m2), no garden -> OPPW <= 4 & balktuin2 == 2
    # Category 2: Small (<150m2), garden    -> OPPW <= 4 & balktuin2 == 1
    # Category 3: Large (>=150m2)           -> OPPW > 4
    house_catg = case_when(
      OPPW <= 4 & balktuin2 == 2 ~ 1, 
      OPPW <= 4 & balktuin2 == 1 ~ 2, 
      OPPW > 4                   ~ 3, 
      TRUE ~ NA_integer_
    ),
    
    # 3. Floor space midpoints based on OPPW categories
    surface = case_when(
      OPPW == 1 ~ 35,
      OPPW == 2 ~ 62.5,
      OPPW == 3 ~ 87.5,
      OPPW == 4 ~ 125,
      OPPW == 5 ~ 200,
      OPPW == 6 ~ 300,
      TRUE ~ NA_real_
    ),
    
    # 4. Expenditure and value variables
    totalhousingexpense = as.numeric(totwlw_rn),
    rent = as.numeric(khuur),
    netrent = as.numeric(nhuur_rn),
    salesvalue = as.numeric(verkwaar),
    transaction_value = if_else(!is.na(aankprs) & aankprs > 0, as.numeric(aankprs), NA_real_),
    
    # 5. Prices per square meter
    pricem2_trans = transaction_value / surface,
    pricem2_sale = salesvalue / surface,
    rentm2 = rent / surface,
    
    weegint = round(hweegwon),
    location = as.factor(corop)
  ) %>%
  filter(!is.na(hhtype), !is.na(house_catg), !is.na(location))

# Winsorization function (1% trim at top and bottom as in woonsurvey.do)
winsorize <- function(x, p = 0.01) {
  if (all(is.na(x))) return(x)
  q_low <- quantile(x, p, na.rm = TRUE)
  q_high <- quantile(x, 1 - p, na.rm = TRUE)
  x[x < q_low] <- q_low
  x[x > q_high] <- q_high
  return(x)
}

# Winsorize pricing and expenditure variables (1% top/bottom)
vars_to_winsor <- c("totalhousingexpense", "rent", "netrent", "salesvalue", "transaction_value", "pricem2_trans", "pricem2_sale", "rentm2")
for(v in vars_to_winsor) {
  df_woon_fin[[v]] <- winsorize(df_woon_fin[[v]], 0.01)
}

# --- Step 2: Cell-Level Collapse with Weights ---
cat("\n--- Collapsing Data to COROP-Household-Housing Cells ---\n")
df_collapsed <- df_woon_fin %>%
  group_by(location, hhtype, house_catg) %>%
  summarise(
    pricem2_trans = weighted.mean(pricem2_trans, w = weegint, na.rm = TRUE),
    pricem2_sale = weighted.mean(pricem2_sale, w = weegint, na.rm = TRUE),
    rentm2 = weighted.mean(rentm2, w = weegint, na.rm = TRUE),
    weegint_sum = sum(weegint, na.rm = TRUE),
    totalhousingexpense = sum(totalhousingexpense * weegint, na.rm = TRUE),
    salesvalue = sum(salesvalue * weegint, na.rm = TRUE),
    transaction_value = sum(transaction_value * weegint, na.rm = TRUE),
    rent = sum(rent * weegint, na.rm = TRUE),
    surface = sum(surface * weegint, na.rm = TRUE),
    .groups = 'drop'
  )

# Calculate location-house category average prices weighted by weegint
df_price_r_j <- df_woon_fin %>%
  group_by(location, house_catg) %>%
  summarise(
    meanpricem2_trans = weighted.mean(pricem2_trans, w = weegint, na.rm = TRUE),
    meanpricem2_sale = weighted.mean(pricem2_sale, w = weegint, na.rm = TRUE),
    meanrentm2 = weighted.mean(rentm2, w = weegint, na.rm = TRUE),
    .groups = 'drop'
  )

# Join back to collapsed cell dataset
df_cell <- df_collapsed %>%
  left_join(df_price_r_j, by = c("location", "house_catg"))

# Calculate the leave-one-out instruments for the three price definitions
df_cell <- df_cell %>%
  group_by(location, house_catg) %>%
  mutate(
    instrument_trans = case_when(
      hhtype == 1 ~ weighted.mean(pricem2_trans[hhtype != 1], w = weegint_sum[hhtype != 1], na.rm = TRUE),
      hhtype == 2 ~ weighted.mean(pricem2_trans[hhtype != 2], w = weegint_sum[hhtype != 2], na.rm = TRUE),
      hhtype == 3 ~ weighted.mean(pricem2_trans[hhtype != 3], w = weegint_sum[hhtype != 3], na.rm = TRUE),
      TRUE ~ NA_real_
    ),
    instrument_sale = case_when(
      hhtype == 1 ~ weighted.mean(pricem2_sale[hhtype != 1], w = weegint_sum[hhtype != 1], na.rm = TRUE),
      hhtype == 2 ~ weighted.mean(pricem2_sale[hhtype != 2], w = weegint_sum[hhtype != 2], na.rm = TRUE),
      hhtype == 3 ~ weighted.mean(pricem2_sale[hhtype != 3], w = weegint_sum[hhtype != 3], na.rm = TRUE),
      TRUE ~ NA_real_
    ),
    instrument_rent = case_when(
      hhtype == 1 ~ weighted.mean(rentm2[hhtype != 1], w = weegint_sum[hhtype != 1], na.rm = TRUE),
      hhtype == 2 ~ weighted.mean(rentm2[hhtype != 2], w = weegint_sum[hhtype != 2], na.rm = TRUE),
      hhtype == 3 ~ weighted.mean(rentm2[hhtype != 3], w = weegint_sum[hhtype != 3], na.rm = TRUE),
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()

# Filter out rows with non-positive values before taking logs
df_cell_filtered <- df_cell %>%
  filter(
    totalhousingexpense > 0, salesvalue > 0, transaction_value > 0, rent > 0, surface > 0,
    meanpricem2_trans > 0, meanpricem2_sale > 0, meanrentm2 > 0,
    instrument_trans > 0, instrument_sale > 0, instrument_rent > 0
  ) %>%
  mutate(
    y_trans = log(transaction_value),
    y_sale = log(salesvalue),
    y_surface = log(surface),
    y_rent = log(rent),
    y_expense = log(totalhousingexpense),
    
    lpricem2_trans = log(meanpricem2_trans),
    lpricem2_sale = log(meanpricem2_sale),
    lrentm2 = log(meanrentm2),
    
    linstrument_trans = log(instrument_trans),
    linstrument_sale = log(instrument_sale),
    linstrument_rent = log(instrument_rent)
  ) %>%
  filter(
    is.finite(y_trans), is.finite(y_sale), is.finite(y_surface), is.finite(y_rent), is.finite(y_expense),
    is.finite(lpricem2_trans), is.finite(lpricem2_sale), is.finite(lrentm2),
    is.finite(linstrument_trans), is.finite(linstrument_sale), is.finite(linstrument_rent)
  )

# Filter out singletons to avoid length mismatch with residuals
df_cell_reg <- df_cell_filtered %>%
  group_by(hhtype, location) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  mutate(fe_ij = as.factor(paste(hhtype, house_catg, sep = "::")))

# ==============================================================================
# STEP 3A: TWO-STEP REGRESSIONS FOR TABLE 2 REPLICATION
# ==============================================================================
cat("\n--- Running OLS and IV Regressions for Substitution Elasticity (rho) ---\n")

# --- SPECIFICATION 1: TRANSACTION VALUE (Columns 1 & 2) ---
model_resid_trans <- feols(y_trans ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_trans <- resid(model_resid_trans)

# Column 1: OLS
model_ols_trans <- feols(uhat_trans ~ lpricem2_trans + fe_ij - 1, data = df_cell_reg)
coef_ols_trans <- coef(model_ols_trans)["lpricem2_trans"]
rho_ols_trans <- 1 - coef_ols_trans

# Column 2: IV
model_iv_trans <- feols(uhat_trans ~ fe_ij - 1 | lpricem2_trans ~ linstrument_trans, data = df_cell_reg)
coef_iv_trans <- coef(model_iv_trans)["fit_lpricem2_trans"]
rho_iv_trans <- 1 - coef_iv_trans
f_stat_trans <- fitstat(model_iv_trans, "ivf1")$ivf1$stat

# --- SPECIFICATION 2: SALE VALUE (Columns 3 & 4) ---
model_resid_sale <- feols(y_sale ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_sale <- resid(model_resid_sale)

# Column 3: OLS
model_ols_sale <- feols(uhat_sale ~ lpricem2_sale + fe_ij - 1, data = df_cell_reg)
coef_ols_sale <- coef(model_ols_sale)["lpricem2_sale"]
rho_ols_sale <- 1 - coef_ols_sale

# Column 4: IV
model_iv_sale <- feols(uhat_sale ~ fe_ij - 1 | lpricem2_sale ~ linstrument_sale, data = df_cell_reg)
coef_iv_sale <- coef(model_iv_sale)["fit_lpricem2_sale"]
rho_iv_sale <- 1 - coef_iv_sale
f_stat_sale <- fitstat(model_iv_sale, "ivf1")$ivf1$stat

# --- SPECIFICATION 3: FLOORSPACE (Columns 5 & 6) ---
model_resid_surface <- feols(y_surface ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_surface <- resid(model_resid_surface)

# Column 5: OLS
model_ols_surface <- feols(uhat_surface ~ lpricem2_sale + fe_ij - 1, data = df_cell_reg)
coef_ols_surface <- coef(model_ols_surface)["lpricem2_sale"]
rho_ols_surface <- 1 - coef_ols_surface

# Column 6: IV
model_iv_surface <- feols(uhat_surface ~ fe_ij - 1 | lpricem2_sale ~ linstrument_sale, data = df_cell_reg)
coef_iv_surface <- coef(model_iv_surface)["fit_lpricem2_sale"]
rho_iv_surface <- 1 - coef_iv_surface
f_stat_surface <- fitstat(model_iv_surface, "ivf1")$ivf1$stat

# --- SPECIFICATION 4: RENT (Column 7) ---
model_resid_rent <- feols(y_rent ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_rent <- resid(model_resid_rent)

# Column 7: OLS
model_ols_rent <- feols(uhat_rent ~ lrentm2 + fe_ij - 1, data = df_cell_reg)
coef_ols_rent <- coef(model_ols_rent)["lrentm2"]
rho_ols_rent <- 1 - coef_ols_rent

# Extra Column: Rent IV (for completeness)
model_iv_rent <- feols(uhat_rent ~ fe_ij - 1 | lrentm2 ~ linstrument_rent, data = df_cell_reg)
coef_iv_rent <- coef(model_iv_rent)["fit_lrentm2"]
rho_iv_rent <- 1 - coef_iv_rent
f_stat_rent <- fitstat(model_iv_rent, "ivf1")$ivf1$stat

# ==============================================================================
# PRINT TABLE 2: ELASTICITY OF SUBSTITUTION (RHO)
# ==============================================================================
cat("\n=================================================================================\n")
cat("  TABLE 2.2 REPLICATION: ELASTICITY OF SUBSTITUTION (rho) & PRICE COEFFICIENTS\n")
cat("=================================================================================\n")
cat(sprintf("Specification     |  Price Coef (1-rho)  |  Recovered rho  |  First-Stage F-Stat\n"))
cat("------------------+----------------------+-----------------+---------------------\n")
cat(sprintf("Trans Value (OLS) |       %8.4f       |     %7.4f     |        N/A\n", coef_ols_trans, rho_ols_trans))
cat(sprintf("Trans Value (IV)  |       %8.4f       |     %7.4f     |     %8.2f\n", coef_iv_trans, rho_iv_trans, f_stat_trans))
cat("------------------+----------------------+-----------------+---------------------\n")
cat(sprintf("Sale Value (OLS)  |       %8.4f       |     %7.4f     |        N/A\n", coef_ols_sale, rho_ols_sale))
cat(sprintf("Sale Value (IV)   |       %8.4f       |     %7.4f     |     %8.2f\n", coef_iv_sale, rho_iv_sale, f_stat_sale))
cat("------------------+----------------------+-----------------+---------------------\n")
cat(sprintf("Floorspace (OLS)  |       %8.4f       |     %7.4f     |        N/A\n", coef_ols_surface, rho_ols_surface))
cat(sprintf("Floorspace (IV)   |       %8.4f       |     %7.4f     |     %8.2f\n", coef_iv_surface, rho_iv_surface, f_stat_surface))
cat("------------------+----------------------+-----------------+---------------------\n")
cat(sprintf("Rent (OLS)        |       %8.4f       |     %7.4f     |        N/A\n", coef_ols_rent, rho_ols_rent))
cat(sprintf("Rent (IV)         |       %8.4f       |     %7.4f     |     %8.2f\n", coef_iv_rent, rho_iv_rent, f_stat_rent))
cat("=================================================================================\n")

# ==============================================================================
# STEP 3B: ESTIMATE HOUSING PREFERENCE PARAMETERS (beta_ij)
# ==============================================================================
# Recover preferences beta_ij from Transaction Value IV spec (Column 2)

# --- Method 1: Recover from Transaction Value IV Regression Fixed Effects ---
df_coefs_trans <- data.frame(
  name = names(coef(model_iv_trans)),
  val = as.numeric(coef(model_iv_trans)),
  stringsAsFactors = FALSE
) %>%
  filter(name != "fit_lpricem2_trans") %>%
  mutate(name = gsub("fe_ij", "", name)) %>%
  separate(name, into = c("hhtype", "house_catg"), sep = "::") %>%
  mutate(
    hhtype = as.numeric(hhtype),
    house_catg = as.numeric(house_catg),
    beta_unnorm = exp(val)
  ) %>%
  group_by(hhtype) %>%
  mutate(beta_ij = beta_unnorm / sum(beta_unnorm)) %>%
  ungroup() %>%
  arrange(hhtype, house_catg)

beta_table_fe_trans <- df_coefs_trans %>%
  select(hhtype, house_catg, beta_ij) %>%
  pivot_wider(names_from = house_catg, values_from = beta_ij, names_prefix = "house_")

# --- Method 2: Structural Calibration using Estimated rho_iv_trans ---
# 1. Calculate observed regional cell-level budget shares (s_ijr) using survey weights
df_muni_calib <- df_woon_fin %>%
  group_by(location, hhtype, house_catg) %>%
  summarise(
    total_exp = sum(transaction_value * weegint, na.rm = TRUE), 
    .groups = 'drop'
  ) %>%
  group_by(location, hhtype) %>%
  mutate(share_ijr = total_exp / sum(total_exp)) %>%
  ungroup()

# 2. Calculate observed average budget shares (share_ij) across COROPs
df_avg_shares <- df_muni_calib %>%
  group_by(hhtype, house_catg) %>%
  summarise(share_ij = mean(share_ijr, na.rm = TRUE), .groups = 'drop')

# 3. Calculate national-level average prices (P_j) per square meter
df_pop_prices_trans <- df_woon_fin %>%
  group_by(house_catg) %>%
  summarise(
    price_j_m2 = weighted.mean(pricem2_trans, w = weegint, na.rm = TRUE),
    .groups = 'drop'
  )

# 4. Apply the structural CES inverse formula using the estimated IV rho
df_beta_calib_trans <- df_avg_shares %>%
  left_join(df_pop_prices_trans, by = "house_catg") %>%
  mutate(
    beta_unnorm = share_ij * (price_j_m2 ^ (rho_iv_trans - 1))
  ) %>%
  group_by(hhtype) %>%
  mutate(
    beta_ij = beta_unnorm / sum(beta_unnorm)
  ) %>%
  ungroup() %>%
  arrange(hhtype, house_catg)

beta_table_calib_trans <- df_beta_calib_trans %>%
  select(hhtype, house_catg, beta_ij) %>%
  pivot_wider(names_from = house_catg, values_from = beta_ij, names_prefix = "house_")

cat("\n=================================================================================\n")
cat("  TABLE 3 REPLICATION (TRANSACTION VALUE SPECIFICATION): preferences beta_ij\n")
cat("=================================================================================\n")
cat("\nMethod 1: Direct from IV Regression Fixed Effects (Transaction Value)\n")
print(as.data.frame(beta_table_fe_trans))

cat("\nMethod 2: Price-Adjusted Structural Calibration (Transaction Value)\n")
print(as.data.frame(beta_table_calib_trans))
cat("=================================================================================\n")
