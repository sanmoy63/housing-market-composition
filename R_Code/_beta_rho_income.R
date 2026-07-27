#### Import Library ####
myPACs <- c('dplyr', 'haven', 'fixest', 'tidyr')
library(dplyr)
library(haven)
library(fixest)
library(tidyr)

# 1. LOAD THE .SAV FILE OF THE NVM ---------------------------------------------
cat("\n--- Loading WoON 2024 Microdata ---\n")
df_woon <- read_sav("Housingdemographics/NVM25/WoON2024_e_1.0.sav")

# Helper function for weighted median
weighted_median <- function(x, w) {
  valid <- !is.na(x) & !is.na(w) & w > 0
  x <- x[valid]
  w <- w[valid]
  if (length(x) == 0) return(NA_real_)
  ord <- order(x)
  x <- x[ord]
  w <- w[ord]
  cum_w <- cumsum(w)
  total_w <- sum(w)
  idx <- which(cum_w >= total_w / 2)[1]
  return(x[idx])
}

# First, define temporary household groups to compute group-specific medians
df_temp <- df_woon %>%
  mutate(
    hhtype_base = case_when(
      lfthh7 <= 5 & kind == 0 ~ 1, # <65, no children
      lfthh7 <= 5 & kind == 1 ~ 2, # <65, children
      lfthh7 > 5              ~ 3, # >=65 (Seniors)
      TRUE ~ NA_integer_
    )
  )

cat("Calculating group-specific median household gross income (brutohh_r):\n")
med_1 <- weighted_median(df_temp$brutohh_r[df_temp$hhtype_base == 1], df_temp$hweegwon[df_temp$hhtype_base == 1])
med_2 <- weighted_median(df_temp$brutohh_r[df_temp$hhtype_base == 2], df_temp$hweegwon[df_temp$hhtype_base == 2])
med_3 <- weighted_median(df_temp$brutohh_r[df_temp$hhtype_base == 3], df_temp$hweegwon[df_temp$hhtype_base == 3])

cat(sprintf("Median gross income - No Kids (Working-Age): %.2f\n", med_1))
cat(sprintf("Median gross income - With Kids (Working-Age): %.2f\n", med_2))
cat(sprintf("Median gross income - Seniors: %.2f\n", med_3))

# --- Step 1: Categorize Households and Housing Types ---
df_woon_fin <- df_woon %>%
  mutate(
    # Base household type
    hhtype_base = case_when(
      lfthh7 <= 5 & kind == 0 ~ 1,
      lfthh7 <= 5 & kind == 1 ~ 2,
      lfthh7 > 5              ~ 3,
      TRUE ~ NA_integer_
    ),
    
    # 6-group classification split by group-specific median income (brutohh_r)
    hhtype = case_when(
      hhtype_base == 1 & brutohh_r <= med_1 ~ 1, # No Kids, Low Income
      hhtype_base == 1 & brutohh_r > med_1  ~ 2, # No Kids, High Income
      hhtype_base == 2 & brutohh_r <= med_2 ~ 3, # With Kids, Low Income
      hhtype_base == 2 & brutohh_r > med_2  ~ 4, # With Kids, High Income
      hhtype_base == 3 & brutohh_r <= med_3 ~ 5, # Seniors, Low Income
      hhtype_base == 3 & brutohh_r > med_3  ~ 6, # Seniors, High Income
      TRUE ~ NA_integer_
    ),
    
    # 2. Housing Categories (j)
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

# Calculate the leave-one-out instruments using general sapply formula (correctly handles NAs)
df_cell <- df_cell %>%
  group_by(location, house_catg) %>%
  mutate(
    instrument_trans = sapply(1:n(), function(i) weighted.mean(pricem2_trans[-i], w = weegint_sum[-i], na.rm = TRUE)),
    instrument_sale = sapply(1:n(), function(i) weighted.mean(pricem2_sale[-i], w = weegint_sum[-i], na.rm = TRUE)),
    instrument_rent = sapply(1:n(), function(i) weighted.mean(rentm2[-i], w = weegint_sum[-i], na.rm = TRUE))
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

# Map labels to household types
hhtype_labels <- data.frame(
  hhtype = 1:6,
  Label = c(
    "Working Age, No Kids, Low Income",
    "Working Age, No Kids, High Income",
    "Working Age, With Kids, Low Income",
    "Working Age, With Kids, High Income",
    "Seniors, Low Income",
    "Seniors, High Income"
  )
)

cat("\n--- Cell and Location Diagnostic Table ---\n")
diag_table <- df_cell_reg %>%
  group_by(hhtype) %>%
  summarise(
    surviving_locations = n_distinct(location),
    total_rows = n(),
    .groups = 'drop'
  ) %>%
  left_join(hhtype_labels, by = "hhtype") %>%
  select(hhtype, Label, surviving_locations, total_rows)
print(as.data.frame(diag_table))

# ==============================================================================
# STEP 3A: RUN REGRESSIONS FOR ESTIMATING RHO AND BETA
# ==============================================================================
cat("\n--- Running OLS and IV Regressions for Substitution Elasticity (rho) ---\n")

# --- SPECIFICATION 1: TRANSACTION VALUE ---
model_resid_trans <- feols(y_trans ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_trans <- resid(model_resid_trans)

# OLS
model_ols_trans <- feols(uhat_trans ~ lpricem2_trans + fe_ij - 1, data = df_cell_reg, cluster = ~location)
coef_ols_trans <- coef(model_ols_trans)["lpricem2_trans"]
rho_ols_trans <- 1 - coef_ols_trans

# IV
model_iv_trans <- feols(uhat_trans ~ fe_ij - 1 | lpricem2_trans ~ linstrument_trans, data = df_cell_reg, cluster = ~location)
coef_iv_trans <- coef(model_iv_trans)["fit_lpricem2_trans"]
rho_iv_trans <- 1 - coef_iv_trans
f_stat_trans <- fitstat(model_iv_trans, "ivf1")$ivf1$stat

# --- SPECIFICATION 2: SALE VALUE ---
model_resid_sale <- feols(y_sale ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_sale <- resid(model_resid_sale)

# OLS
model_ols_sale <- feols(uhat_sale ~ lpricem2_sale + fe_ij - 1, data = df_cell_reg, cluster = ~location)
coef_ols_sale <- coef(model_ols_sale)["lpricem2_sale"]
rho_ols_sale <- 1 - coef_ols_sale

# IV
model_iv_sale <- feols(uhat_sale ~ fe_ij - 1 | lpricem2_sale ~ linstrument_sale, data = df_cell_reg, cluster = ~location)
coef_iv_sale <- coef(model_iv_sale)["fit_lpricem2_sale"]
rho_iv_sale <- 1 - coef_iv_sale
f_stat_sale <- fitstat(model_iv_sale, "ivf1")$ivf1$stat

# --- SPECIFICATION 3: FLOORSPACE ---
model_resid_surface <- feols(y_surface ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_surface <- resid(model_resid_surface)

# OLS
model_ols_surface <- feols(uhat_surface ~ lpricem2_sale + fe_ij - 1, data = df_cell_reg, cluster = ~location)
coef_ols_surface <- coef(model_ols_surface)["lpricem2_sale"]
rho_ols_surface <- 1 - coef_ols_surface

# IV
model_iv_surface <- feols(uhat_surface ~ fe_ij - 1 | lpricem2_sale ~ linstrument_sale, data = df_cell_reg, cluster = ~location)
coef_iv_surface <- coef(model_iv_surface)["fit_lpricem2_sale"]
rho_iv_surface <- 1 - coef_iv_surface
f_stat_surface <- fitstat(model_iv_surface, "ivf1")$ivf1$stat

# --- SPECIFICATION 4: RENT ---
model_resid_rent <- feols(y_rent ~ 1 | hhtype^location, data = df_cell_reg)
df_cell_reg$uhat_rent <- resid(model_resid_rent)

# OLS
model_ols_rent <- feols(uhat_rent ~ lrentm2 + fe_ij - 1, data = df_cell_reg, cluster = ~location)
coef_ols_rent <- coef(model_ols_rent)["lrentm2"]
rho_ols_rent <- 1 - coef_ols_rent

# IV
model_iv_rent <- feols(uhat_rent ~ fe_ij - 1 | lrentm2 ~ linstrument_rent, data = df_cell_reg, cluster = ~location)
coef_iv_rent <- coef(model_iv_rent)["fit_lrentm2"]
rho_iv_rent <- 1 - coef_iv_rent
f_stat_rent <- fitstat(model_iv_rent, "ivf1")$ivf1$stat

# ==============================================================================
# PRINT TABLE 2.2: ELASTICITY OF SUBSTITUTION (RHO)
# ==============================================================================
cat("\n=================================================================================\n")
cat("  TABLE 2.2: ELASTICITY OF SUBSTITUTION (rho) WITH INCOME-STRATIFIED CELLS\n")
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

# Map labels to household types (already defined above)

beta_table_fe_trans <- df_coefs_trans %>%
  left_join(hhtype_labels, by = "hhtype") %>%
  select(Label, house_catg, beta_ij) %>%
  pivot_wider(names_from = house_catg, values_from = beta_ij, names_prefix = "house_")

# --- Method 2: Structural Calibration using Estimated rho_iv_trans ---
df_muni_calib <- df_woon_fin %>%
  group_by(location, hhtype, house_catg) %>%
  summarise(
    total_exp = sum(transaction_value * weegint, na.rm = TRUE), 
    .groups = 'drop'
  ) %>%
  group_by(location, hhtype) %>%
  mutate(share_ijr = total_exp / sum(total_exp)) %>%
  ungroup()

df_avg_shares <- df_muni_calib %>%
  group_by(hhtype, house_catg) %>%
  summarise(share_ij = mean(share_ijr, na.rm = TRUE), .groups = 'drop')

df_pop_prices_trans <- df_woon_fin %>%
  group_by(house_catg) %>%
  summarise(
    price_j_m2 = weighted.mean(pricem2_trans, w = weegint, na.rm = TRUE),
    .groups = 'drop'
  )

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
  left_join(hhtype_labels, by = "hhtype") %>%
  select(Label, house_catg, beta_ij) %>%
  pivot_wider(names_from = house_catg, values_from = beta_ij, names_prefix = "house_")


cat("\n=================================================================================\n")
cat("  TABLE 3: ESTIMATED PREFERENCE PARAMETERS (beta_ij) WITH INCOME DIMENSION\n")
cat("=================================================================================\n")
cat("\nMethod 1: Direct from IV Regression Fixed Effects (Transaction Value)\n")
print(as.data.frame(beta_table_fe_trans))

cat("\nMethod 2: Price-Adjusted Structural Calibration (Transaction Value)\n")
print(as.data.frame(beta_table_calib_trans))
cat("=================================================================================\n")


# ==============================================================================
# F-TESTS (WALD TESTS) ON PREFERENCE EQUALITY
# ==============================================================================
cat("\n=================================================================================\n")
cat("  STATISTICAL TESTS (WALD F-TESTS) ON PREFERENCE SEGMENTATION\n")
cat("=================================================================================\n")

run_wald_test <- function(model, hh1, hh2) {
  b <- coef(model)
  V <- vcov(model)
  all_vars <- names(b)
  
  v11 <- paste0("fe_ij", hh1, "::1")
  v12 <- paste0("fe_ij", hh1, "::2")
  v13 <- paste0("fe_ij", hh1, "::3")
  
  v21 <- paste0("fe_ij", hh2, "::1")
  v22 <- paste0("fe_ij", hh2, "::2")
  v23 <- paste0("fe_ij", hh2, "::3")
  
  # 2 restrictions comparing the differenced contrasts:
  # H0: (v11 - v13) - (v21 - v23) = 0  => v11 - v13 - v21 + v23 = 0
  # H0: (v12 - v13) - (v22 - v23) = 0  => v12 - v13 - v22 + v23 = 0
  R <- matrix(0, nrow = 2, ncol = length(all_vars))
  colnames(R) <- all_vars
  
  R[1, v11] <- 1
  R[1, v13] <- -1
  R[1, v21] <- -1
  R[1, v23] <- 1
  
  R[2, v12] <- 1
  R[2, v13] <- -1
  R[2, v22] <- -1
  R[2, v23] <- 1
  
  Rb <- R %*% b
  RVR <- R %*% V %*% t(R)
  
  W <- as.numeric(t(Rb) %*% solve(RVR) %*% Rb)
  df_resid <- df.residual(model)
  F_stat <- W / 2
  p_val_f <- 1 - pf(F_stat, df1 = 2, df2 = df_resid)
  return(list(W = W, F_stat = F_stat, p_val_f = p_val_f, df = 2))
}

# 1. WITHIN-DEMOGRAPHIC GROUPS, ACROSS INCOME
cat("\n1. Within-Demographic Preference Differences across Income levels (Normalization-Invariant differenced contrasts):\n")

test_nokids <- run_wald_test(model_iv_trans, 1, 2)
cat(sprintf("No Kids (Working-Age): Low Income vs High Income\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_nokids$F_stat, test_nokids$p_val_f, df.residual(model_iv_trans)))

test_kids <- run_wald_test(model_iv_trans, 3, 4)
cat(sprintf("With Kids (Working-Age): Low Income vs High Income\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_kids$F_stat, test_kids$p_val_f, df.residual(model_iv_trans)))

test_seniors <- run_wald_test(model_iv_trans, 5, 6)
cat(sprintf("Seniors: Low Income vs High Income\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_seniors$F_stat, test_seniors$p_val_f, df.residual(model_iv_trans)))

# 2. WITHIN INCOME LEVELS, ACROSS DEMOGRAPHIC GROUPS
cat("\n2. Within-Income Preference Differences across Demographic Groups (Normalization-Invariant differenced contrasts):\n")

# Low income comparisons
test_low_nokids_kids <- run_wald_test(model_iv_trans, 1, 3)
cat(sprintf("Low Income: No Kids vs With Kids\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_low_nokids_kids$F_stat, test_low_nokids_kids$p_val_f, df.residual(model_iv_trans)))

test_low_nokids_seniors <- run_wald_test(model_iv_trans, 1, 5)
cat(sprintf("Low Income: No Kids vs Seniors\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_low_nokids_seniors$F_stat, test_low_nokids_seniors$p_val_f, df.residual(model_iv_trans)))

# High income comparisons
test_high_nokids_kids <- run_wald_test(model_iv_trans, 2, 4)
cat(sprintf("High Income: No Kids vs With Kids\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_high_nokids_kids$F_stat, test_high_nokids_kids$p_val_f, df.residual(model_iv_trans)))

test_high_nokids_seniors <- run_wald_test(model_iv_trans, 2, 6)
cat(sprintf("High Income: No Kids vs Seniors\n   F-statistic = %8.4f, p-value = %e, df = (2, %d)\n", test_high_nokids_seniors$F_stat, test_high_nokids_seniors$p_val_f, df.residual(model_iv_trans)))

cat("=================================================================================\n")
