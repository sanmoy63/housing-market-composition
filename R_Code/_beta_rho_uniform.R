library(dplyr)
library(haven)
library(fixest)

# 1. Load Data
df_woon <- read_sav("/home/sanmoy/Scrivania/Sanmoy_ESE-20260426T095126Z-3-001/Sanmoy_ESE/Housingdemographics/NVM25/WoON2024_e_1.0.sav")

# 2. Categorize
df_woon_fin <- df_woon %>%
  #filter(lfthh7 <= 5) %>% # Keep working age only, removing seniors
  mutate(
    house_catg = case_when(
      OPPW <= 4 & balktuin2 == 2 ~ 1, # Small, no garden
      OPPW <= 4 & balktuin2 == 1 ~ 2, # Small, garden
      OPPW > 4                   ~ 3, # Large
      TRUE ~ NA_integer_
    ),
    monthly_housing = case_when(
      !is.na(khuur) ~ khuur,
      !is.na(maandlast) ~ maandlast,
      TRUE ~ NA_real_
    ),
    annual_housing = monthly_housing * 12
  ) %>%
  filter(!is.na(house_catg), !is.na(annual_housing))

# 3. Aggregate to COROP region WITHOUT Household Types
df_muni <- df_woon_fin %>%
  group_by(corop, house_catg) %>%
  summarise(
    total_expenditure_jr = sum(annual_housing, na.rm = TRUE),
    price_jr = mean(annual_housing, na.rm = TRUE), 
    .groups = 'drop'
  ) %>%
  group_by(corop) %>%
  mutate(share_jr = total_expenditure_jr / sum(total_expenditure_jr)) %>%
  filter(share_jr > 0, price_jr > 0)

# 4. Run the regression
res <- feols(log(share_jr) ~ log(price_jr) | house_catg + corop, data = df_muni)

summary(res, vcov = "hetero")

# 5. Extract Beta
rho_val <- 1 - coef(res)["log(price_jr)"]
cat("Estimated uniform rho:", rho_val, "\n")

gammas <- fixef(res)$house_catg
betas <- exp(gammas) / sum(exp(gammas))

print("Estimated Uniform Betas ( <150 m2; no garden, <150 m2; garden, >150 m2):")
print(betas)
