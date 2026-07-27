


# 1. LOAD THE DATA----
df_nvm25_sf <- readRDS("~/Sanmoy_ESE/Data/housing_with_education_facilities.rds")


# 2. CREATE A NEW LIST OF VARIABLES FOR HOUSING CATEGORIES AFTER DROPPING SF FORMAT----- 
df_nvm25 <- df_nvm25_sf %>%
  st_drop_geometry()


# HOUSING CATEGORIES (j) - 3 categories version -------------------------------------

df_nvm25 <- df_nvm25 %>% 
  mutate(
    # Create externalspace variable (0 = no garden, 1 = garden)
    externalspace = case_when(
      Woningtype %in% c(3,4,5,16,17,19) ~ 0,  # no garden
      Woningtype %in% c(1,2,7,8,9,11,12,18,27) ~ 1,  # garden
      TRUE ~ NA_real_
    ),
    
    # Create 3 housing categories
    house_catg = case_when(
      GebruiksoppervlakteWoonfunctie < 150 & externalspace == 0 ~ 1,  # small house no garden
      GebruiksoppervlakteWoonfunctie < 150 & externalspace == 1 ~ 2,  # small house garden  
      GebruiksoppervlakteWoonfunctie >= 150 ~ 3,                      # large house (any garden status)
      TRUE ~ NA_real_
    )
  )

# Remove very large properties (>400 m2 as in Stata)
df_nvm25 <- df_nvm25 %>% 
  filter(GebruiksoppervlakteWoonfunctie <= 400)


# Optional: Add labels for clarity
df_nvm25 <- df_nvm25 %>% 
  mutate(
    house_catg_label = case_when(
      house_catg == 1 ~ "smallh_nogarden",
      house_catg == 2 ~ "smallh_garden", 
      house_catg == 3 ~ "largeh_anygarden",
      TRUE ~ NA_character_
    )
  )



# Check the distribution
table(df_nvm25$house_catg_label)




#  CREATE BARTIK SHIFT-SHARE INSTRUMENT ---------------------

df_base_share <- df_nvm25 %>% 
  filter(Bouwjaar <= 1995) %>% 
  count(corop_naam, house_catg_label, name = "count_type") %>% 
  group_by(corop_naam) %>% 
  mutate(
    tot_corop = sum(count_type),
    base_share = count_type / tot_corop
  ) %>% 
  ungroup()



df_const_grw <- df_nvm25 %>%
  filter(Bouwjaar >= 1995) %>%
  group_by(Bouwjaar, house_catg_label) %>%
  summarise(nat_constn = n(), .groups = 'drop') %>% 
  group_by(house_catg_label) %>% 
  arrange(Bouwjaar) %>% 
  mutate(
    const_lag1 = lag(nat_constn,1),
    const_lag2 = lag(nat_constn,2),
    nat_grow_rte = (nat_constn - const_lag1) / const_lag1)  %>% 
  ungroup() %>% 
  filter(!is.na(nat_grow_rte))


bartik <- df_base_share %>% 
  crossing(year = unique(df_const_grw$Bouwjaar)) %>% 
  left_join(df_const_grw, by = c("house_catg_label", "year" = "Bouwjaar")) %>% 
  mutate(
    bartik_inst = base_share*nat_grow_rte 
  ) %>% 
  filter(!is.na(bartik_inst))
  
  
  




# 1. LOAD THE .SAV FILE OF THE NVM ---------------------------------------------
df_woon <- read_sav("~/Sanmoy_ESE/Housingdemographics/NVM25/WoON2024_e_1.0.sav")

attributes(df_woon$totwlw_rn)

summary(df_woon$totwlw_rn)


# See the distribution of weights
summary(df_woon$hweegwon)

attributes(df_woon$hweegwon)

df_woon_cl <- df_woon %>% 
  mutate(house_catg_label = case_when(
    OPPW <= 4 & balktuin2 == 2 ~ "smallh_no_garden",
    OPPW <= 4 & balktuin2 == 1 ~ "smallh_garden",
    OPPW > 4  ~ "largeh_anygarden",
    TRUE ~ NA_character_,
  ),
  
  hh_typ = case_when(
    lfthh7 < 5 & kind == 0 ~ "hh_kids",
    lfthh7 < 5 & kind == 1 ~ "hh_nokids",
    lfthh7 > 5 ~ "retirees",
    TRUE ~ NA_character_
  ),
  
  surface = case_when(
    OPPW == 1 ~ 50, OPPW == 2 ~ 62.5, OPPW == 3 ~ 87.5,
    OPPW == 4 ~ 125, OPPW == 5 ~ 200, OPPW == 6 ~ 250,
    TRUE ~ NA_real_
  ),
  
  monthly_hous_cost = case_when(                   
    totwlw_rn <= 0 ~ NA_real_,        
    totwlw_rn > 100000 ~ NA_real_,     
    TRUE ~ totwlw_rn
  ),
  
  annual_hous_cost = monthly_hous_cost * 12, 
  
  price_perm2_monthly = monthly_hous_cost / surface
  ) %>%
  filter(!is.na(house_catg_label) & !is.na(hh_typ) & !is.na(monthly_hous_cost))





#. MERGE BARTIK WITH WOON SURVEY -----------------




# 1. Ensure no NAs in house_catg_label in the original NVM data
df_nvm25 <- df_nvm25 %>% 
  filter(!is.na(house_catg_label))

# 2. Recreate base_share with clean data
df_base_share <- df_nvm25 %>% 
  filter(Bouwjaar <= 1995) %>% 
  count(corop_naam, house_catg_label, name = "count_type") %>% 
  group_by(corop_naam) %>% 
  mutate(
    tot_corop = sum(count_type),
    base_share = count_type / tot_corop
  ) %>% 
  ungroup() %>%
  filter(!is.na(house_catg_label))  # Ensure no NAs

# 3. Recreate construction growth with clean data
df_const_grw <- df_nvm25 %>%
  filter(Bouwjaar >= 1995) %>%
  filter(!is.na(house_catg_label)) %>%  # Ensure no NAs
  group_by(Bouwjaar, house_catg_label) %>%
  summarise(nat_constn = n(), .groups = 'drop') %>% 
  group_by(house_catg_label) %>% 
  arrange(Bouwjaar) %>% 
  mutate(
    const_lag1 = lag(nat_constn,1),
    const_lag2 = lag(nat_constn,2),
    nat_grow_rte = (const_lag2 - const_lag1)/const_lag1
  ) %>% 
  ungroup() %>% 
  filter(!is.na(nat_grow_rte))

# 4. Now recreate bartik
bartik_clean <- df_base_share %>% 
  crossing(year = unique(df_const_grw$Bouwjaar)) %>% 
  left_join(df_const_grw, by = c("house_catg_label", "year" = "Bouwjaar")) %>% 
  mutate(
    bartik_inst = base_share * nat_grow_rte 
  ) %>% 
  filter(!is.na(bartik_inst)) %>%
  left_join(nvm_corop_codes, by = "corop_naam") %>%
  filter(!is.na(house_catg_label))  # Final safety check

# 5. Merge with WoON
df_reg <- df_woon_cl %>% 
  left_join(bartik_clean, by = c("corop" = "corop_code", "house_catg_label"))









library(ivreg)
library(fixest)  # For fixed effects and clustered standard errors

# First, let's prepare the data for the expenditure regression
df_reg <- df_reg %>%
  filter(!is.na(monthly_hous_cost) & !is.na(price_perm2_monthly) & 
           !is.na(bartik_inst) & !is.na(hh_typ))

# Create log variables as in your Stata code
df_reg <- df_reg %>%
  mutate(
    lmonthly_hous_cost = log(monthly_hous_cost + 1),
    lannual_hous_cost = log(annual_hous_cost + 1),
    lprice_perm2 = log(price_perm2_monthly + 1),
    lsurface = log(surface + 1)
  )

df_reg$surface




# Convert all variables to appropriate types to fix the feols error
df_reg <- df_reg %>%
  mutate(
    # Convert labelled variables to simple numeric/factor
    corop = as.numeric(corop),
    hh_typ = as.factor(hh_typ),
    house_catg_label = as.factor(house_catg_label),
    # Ensure numeric variables are properly typed
    bartik_inst = as.numeric(bartik_inst),
    lprice_perm2 = as.numeric(lprice_perm2),
    lannual_hous_cost = as.numeric(lannual_hous_cost),
    lmonthly_hous_cost = as.numeric(lmonthly_hous_cost)
  )




library(lfe)

# Use lfe which is designed for high-dimensional fixed effects
iv_lfe <- felm(lmonthly_hous_cost ~ factor(hh_typ):factor(house_catg_label) | 
                 corop + hh_typ |  # Separate fixed effects, not interaction
                 (lprice_perm2 ~ bartik_inst + factor(hh_typ):factor(house_catg_label)),
               data = df_reg)

summary(iv_lfe)

# First stage only
first_stage_lfe <- felm(lprice_perm2 ~ factor(hh_typ):factor(house_catg_label) | 
                          corop + hh_typ |
                          (bartik_inst),
                        data = df_reg)

summary(first_stage_lfe)



