


# 1. LOAD THE .SAV FILE OF THE NVM ---------------------------------------------
df_woon <- read_sav("~/Sanmoy_ESE/Housingdemographics/NVM25/WoON2024_e_1.0.sav")

attributes(df_woon$totwlw_rn)

summary(df_woon$totwlw_rn)


# See the distribution of weights
summary(df_woon$hweegwon)

attributes(df_woon$hweegwon)

df_woon_cl <- df_woon %>% 
  mutate(house_catg = case_when(
    OPPW <= 4 & balktuin2 == 2 ~ "small_no_garden",
    OPPW <= 4 & balktuin2 == 1 ~ "small_garden",
    OPPW > 4  ~ "large_anygarden",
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
  filter(!is.na(house_catg) & !is.na(hh_typ) & !is.na(monthly_hous_cost))




df_woon_misallc <- df_woon_cl %>% 
  group_by(corop, house_catg) %>% 
  summarise(
    tot_expnd = sum(monthly_hous_cost * hweegwon, na.rm = TRUE), 
    tot_floor_area = sum(surface * hweegwon, na.rm = TRUE),
    .groups = 'drop'
  ) %>% 
    group_by(corop) %>% 
    mutate(
      floorspace_share = tot_floor_area / sum(tot_floor_area),
      expnd_share = tot_expnd /sum(tot_expnd),
      misallocation_ratio = floorspace_share / expnd_share
    )



summary(df_woon_misallc$misallocation_ratio)
  
  
  




# Separate histograms for each housing type
ggplot(df_woon_misallc, aes(x = misallocation_ratio, fill = house_catg)) +
  geom_histogram(bins = 20, alpha = 0.7) +
  geom_vline(xintercept = 1, color = "red", linetype = "dashed", size = 1) +
  facet_wrap(~ house_catg, ncol = 1) +
  labs(
    title = "Misallocation Ratios by Housing Type",
    x = "Misallocation Ratio",
    y = "Number of Regions"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
  
  
  
  
  
  
  
  
  



