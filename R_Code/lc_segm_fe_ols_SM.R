# HEDONIC PRICE MODEL WITH FE
# ===================================================
# Improved efficiency and storage management with room count controls

#### Import Library ####
myPACs <- c('sandwich','car','lmtest','plm','extRemes','evir','ismev','data.table','plotly',
            'PostcodesioR','readr','units','spdep','tmap','raster','tidygeocoder',
            'gdistance','igraph','jsonlite','httr','htmlwidgets','tmaptools',
            'scales','leaflet','patchwork','tseries','purrr','sf','stringr','readxl',
            'zoo','osmdata','cluster','dbscan','lubridate',
            'AER','reticulate','tidyverse','ggplot2','dplyr','osmdata',
            'sf', 'viridis','spatialreg','splm','SDPDmod','terra','exactextractr',
            'tidyterra','reshape','gridExtra','reshape2','classInt','ggspatial',
            'cowplot','haven','foreign','car','broom','data.table', 'stargazer',
            'fixest')
InstalledPACs <- names(installed.packages()[,'Package'])
InstallThesePACs <- myPACs[!myPACs %in% InstalledPACs]
if (length(InstallThesePACs) > 0) install.packages(InstallThesePACs, repos = "http://cran.us.r-project.org")

lapply(c('sandwich','car','lmtest','plm','extRemes','evir','ismev','data.table','plotly',
         'PostcodesioR','readr','units','spdep','tmap','raster','tidygeocoder',
         'gdistance','igraph','jsonlite','httr','htmlwidgets','tmaptools',
         'scales','leaflet','patchwork','tseries','purrr','sf','stringr','readxl',
         'zoo','osmdata','cluster','dbscan','lubridate',
         'AER','reticulate','tidyverse','ggplot2','dplyr','osmdata',
         'sf', 'viridis','spatialreg','splm','SDPDmod','terra','exactextractr',
         'tidyterra','reshape','gridExtra','reshape2','classInt','ggspatial',
         'cowplot','haven','foreign','car','broom','data.table', 'stargazer',
         'fixest'),
       library, character.only = TRUE)





#From now one use this
df_nvm25 <- readRDS("~/Sanmoy_ESE/Data/NVM25/df_nvm25_2026.rds") 


# -----------------------------------------------------------------------------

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


# YEAR OF CONSTRCUTION DUMMY 
df_nvm25 <- df_nvm25 %>% 
  mutate(construc_post1980 = ifelse(as.integer(Bouwjaar) > 1980, 1, 0))


# ROOM DUMMY 
df_nvm25 <- df_nvm25 %>% 
  mutate(rooms_2_or_less = ifelse(as.integer(AantalKamers) <= 2, 1, 0)) 


# LOG TRANSAFORMATIONS and URBAN GRADES AND BUURT AND TIME AS FACTORS
df_nvm25 <- df_nvm25 %>% 
  mutate(log_price = log(Transactieprijs_M2),
         log_floorspace = log(GebruiksoppervlakteWoonfunctie),
         Urbanisatiegraad = as.factor(Urbanisatiegraad),
         buurt_nr_2022 = as.factor(buurt_nr_2022),
         Woonplaats = as.factor(Woonplaats),
         transacn_year = year(DatumTransport),
         transacn_year = as.factor(transacn_year),
         log_edu = log(education_count_10km), 
         woonplats_year_fe = interaction(Woonplaats, transacn_year, drop = T))




df_nvm25 <- saveRDS(df_nvm25, "~/Sanmoy_ESE/Data/NVM25/df_nvm25_2026.rds") 

#From now one use this
df_nvm25 <- readRDS(df_nvm25, "~/Sanmoy_ESE/Data/NVM25/df_nvm25_2026.rds") 


# 3. NEIGHBORHOOD METRICS FOR FLOORSPACE---------------------------------------
df_reg <- df_nvm25 %>% 
  group_by(buurt_nr_2022) %>% 
  mutate(log_floorspace_smallh_garden_ngh = log(sum(GebruiksoppervlakteWoonfunctie[house_catg == "smallh_garden"], na.rm = T)+ 1),
         log_floorspace_smallh_nogarden_ngh = log(sum(GebruiksoppervlakteWoonfunctie[house_catg == "smallh_nogarden"], na.rm = T) + 1),
         log_floorspace_bigh_garden_ngh = log(sum(GebruiksoppervlakteWoonfunctie[house_catg == "bigh_garden"], na.rm = T) + 1),
         log_floorspace_bigh_nogarden_ngh = log(sum(GebruiksoppervlakteWoonfunctie[house_catg == "bigh_nogarden"], na.rm = T) + 1),
         log_total_floorspace_ngh = log(sum(GebruiksoppervlakteWoonfunctie, na.rm = T) + 1)) %>% 
    ungroup()


# 4. NEIGHBORHOOD METRICS FOR FLOORSPACE AND EDU--------------------------------
df_reg <- df_reg %>% 
  mutate(log_floor_smallh_garden_edu= log_edu*log_floorspace_smallh_garden_ngh,
         log_floor_smallh_nogarden_edu= log_edu*log_floorspace_smallh_nogarden_ngh,
         log_floor_bigh_garden_edu= log_edu*log_floorspace_bigh_garden_ngh,
         log_floor_bigh_nogarden_edu= log_edu*log_floorspace_bigh_nogarden_ngh)

df_reg <- df_reg %>% 
  mutate(smallh_garden = ifelse(house_catg == "smallh_garden",1,0),
         smallh_nogarden = ifelse(house_catg == "smallh_nogarden",1,0),
         bigh_garden = ifelse(house_catg == "bigh_garden",1,0),
         bigh_nogarden = ifelse(house_catg == "bigh_nogarden",1,0))

df_reg <- df_reg %>% 
  mutate(log_floorspace_owntyp_ngh = smallh_garden*log_floorspace_smallh_garden_ngh + 
           smallh_nogarden*log_floorspace_smallh_nogarden_ngh + 
           bigh_garden*log_floorspace_bigh_garden_ngh +
           bigh_nogarden*log_floorspace_bigh_nogarden_ngh)


# 5. URBANGRADS AND FLOORSPACE--------------------------------------------------
df_reg <- df_reg %>% 
  mutate()


# 6. FIXED EFFECTS MODEL ------------------------------------------------------

# Run the model with fixest
hdm_fe <- feols(log_price ~ log_floorspace +  # HOUSING FEATURE
                  house_catg + rooms_2_or_less + construc_post1980 + # CONSTRUCTION YEAR AND ROOM DUMMY
                  log_total_floorspace_ngh + # NEIGHBORHOOD DENSITY EFFECT
                  log_floorspace_smallh_garden_ngh +log_floorspace_smallh_nogarden_ngh+
                  log_floorspace_bigh_garden_ngh + log_floorspace_bigh_nogarden_ngh + 
                  log_floorspace_owntyp_ngh | # OWN CATEGORY EFFECT
                  woonplats_year_fe,cluster = ~ buurt_nr_2022,  # FIXED EFFECTS
                data = df_reg)

summary(hdm_fe)

# 7. SIMPLE OLS ----------------------------------------------------------------------------------- 

# Remove rows with problematic log_price values
df_reg_clean <- df_reg[is.finite(df_reg$log_price) & !is.na(df_reg$log_price), ]

# Run the regression on cleaned data
hdm_ols <- lm(log_price ~ log_floorspace + 
                house_catg + rooms_2_or_less + construc_post1980 + 
                log_total_floorspace_ngh + 
                log_floorspace_smallh_garden_ngh + log_floorspace_smallh_nogarden_ngh +
                log_floorspace_bigh_garden_ngh + log_floorspace_bigh_nogarden_ngh + 
                log_floorspace_owntyp_ngh,  
              data = df_reg_clean)

summary(hdm_ols)








