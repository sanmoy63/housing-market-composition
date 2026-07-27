#### Import Library ####
myPACs <- c('sandwich','car','lmtest','plm','extRemes','evir','ismev','data.table','plotly',
            'PostcodesioR','readr','units','spdep','tmap','raster','tidygeocoder',
            'gdistance','igraph','jsonlite','httr','htmlwidgets','tmaptools',
            'scales','leaflet','patchwork','tseries','purrr','sf','stringr','readxl',
            'zoo','osmdata','cluster','dbscan','lubridate',
            'AER','reticulate','tidyverse','ggplot2','dplyr','osmdata',
            'sf', 'viridis','spatialreg','splm','SDPDmod','terra','exactextractr',
            'tidyterra','reshape','gridExtra','reshape2','classInt','ggspatial',
            'cowplot','haven','foreign','fixest')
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
         'cowplot','haven','foreign','fixest'),
       library, character.only = TRUE)



# Add housing expenditure share variables to the existing df_woon_fin dataset
df_woon_fin <- df_woon_fin %>%
  mutate(
    # Step 1: Calculate monthly housing costs
    # For renters: use khuur (monthly rent)
    # For owners: use maandlast (monthly mortgage payments)
    monthly_housing = case_when(
      !is.na(khuur) ~ khuur,           # Monthly rent
      !is.na(maandlast) ~ maandlast,   # Monthly mortgage payments
      TRUE ~ NA_real_
    ),
    
    # Step 2: Convert to annual housing costs
    annual_housing = monthly_housing * 12,
    
    # Step 3: Calculate raw housing expenditure share
    alpha_raw = annual_housing / brutohh_r,
    
    # Step 4: Create cleaned version with realistic bounds
    # Filter for shares between 1% and 80% of income
    alpha = case_when(
      annual_housing > 0 & 
        brutohh_r > 0 & 
        alpha_raw >= 0.01 & 
        alpha_raw <= 0.8 ~ alpha_raw,
      TRUE ~ NA_real_
    )
  )



# Summary statistics

print(summary(df_woon_fin$alpha))


# Plot 1: Distribution of alpha
hist(df_woon_fin$alpha, 
     breaks = 50, 
     main = "Distribution of Housing Expenditure Share",
     xlab = "Housing Share of Income (α)",
     col = "lightblue",
     border = "darkblue")
 