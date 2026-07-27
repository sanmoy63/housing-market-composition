#### ESTIMATION OF CES PARAMETERS ####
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
            'fixest', 'micEconCES','systemfit','minpack.lm')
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
         'fixest','micEconCES','systemfit','minpack.lm'),
       library, character.only = TRUE)


# 1. DEMO ----
set.seed(123)
n <- 10000

# True parameters
rho_true <- 0.5
delta_true <- c(0.3, 0.2, 0.3, 0.2)
gamma_true <- 1

# Generate input quantities
x1 <- rchisq(n, 85, 110)
x2 <- rchisq(n, 50, 80)
x3 <- rchisq(n, 120, 200)
x4 <- rchisq(n, 100, 160)

# Generate CES output correctly
ces_output <- function(x1, x2, x3, x4, gamma, delta, rho) {
  inner <- delta[1] * x1^((rho-1)/rho) + 
    delta[2] * x2^((rho-1)/rho) + 
    delta[3] * x3^((rho-1)/rho) + 
    delta[4] * x4^((rho-1)/rho)
  return(gamma * inner^(rho/(rho-1)))
}

y <- ces_output(x1, x2, x3, x4, gamma_true, delta_true, rho_true)

data_clean <- data.frame(y = y, x1 = x1, x2 = x2, x3 = x3, x4 = x4)

# Method 1: Force simple CES structure
ces_fit_simple <- cesEst("y", 
                         xNames = c("x1", "x2", "x3", "x4"),
                         data = data_clean,
                         nest = rep(1, 4),
                         method = "L-BFGS-B",
                         multErr = FALSE,
                         control = list(maxit = 10000),
                         start = c(gamma = 1, 
                                   delta_1 = 0.3, 
                                   delta_2 = 0.3, 
                                   delta_3 = 0.3, 
                                   rho = 0.5, 
                                   sigma = 0.1, 
                                   nu = 1),
                         lower = c(gamma = 0.1, 
                                   delta_1 = 0.01, 
                                   delta_2 = 0.01, 
                                   delta_3 = 0.01, 
                                   rho = -0.99, 
                                   sigma = 0.001, 
                                   nu = 1),
                         upper = c(gamma = 10, 
                                   delta_1 = 0.99, 
                                   delta_2 = 0.99, 
                                   delta_3 = 0.99, 
                                   rho = 10, 
                                   sigma = 2, 
                                   nu = 2))
summary(ces_fit_simple)


ces_new <- cesEst("y", c("x1","x2", "x3", "x4"), data = data_clean,
                  method = "CG", returnGridAll = T,
                  vrs = F, control = list(maxit = 100000))

summary(ces_new)






ces_formula <- y ~ gamma * (delta1 * x1^((rho-1)/rho) + 
                              delta2 * x2^((rho-1)/rho) + 
                              delta3 * x3^((rho-1)/rho) + 
                              (1-delta1-delta2-delta3) * x4^((rho-1)/rho))^(rho/(rho-1))

ces_fit2 <- nls(ces_formula, 
                data = data_clean,
                start = list(gamma = 1, delta1 = 0.25, delta2 = 0.25, 
                             delta3 = 0.25, rho = 0.5),
                control = list(maxiter = 10000))


summary(ces_fit2)




# 2. USE df_reg dataset from lc_segm_fe_ols_SM.R file for CES parameter est. ------

df_ces <- df_reg %>% 
  group_by(house_catg) %>% 
  mutate(flr_smallh_garden = ifelse(house_catg == "smallh_garden", GebruiksoppervlakteWoonfunctie, NA),
         flr_smallh_nogarden = ifelse(house_catg == "smallh_nogarden", GebruiksoppervlakteWoonfunctie, NA),
         flr_bigh_garden = ifelse(house_catg == "bigh_garden", GebruiksoppervlakteWoonfunctie, NA),
         flr_bigh_nogarden = ifelse(house_catg == "bigh_nogarden", GebruiksoppervlakteWoonfunctie, NA)) %>% 
    ungroup() 


ces_df_reg <- function(smallh_garden, smallh_nogarden, bigh_garden,
                       bigh_nogarden, gamma, delta, rho) {
  inner <- delta[i,1] * smallh_garden^((rho-1)/rho) + 
    delta[i,2] * smallh_nogarden^((rho-1)/rho) + 
    delta[i,3] * bigh_garden^((rho-1)/rho) + 
    delta[i,4] * bigh_nogarden^((rho-1)/rho)
  return(gamma * inner^(rho/(rho-1)))
}

ces_hous_est <- cesEst()









