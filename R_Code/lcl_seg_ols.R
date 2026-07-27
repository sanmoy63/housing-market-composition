# OPTIMIZED OLS HEDONIC PRICE MODEL WITH ROOM CONTROLS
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
            'cowplot','haven','foreign','car','broom','data.table', 'stargazer')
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
         'cowplot','haven','foreign','car','broom','data.table','stargazer'),
       library, character.only = TRUE)


# Load the processed data
cat("Loading data...\n")
df_nvm25_sf <- readRDS("~/Sanmoy_ESE/Data/housing_with_education_facilities.rds")

# 1. DATA PREPARATION
# =============================
prepare_regression_data <- function(data) {
  cat("Preparing regression dataset...\n")
  
  # Convert to data.table for faster operations
  if("sf" %in% class(data)) {
    dt <- data.table(st_drop_geometry(data))
  } else {
    dt <- data.table(data)
  }
  
  # Efficient filtering and transformation
  dt <- dt[
    !is.na(Transactieprijs_M2) & Transactieprijs_M2 > 0 &
      !is.na(GebruiksoppervlakteWoonfunctie) & GebruiksoppervlakteWoonfunctie > 0 &
      !is.na(buurt_nr_2022) &
      !is.na(Bouwjaar) & Bouwjaar > 1800
  ][, `:=`(
    # Housing categories
    house_catg = fcase(
      GebruiksoppervlakteWoonfunctie < 100 & Woningtype %in% c(3,4,5,16,17,19), "smallh_nogarden",
      GebruiksoppervlakteWoonfunctie < 100 & Woningtype %in% c(1,2,7,8,9,11,12,18,27), "smallh_garden",
      GebruiksoppervlakteWoonfunctie >= 100 & Woningtype %in% c(1,2,7,8,9,11,12,18,27), "bigh_garden",
      GebruiksoppervlakteWoonfunctie >= 100 & Woningtype %in% c(3,4,5,16,17,19), "bigh_nogarden",
      default = NA_character_
    ),
    
    # Construction year dummy
    built_post_1980 = fifelse(Bouwjaar >= 1980, 1L, 0L),
    
    # Room count controls - more efficient binary variables
    rooms_2_or_less = fifelse(AantalKamers <= 2, 1L, 0L),
    #rooms_more_than_2 = fifelse(AantalKamers > 2, 1L, 0L),
    
    # Log transformations for continuous variables
    log_price = log(Transactieprijs_M2),
    log_floorspace = log(GebruiksoppervlakteWoonfunctie),
    
    # Factor conversions
    Urbanisatiegraad = as.factor(Urbanisatiegraad),
    buurt_fe = as.factor(buurt_nr_2022)
  )][
    !is.na(house_catg) # Remove missing categories
  ]
  
  # Convert back to data.frame for compatibility
  result <- as.data.frame(dt)
  
  # Clean up
  rm(dt)
  gc()
  
  return(result)
}

# 2. NEIGHBORHOOD METRICS CALCULATION
# ============================================
calculate_neighborhood_metrics <- function(data) {
  cat("Calculating neighborhood metrics...\n")
  
  # Use data.table for fast aggregation
  dt <- data.table(data)
  
  # Calculate metrics by neighborhood
  neighborhood_metrics <- dt[, .(
    total_properties = .N,
    total_neighborhood_floor_space = sum(GebruiksoppervlakteWoonfunctie, na.rm = TRUE),
    total_floorspace_smallh_garden = sum(GebruiksoppervlakteWoonfunctie[house_catg == "smallh_garden"], na.rm = TRUE),
    total_floorspace_smallh_nogarden = sum(GebruiksoppervlakteWoonfunctie[house_catg == "smallh_nogarden"], na.rm = TRUE),
    total_floorspace_bigh_garden = sum(GebruiksoppervlakteWoonfunctie[house_catg == "bigh_garden"], na.rm = TRUE),
    total_floorspace_bigh_nogarden = sum(GebruiksoppervlakteWoonfunctie[house_catg == "bigh_nogarden"], na.rm = TRUE)
  ), by = buurt_nr_2022][, `:=`(
    # Create log transformations
    log_total_neighborhood_floorspace = log(total_neighborhood_floor_space + 1),
    log_total_floorspace_smallh_garden = log(total_floorspace_smallh_garden + 1),
    log_total_floorspace_smallh_nogarden = log(total_floorspace_smallh_nogarden + 1),
    log_total_floorspace_bigh_garden = log(total_floorspace_bigh_garden + 1),
    log_total_floorspace_bigh_nogarden = log(total_floorspace_bigh_nogarden + 1)
  )]
  
  result <- as.data.frame(neighborhood_metrics)
  rm(dt, neighborhood_metrics)
  gc()
  
  return(result)
}

# 3. OPTIMIZED MODEL FITTING FUNCTION
# ==================================
fit_ols_model <- function(data, housing_category) {
  cat(sprintf("Fitting OLS model for %s...\n", housing_category))
  
  # Efficient data filtering
  model_data <- data[data$house_catg == housing_category, ]
  n_obs <- nrow(model_data)
  
  if (n_obs < 50) {
    cat(sprintf("Insufficient observations (%d) for %s\n", n_obs, housing_category))
    return(list(success = FALSE, category = housing_category, n_obs = n_obs))
  }
  
  # Define model variables efficiently
  own_category_var <- switch(housing_category,
                             "smallh_garden" = "log_total_floorspace_smallh_garden",
                             "smallh_nogarden" = "log_total_floorspace_smallh_nogarden", 
                             "bigh_garden" = "log_total_floorspace_bigh_garden",
                             "bigh_nogarden" = "log_total_floorspace_bigh_nogarden"
  )
  
  # Construct formula with room controls
  formula_vars <- c(
    "log_floorspace",                        # Property size (pre-computed log)
    "built_post_1980",                       # Construction year dummy
    "rooms_2_or_less",                       # Room control: 2 or fewer rooms
    #"rooms_more_than_2",                     # Room control: more than 2 rooms
    own_category_var,                        # Segmentation: own category
    "log_total_neighborhood_floorspace",     # Segmentation: total neighborhood
    "education_count_10km",                  # Education amenities
    "Urbanisatiegraad"                       # Urbanization control
  )
  
  model_formula <- as.formula(paste("log_price ~", paste(formula_vars, collapse = " + ")))
  
  # Fit model with error handling
  tryCatch({
    model <- lm(model_formula, data = model_data)
    model_summary <- summary(model)
    
    return(list(
      model = model,
      summary = model_summary,
      category = housing_category,
      formula = deparse(model_formula),
      n_obs = n_obs,
      success = TRUE,
      # Store key statistics to reduce memory usage
      r_squared = model_summary$r.squared,
      adj_r_squared = model_summary$adj.r.squared,
      coefficients = broom::tidy(model)
    ))
  }, error = function(e) {
    cat(sprintf("Error fitting model for %s: %s\n", housing_category, e$message))
    return(list(
      success = FALSE,
      category = housing_category,
      error = e$message,
      n_obs = n_obs
    ))
  })
}

# 4. EFFICIENT RESULTS DISPLAY
# ===========================
display_model_results <- function(model_result) {
  if (!model_result$success) {
    cat(sprintf("Model failed for %s - Error: %s\n", 
                model_result$category, model_result$error))
    return(NULL)
  }
  
  cat("\n", paste(rep("=", 80), collapse=""), "\n")
  cat("OLS RESULTS FOR:", toupper(model_result$category), "\n")
  cat("Observations:", model_result$n_obs, 
      "| R²:", round(model_result$r_squared, 4),
      "| Adj R²:", round(model_result$adj_r_squared, 4), "\n")
  cat(paste(rep("=", 80), collapse=""), "\n")
  
  # Process coefficients efficiently
  coefs <- model_result$coefficients %>%
    mutate(
      significance = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01 ~ "**", 
        p.value < 0.05 ~ "*",
        p.value < 0.1 ~ ".",
        TRUE ~ ""
      ),
      variable_group = case_when(
        term == "log_floorspace" ~ "1. Property Size",
        term == "built_post_1980" ~ "2. Construction Age",
        term %in% c("rooms_2_or_less") ~ "3. Room Count",
        grepl("log_total_floorspace_.*_(garden|nogarden)$", term) ~ "4. Own Category",
        term == "log_total_neighborhood_floorspace" ~ "5. Neighborhood",
        term == "education_count_10km" ~ "6. Education",
        grepl("Urbanisatiegraad", term) ~ "7. Urbanization",
        TRUE ~ "8. Other"
      )
    ) %>%
    arrange(variable_group, desc(abs(estimate)))
  
  # Display key results
  print(coefs %>% select(variable_group, term, estimate, std.error, p.value, significance))
  
  return(coefs)
}

# 5. MAIN EXECUTION
# ================
cat("Starting optimized OLS analysis...\n")

# Prepare data efficiently
df_clean <- prepare_regression_data(df_nvm25_sf)

# Check data quality
cat("\nData summary:\n")
cat("Total observations:", nrow(df_clean), "\n")
print(table(df_clean$house_catg, useNA = "ifany"))
print(table(df_clean$built_post_1980, df_clean$rooms_2_or_less, useNA = "ifany"))

# Calculate neighborhood metrics
neighborhood_data <- calculate_neighborhood_metrics(df_clean)

# Create final regression dataset
cat("Merging neighborhood data...\n")
df_regression <- merge(df_clean, neighborhood_data, by = "buurt_nr_2022", all.x = TRUE)

# Clean up intermediate objects
rm(df_nvm25_sf, df_clean, neighborhood_data)
gc()

cat("Final dataset size:", nrow(df_regression), "observations\n")

# 6. FIT MODELS FOR ALL CATEGORIES
# ===============================
housing_categories <- c("smallh_garden", "smallh_nogarden", "bigh_garden", "bigh_nogarden")
model_results <- list()

for (category in housing_categories) {
  if (sum(df_regression$house_catg == category, na.rm = TRUE) > 0) {
    model_results[[category]] <- fit_ols_model(df_regression, category)
  }
}

# 7. DISPLAY AND EXPORT RESULTS
# ============================
cat("\n", paste(rep("=", 100), collapse=""), "\n")
cat("OLS HEDONIC MODELS WITH ROOM CONTROLS AND CONSTRUCTION AGE\n")
cat(paste(rep("=", 100), collapse=""), "\n")

all_coefficients <- list()
for (category in names(model_results)) {
  all_coefficients[[category]] <- display_model_results(model_results[[category]])
}

# Create comprehensive summary table
# Modified create_summary_table function to include urbanization effects
# Enhanced create_summary_table function to include own category and neighborhood effects
create_summary_table <- function(results) {
  summary_rows <- list()
  
  for (category in names(results)) {
    result <- results[[category]]
    
    if (result$success) {
      coefs <- result$coefficients
      
      # Extract key coefficients
      get_coef <- function(term_name) {
        coef_row <- coefs[coefs$term == term_name, ]
        if (nrow(coef_row) > 0) {
          list(estimate = coef_row$estimate, pvalue = coef_row$p.value)
        } else {
          list(estimate = NA, pvalue = NA)
        }
      }
      
      living_space <- get_coef("log_floorspace")
      post_1980 <- get_coef("built_post_1980")
      rooms_2_less <- get_coef("rooms_2_or_less")
      education <- get_coef("education_count_10km")
      
      # Extract own category effects
      own_category_var <- switch(category,
                                 "smallh_garden" = "log_total_floorspace_smallh_garden",
                                 "smallh_nogarden" = "log_total_floorspace_smallh_nogarden", 
                                 "bigh_garden" = "log_total_floorspace_bigh_garden",
                                 "bigh_nogarden" = "log_total_floorspace_bigh_nogarden"
      )
      own_category <- get_coef(own_category_var)
      
      # Extract neighborhood effect
      neighborhood <- get_coef("log_total_neighborhood_floorspace")
      
      # Extract urbanization coefficients (assuming factor levels)
      urban_levels <- coefs[grepl("Urbanisatiegraad", coefs$term), ]
      
      # Create base summary
      base_summary <- data.frame(
        Category = category,
        N_Obs = result$n_obs,
        R_Squared = round(result$r_squared, 4),
        Adj_R_Squared = round(result$adj_r_squared, 4),
        
        Living_Space_Elasticity = round(living_space$estimate, 3),
        Living_Space_Pvalue = round(living_space$pvalue, 4),
        
        Post_1980_Premium_Pct = round((exp(post_1980$estimate) - 1) * 100, 2),
        Post_1980_Pvalue = round(post_1980$pvalue, 4),
        
        Rooms_2Less_Effect_Pct = round((exp(rooms_2_less$estimate) - 1) * 100, 2),
        Rooms_2Less_Pvalue = round(rooms_2_less$pvalue, 4),
        
        # Own Category Effect (Segmentation)
        Own_Category_Elasticity = round(own_category$estimate, 3),
        Own_Category_Pvalue = round(own_category$pvalue, 4),
        
        # Neighborhood Effect (Total Floorspace)
        Neighborhood_Elasticity = round(neighborhood$estimate, 3),
        Neighborhood_Pvalue = round(neighborhood$pvalue, 4),
        
        Education_Effect = round(education$estimate, 6),
        Education_Pvalue = round(education$pvalue, 4)
      )
      
      # Add urbanization effects dynamically
      if (nrow(urban_levels) > 0) {
        for (i in 1:nrow(urban_levels)) {
          level_name <- gsub("Urbanisatiegraad", "", urban_levels$term[i])
          base_summary[[paste0("Urban_", level_name, "_Effect_Pct")]] <- round((exp(urban_levels$estimate[i]) - 1) * 100, 2)
          base_summary[[paste0("Urban_", level_name, "_Pvalue")]] <- round(urban_levels$p.value[i], 4)
        }
      }
      
      summary_rows[[category]] <- base_summary
    }
  }
  
  do.call(rbind, summary_rows)
}

# Enhanced results display to show segmentation effects
display_model_results_enhanced <- function(model_result) {
  if (!model_result$success) {
    cat(sprintf("Model failed for %s - Error: %s\n", 
                model_result$category, model_result$error))
    return(NULL)
  }
  
  cat("\n", paste(rep("=", 80), collapse=""), "\n")
  cat("OLS RESULTS FOR:", toupper(model_result$category), "\n")
  cat("Observations:", model_result$n_obs, 
      "| R²:", round(model_result$r_squared, 4),
      "| Adj R²:", round(model_result$adj_r_squared, 4), "\n")
  cat(paste(rep("=", 80), collapse=""), "\n")
  
  # Process coefficients efficiently
  coefs <- model_result$coefficients %>%
    mutate(
      significance = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01 ~ "**", 
        p.value < 0.05 ~ "*",
        p.value < 0.1 ~ ".",
        TRUE ~ ""
      ),
      variable_group = case_when(
        term == "log_floorspace" ~ "1. Property Size",
        term == "built_post_1980" ~ "2. Construction Age",
        term %in% c("rooms_2_or_less") ~ "3. Room Count",
        grepl("log_total_floorspace_.*_(garden|nogarden)$", term) ~ "4. Own Category (Segmentation)",
        term == "log_total_neighborhood_floorspace" ~ "5. Neighborhood Total",
        term == "education_count_10km" ~ "6. Education",
        grepl("Urbanisatiegraad", term) ~ "7. Urbanization",
        TRUE ~ "8. Other"
      )
    ) %>%
    arrange(variable_group, desc(abs(estimate)))
  
  # Display key results with interpretation
  cat("\nKEY COEFFICIENTS:\n")
  print(coefs %>% select(variable_group, term, estimate, std.error, p.value, significance))
  
  # Highlight segmentation effects
  own_category_coef <- coefs[grepl("log_total_floorspace_.*_(garden|nogarden)$", coefs$term), ]
  neighborhood_coef <- coefs[coefs$term == "log_total_neighborhood_floorspace", ]
  
  if (nrow(own_category_coef) > 0) {
    cat(sprintf("\n>>> OWN CATEGORY EFFECT: %.3f (p=%.4f) %s\n",
                own_category_coef$estimate, own_category_coef$p.value, own_category_coef$significance))
  }
  
  if (nrow(neighborhood_coef) > 0) {
    cat(sprintf(">>> NEIGHBORHOOD EFFECT: %.3f (p=%.4f) %s\n",
                neighborhood_coef$estimate, neighborhood_coef$p.value, neighborhood_coef$significance))
  }
  
  return(coefs)
}

# Export results
summary_table <- create_summary_table(model_results)

cat("\nSUMMARY TABLE:\n")
print(summary_table)

# Export to CSV
write.csv(summary_table, "~/Sanmoy_ESE/Data/Local_segmen/optimized_ols_results_with_rooms.csv", row.names = FALSE)

