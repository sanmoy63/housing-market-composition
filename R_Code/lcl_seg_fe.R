# STANDARDIZED HEDONIC PRICE MODEL WITH HOUSING CATEGORY INTERACTIONS
# Modified version with combined time and regional fixed effects
# =====================================================================

# Function to create interaction variables for each housing category
create_housing_category_interactions <- function(dt) {
  cat("Creating housing category interaction variables...\n")
  
  # Create binary indicators for each housing category
  dt[, smallh_garden := ifelse(house_catg == "smallh_garden", 1, 0)]
  dt[, smallh_nogarden := ifelse(house_catg == "smallh_nogarden", 1, 0)]
  dt[, bigh_garden := ifelse(house_catg == "bigh_garden", 1, 0)]
  dt[, bigh_nogarden := ifelse(house_catg == "bigh_nogarden", 1, 0)]
  
  # Create interaction variables for property characteristics
  # These allow each housing category to have different effects
  
  # Floor space interactions
  dt[, log_floorspace_smallh_garden := log_floorspace * smallh_garden]
  dt[, log_floorspace_smallh_nogarden := log_floorspace * smallh_nogarden]
  dt[, log_floorspace_bigh_garden := log_floorspace * bigh_garden]
  dt[, log_floorspace_bigh_nogarden := log_floorspace * bigh_nogarden]
  
  # Own type floor space
  dt[, own_category_log_floorspace := fcase(
    house_catg == "smallh_garden", log_floorspace_smallh_garden,
    house_catg == "smallh_nogarden", log_floorspace_smallh_nogarden,
    house_catg == "bigh_garden", log_floorspace_bigh_garden,
    house_catg == "bigh_nogarden", log_floorspace_bigh_nogarden
  )]
  
  # Built post-1980 interactions
  dt[, built_post_1980_smallh_garden := built_post_1980 * smallh_garden]
  dt[, built_post_1980_smallh_nogarden := built_post_1980 * smallh_nogarden]
  dt[, built_post_1980_bigh_garden := built_post_1980 * bigh_garden]
  dt[, built_post_1980_bigh_nogarden := built_post_1980 * bigh_nogarden] 
  
 
  
  # Small rooms interactions
  dt[, rooms_2_or_less_smallh_garden := rooms_2_or_less * smallh_garden]
  dt[, rooms_2_or_less_smallh_nogarden := rooms_2_or_less * smallh_nogarden]
  dt[, rooms_2_or_less_bigh_garden := rooms_2_or_less * bigh_garden]
  dt[, rooms_2_or_less_bigh_nogarden := rooms_2_or_less * bigh_nogarden]
  
  # Create conditional neighborhood variables
  # Each category gets its own neighborhood effect
  dt[, own_category_neigh_smallh_garden := ifelse(house_catg == "smallh_garden", 
                                                  log_total_floorspace_smallh_garden, 0)]
  dt[, own_category_neigh_smallh_nogarden := ifelse(house_catg == "smallh_nogarden", 
                                                    log_total_floorspace_smallh_nogarden, 0)]
  dt[, own_category_neigh_bigh_garden := ifelse(house_catg == "bigh_garden", 
                                                log_total_floorspace_bigh_garden, 0)]
  dt[, own_category_neigh_bigh_nogarden := ifelse(house_catg == "bigh_nogarden", 
                                                  log_total_floorspace_bigh_nogarden, 0)]
  
  # Neighborhood characteristics interactions
  dt[, log_total_neigh_floorspace_smallh_garden := log_total_neighborhood_floor_space * smallh_garden]
  dt[, log_total_neigh_floorspace_smallh_nogarden := log_total_neighborhood_floor_space * smallh_nogarden]
  dt[, log_total_neigh_floorspace_bigh_garden := log_total_neighborhood_floor_space * bigh_garden]
  dt[, log_total_neigh_floorspace_bigh_nogarden := log_total_neighborhood_floor_space * bigh_nogarden]
  
  # Education facilities interactions (if available)
  if("education_count_10km" %in% names(dt)) {
    dt[, education_smallh_garden := education_count_10km * smallh_garden]
    dt[, education_smallh_nogarden := education_count_10km * smallh_nogarden]
    dt[, education_bigh_garden := education_count_10km * bigh_garden]
    dt[, education_bigh_nogarden := education_count_10km * bigh_nogarden]
  }
  
  # NEW: Create combined time-regional fixed effect variable
  # This combines municipality, year, and age category into one interaction
  dt[, combined_fixed_effect := paste(Woonplaats, transaction_year, age_category, sep = "_")]
  
  cat("Housing category interaction variables created successfully!\n")
  cat("Combined fixed effect variable created: Woonplaats_transaction_year_age_category\n")
  cat("Note: Average neighborhood price interactions have been removed from the model.\n")
  return(dt)
}

# Function to fit the standardized model with all housing categories
fit_standardized_hedonic_model <- function(dt, neighborhood_metrics) {
  cat("\n=== Fitting Standardized Hedonic Model with Combined Fixed Effects ===\n")
  
  # Merge with neighborhood metrics
  model_dt <- neighborhood_metrics[dt, on = "buurt_nr_2022"]
  
  # Create interaction variables
  model_dt <- create_housing_category_interactions(model_dt)
  
  # Check sample sizes by category
  cat("\nSample sizes by housing category:\n")
  print(model_dt[, .N, by = house_catg])
  
  # Check if education variable exists
  has_education <- "education_count_10km" %in% names(model_dt)
  cat("Education facilities variable available:", has_education, "\n")
  
  # Check the combined fixed effect variable
  n_combined_effects <- length(unique(model_dt$combined_fixed_effect))
  cat("Number of combined fixed effects (Municipality × Year × Age):", n_combined_effects, "\n")
  
  # Define the standardized formula
  # Base effects (common to all categories)
  base_effects <- c(
    # Housing category fixed effects (one category omitted as reference)
    "smallh_nogarden", "bigh_garden", "bigh_nogarden"  # smallh_garden is reference
  )
  
  # Property characteristic interactions (category-specific effects)
  property_interactions <- c(
    # Floor space effects by category
    "log_floorspace_smallh_garden", "log_floorspace_smallh_nogarden", 
    "log_floorspace_bigh_garden", "log_floorspace_bigh_nogarden",
    
    # Built post-1980 effects by category
    "built_post_1980_smallh_garden", "built_post_1980_smallh_nogarden",
    "built_post_1980_bigh_garden", "built_post_1980_bigh_nogarden",
    
    # Small rooms effects by category
    "rooms_2_or_less_smallh_garden", "rooms_2_or_less_smallh_nogarden",
    "rooms_2_or_less_bigh_garden", "rooms_2_or_less_bigh_nogarden"
  )
  
  # Neighborhood interactions (category-specific neighborhood effects)
  neighborhood_interactions <- c(
    # Own category neighborhood effects
    "own_category_neigh_smallh_garden", "own_category_neigh_smallh_nogarden",
    "own_category_neigh_bigh_garden", "own_category_neigh_bigh_nogarden",
    
    # Total neighborhood floor space effects by category
    "log_total_neigh_floorspace_smallh_garden", "log_total_neigh_floorspace_smallh_nogarden",
    "log_total_neigh_floorspace_bigh_garden", "log_total_neigh_floorspace_bigh_nogarden"
  )
  
  # Common neighborhood effects (same for all categories)
  common_neighborhood <- c(
    "share_built_post_1980", "share_small_rooms", "share_small_houses"
  )
  
  # Combine all variables
  all_vars <- c(base_effects, property_interactions, neighborhood_interactions, common_neighborhood)
  
  # Add education interactions if available
  if(has_education) {
    education_interactions <- c(
      "education_smallh_garden", "education_smallh_nogarden", 
      "education_bigh_garden", "education_bigh_nogarden"
    )
    all_vars <- c(all_vars, education_interactions)
    cat("Including education facility interactions\n")
  }
  
  # Add urbanization controls if available
  if("Urbanisatiegraad" %in% names(model_dt) && length(unique(model_dt$Urbanisatiegraad)) > 1) {
    all_vars <- c(all_vars, "Urbanisatiegraad")
    cat("Including urbanization controls\n")
  }
  
  # MODIFIED: Construct the formula with combined fixed effects
  # Instead of separate fixed effects, use the combined interaction
  formula_str <- paste0(
    "log_price ~ ", 
    paste(all_vars, collapse = " + "),
    " | combined_fixed_effect"  # Single combined fixed effect
  )
  
  cat("\nModified Formula with Combined Fixed Effects:\n")
  cat(formula_str, "\n")
  cat("Total sample size:", nrow(model_dt), "\n")
  cat("Combined fixed effects:", n_combined_effects, "\n")
  cat("Note: Municipality × Year × Age interactions are now captured in one fixed effect.\n")
  
  # Fit the model
  tryCatch({
    model <- feols(
      as.formula(formula_str), 
      data = model_dt,
      cluster = ~ buurt_nr_2022,
      lean = TRUE,
      notes = FALSE
    )
    
    # Extract coefficients using robust method
    coef_df <- extract_model_coefficients(model)
    
    # Add significance stars
    coef_df$significance <- ifelse(coef_df$p.value < 0.001, "***",
                                   ifelse(coef_df$p.value < 0.01, "**",
                                          ifelse(coef_df$p.value < 0.05, "*",
                                                 ifelse(coef_df$p.value < 0.1, ".", ""))))
    
    # Calculate R-squared
    r_squared <- tryCatch(r2(model, "r2"), error = function(e) summary(model)$r.squared)
    adj_r_squared <- tryCatch(r2(model, "ar2"), error = function(e) summary(model)$adj.r.squared)
    
    # Get information about the combined fixed effects
    n_combined_effects <- length(unique(model_dt$combined_fixed_effect))
    
    cat("Modified model with combined fixed effects fitted successfully!\n")
    cat("R-squared:", round(r_squared, 4), "\n")
    cat("Combined fixed effects (Municipality × Year × Age):", n_combined_effects, "\n")
    
    return(list(
      success = TRUE,
      model = model,
      coefficients = coef_df,
      r_squared = r_squared,
      adj_r_squared = adj_r_squared,
      n_obs = nrow(model_dt),
      n_combined_effects = n_combined_effects,
      formula = formula_str,
      sample_by_category = model_dt[, .N, by = house_catg]
    ))
    
  }, error = function(e) {
    cat("ERROR fitting modified model:", e$message, "\n")
    return(list(success = FALSE, error = e$message))
  })
}

# Function to interpret the modified results
interpret_standardized_results <- function(model_result) {
  if(!model_result$success) {
    cat("Model fitting failed. Cannot interpret results.\n")
    return(NULL)
  }
  
  coef_df <- model_result$coefficients
  
  cat("\n=== INTERPRETATION OF MODIFIED HEDONIC MODEL ===\n")
  cat("This model estimates a single equation where housing categories have:\n")
  cat("1. Different intercepts (category fixed effects)\n")
  cat("2. Different slopes for property characteristics\n")
  cat("3. Different neighborhood effects\n")
  cat("4. Combined Municipality × Year × Age fixed effects\n")
  cat("Note: Average neighborhood price interactions have been removed from this model.\n\n")
  
  # Interpret category fixed effects
  cat("HOUSING CATEGORY EFFECTS (relative to small houses with garden):\n")
  category_effects <- coef_df[grepl("^(smallh_nogarden|bigh_garden|bigh_nogarden)$", coef_df$term), ]
  for(i in 1:nrow(category_effects)) {
    effect_pct <- (exp(category_effects$estimate[i]) - 1) * 100
    cat(sprintf("• %s: %.2f%% %s %s\n", 
                category_effects$term[i], 
                abs(effect_pct),
                ifelse(effect_pct > 0, "premium", "discount"),
                category_effects$significance[i]))
  }
  
  # Interpret property characteristic effects by category
  cat("\nPROPERTY CHARACTERISTIC EFFECTS BY CATEGORY:\n")
  
  # Floor space effects
  cat("Floor space elasticity by category:\n")
  floorspace_effects <- coef_df[grepl("log_floorspace_", coef_df$term), ]
  for(i in 1:nrow(floorspace_effects)) {
    cat(sprintf("• %s: %.3f %s\n", 
                gsub("log_floorspace_", "", floorspace_effects$term[i]), 
                floorspace_effects$estimate[i],
                floorspace_effects$significance[i]))
  }
  
  # Built post-1980 effects
  cat("\nPost-1980 construction premium by category:\n")
  built_effects <- coef_df[grepl("built_post_1980_", coef_df$term), ]
  for(i in 1:nrow(built_effects)) {
    effect_pct <- (exp(built_effects$estimate[i]) - 1) * 100
    cat(sprintf("• %s: %.2f%% %s %s\n", 
                gsub("built_post_1980_", "", built_effects$term[i]), 
                abs(effect_pct),
                ifelse(effect_pct > 0, "premium", "discount"),
                built_effects$significance[i]))
  }
  
  cat("\nMODIFIED MODEL SUMMARY:\n")
  cat("• Total observations:", model_result$n_obs, "\n")
  cat("• R-squared:", round(model_result$r_squared, 4), "\n")
  cat("• Adjusted R-squared:", round(model_result$adj_r_squared, 4), "\n")
  cat("• Combined fixed effects (Municipality × Year × Age):", model_result$n_combined_effects, "\n")
  
  return(coef_df)
}

# Main function to run the modified analysis
run_standardized_hedonic_analysis <- function(data_file_path) {
  cat("🚀 Starting Modified Hedonic Price Analysis with Combined Fixed Effects...\n")
  cat("Data file:", data_file_path, "\n")
  cat("Timestamp:", Sys.time(), "\n")
  cat("Modification: Combined Municipality × Year × Age fixed effects.\n\n")
  
  # Load and prepare data
  dt_main <- prepare_segmented_data(data_file_path)
  
  # Calculate neighborhood metrics
  neighborhood_metrics <- calculate_segmented_neighborhood_metrics(dt_main)
  
  # Fit the modified model
  model_result <- fit_standardized_hedonic_model(dt_main, neighborhood_metrics)
  
  # Interpret results
  interpreted_results <- interpret_standardized_results(model_result)
  
  # Save results
  output_dir <- "~/Sanmoy_ESE/Data/Local_segmen/"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  # Save detailed results
  modified_file <- file.path(output_dir, "modified_hedonic_results_combined_fe.rds")
  saveRDS(list(
    model_result = model_result,
    coefficients = interpreted_results,
    interpretation = "Single equation with category interactions and combined fixed effects (Municipality × Year × Age)"
  ), modified_file)
  
  cat("\n✅ MODIFIED ANALYSIS COMPLETE!\n")
  cat("Results saved to:", modified_file, "\n")
  cat("Note: Fixed effects are now combined (Municipality × Year × Age).\n")
  
  return(model_result)
}

# Modified function to load and display results
load_and_display_results <- function(results_file = "~/Sanmoy_ESE/Data/Local_segmen/modified_hedonic_results_combined_fe.rds") {
  cat("📂 Loading modified hedonic results with combined fixed effects...\n")
  
  # Load the results
  if(file.exists(results_file)) {
    loaded_results <- readRDS(results_file)
    cat("✅ Results loaded successfully!\n")
    cat("Note: This model uses combined Municipality × Year × Age fixed effects.\n\n")
  } else {
    cat("❌ Results file not found. Please run the analysis first.\n")
    return(NULL)
  }
  
  # Extract components
  model_result <- loaded_results$model_result
  coefficients <- loaded_results$coefficients
  
  # Display basic model information
  cat("=== MODIFIED MODEL SUMMARY ===\n")
  cat("• Total observations:", model_result$n_obs, "\n")
  cat("• R-squared:", round(model_result$r_squared, 4), "\n")
  cat("• Adjusted R-squared:", round(model_result$adj_r_squared, 4), "\n")
  cat("• Combined fixed effects (Municipality × Year × Age):", model_result$n_combined_effects, "\n")
  
  # Display sample distribution
  cat("\n=== SAMPLE DISTRIBUTION BY CATEGORY ===\n")
  print(model_result$sample_by_category)
  
  # Display key coefficients by category
  cat("\n=== KEY RESULTS BY HOUSING CATEGORY ===\n")
  
  # Rest of the display code remains the same...
  # [Previous display code for categories, floor space, etc.]
  
  return(loaded_results)
}

# Example usage:
 results <- run_standardized_hedonic_analysis("~/Sanmoy_ESE/Data/housing_with_education_facilities.rds")
 
 
 
# 2. LOAD RESULTS-------------------------------------------------
 # Enhanced comparison table including education and urbanization effects
 # =====================================================================
 
 # Load results (assuming you've already loaded them)
 results_file <- "~/Sanmoy_ESE/Data/Local_segmen/modified_hedonic_results_combined_fe.rds"
 results <- readRDS(results_file)
 coef_df <- results$coefficients
 
 # Model summary
 cat("=== ENHANCED MODEL SUMMARY ===\n")
 cat("Observations:", results$model_result$n_obs, "\n")
 cat("R-squared:", round(results$model_result$r_squared, 4), "\n")
 cat("Combined fixed effects:", results$model_result$n_combined_effects, "\n\n")
 
 # Create enhanced comparison table
 enhanced_comparison <- data.frame(
   Category = c("smallh_garden", "smallh_nogarden", "bigh_garden", "bigh_nogarden"),
   Premium_pct = c(0, NA, NA, NA),
   Floorspace_Elasticity = NA,
   Post1980_Premium_pct = NA,
   Education_Effect = NA,
   Education_Significant = NA
 )
 
 # Fill in values for each category
 for(i in 1:nrow(enhanced_comparison)) {
   cat <- enhanced_comparison$Category[i]
   
   # Category premium (vs smallh_garden reference)
   if(cat != "smallh_garden") {
     coef_row <- coef_df[coef_df$term == cat, ]
     if(nrow(coef_row) > 0) {
       enhanced_comparison$Premium_pct[i] <- round((exp(coef_row$estimate) - 1) * 100, 2)
     }
   }
   
   # Floor space elasticity
   floor_var <- paste0("log_floorspace_", cat)
   coef_row <- coef_df[coef_df$term == floor_var, ]
   if(nrow(coef_row) > 0) {
     enhanced_comparison$Floorspace_Elasticity[i] <- round(coef_row$estimate, 3)
   }
   
   # Post-1980 premium
   built_var <- paste0("built_post_1980_", cat)
   coef_row <- coef_df[coef_df$term == built_var, ]
   if(nrow(coef_row) > 0) {
     enhanced_comparison$Post1980_Premium_pct[i] <- round((exp(coef_row$estimate) - 1) * 100, 2)
   }
   
   # Education effect
   edu_var <- paste0("education_", cat)
   coef_row <- coef_df[coef_df$term == edu_var, ]
   if(nrow(coef_row) > 0) {
     enhanced_comparison$Education_Effect[i] <- round(coef_row$estimate, 6)
     enhanced_comparison$Education_Significant[i] <- ifelse(coef_row$p.value < 0.05, "Yes", "No")
   }
 }
 
 # Display enhanced comparison table
 cat("=== ENHANCED COMPARISON TABLE ===\n")
 print(enhanced_comparison, row.names = FALSE)
 
 # Detailed education effects analysis
 cat("\n=== DETAILED EDUCATION EFFECTS ANALYSIS ===\n")
 edu_effects <- coef_df[grepl("education_", coef_df$term), ]
 if(nrow(edu_effects) > 0) {
   cat("Education facility effects (coefficient per additional facility within 10km):\n")
   for(i in 1:nrow(edu_effects)) {
     category <- gsub("education_", "", edu_effects$term[i])
     coef_val <- edu_effects$estimate[i]
     p_val <- edu_effects$p.value[i]
     sig <- ifelse(p_val < 0.001, "***", 
                   ifelse(p_val < 0.01, "**", 
                          ifelse(p_val < 0.05, "*", 
                                 ifelse(p_val < 0.1, ".", ""))))
     
     # Calculate percentage effect for one additional facility
     pct_effect <- (exp(coef_val) - 1) * 100
     
     cat(sprintf("   %s: %.6f (%.4f%% price increase per facility) %s\n", 
                 category, coef_val, pct_effect, sig))
   }
 } else {
   cat("No education facility effects found in the model.\n")
 }
 
 # Urbanization effects analysis
 cat("\n=== URBANIZATION EFFECTS ANALYSIS ===\n")
 urban_effects <- coef_df[grepl("Urbanisatiegraad|urbanization", coef_df$term, ignore.case = TRUE), ]
 if(nrow(urban_effects) > 0) {
   cat("Urbanization level effects:\n")
   for(i in 1:nrow(urban_effects)) {
     coef_val <- urban_effects$estimate[i]
     p_val <- urban_effects$p.value[i]
     sig <- ifelse(p_val < 0.001, "***", 
                   ifelse(p_val < 0.01, "**", 
                          ifelse(p_val < 0.05, "*", 
                                 ifelse(p_val < 0.1, ".", ""))))
     
     pct_effect <- (exp(coef_val) - 1) * 100
     cat(sprintf("   %s: %.4f (%.2f%% effect) %s\n", 
                 urban_effects$term[i], coef_val, pct_effect, sig))
   }
 } else {
   cat("No urbanization effects found in the model.\n")
   cat("Note: Urbanization effects may be absorbed by the combined fixed effects.\n")
 }
 
 # Create summary statistics for education effects
 if(nrow(edu_effects) > 0) {
   cat("\n=== EDUCATION EFFECTS SUMMARY ===\n")
   
   # Calculate mean and range of education effects
   edu_coefs <- edu_effects$estimate
   cat("Education coefficient statistics:\n")
   cat(sprintf("   Mean: %.6f\n", mean(edu_coefs)))
   cat(sprintf("   Min:  %.6f (%s)\n", min(edu_coefs), 
               edu_effects$term[which.min(edu_coefs)]))
   cat(sprintf("   Max:  %.6f (%s)\n", max(edu_coefs), 
               edu_effects$term[which.max(edu_coefs)]))
   cat(sprintf("   Range: %.6f\n", max(edu_coefs) - min(edu_coefs)))
   
   # Check significance
   sig_effects <- sum(edu_effects$p.value < 0.05)
   cat(sprintf("   Significant effects (p < 0.05): %d out of %d\n", 
               sig_effects, nrow(edu_effects)))
 }
 
 # Save enhanced comparison table
 write.csv(enhanced_comparison, 
           "~/Sanmoy_ESE/Data/Local_segmen/enhanced_comparison_education_urban.csv", 
           row.names = FALSE)
 
 cat("\n=== FILES SAVED ===\n")
 cat("Enhanced comparison table saved to:\n")
 cat("~/Sanmoy_ESE/Data/Local_segmen/enhanced_comparison_education_urban.csv\n")
 
 # Additional analysis: Compare education sensitivity across categories
 if(nrow(edu_effects) > 0) {
   cat("\n=== EDUCATION SENSITIVITY RANKING ===\n")
   edu_ranking <- edu_effects[order(edu_effects$estimate, decreasing = TRUE), ]
   cat("Housing categories ranked by education sensitivity (highest to lowest):\n")
   for(i in 1:nrow(edu_ranking)) {
     category <- gsub("education_", "", edu_ranking$term[i])
     coef_val <- edu_ranking$estimate[i]
     p_val <- edu_ranking$p.value[i]
     sig <- ifelse(p_val < 0.05, " (significant)", " (not significant)")
     cat(sprintf("   %d. %s: %.6f%s\n", i, category, coef_val, sig))
   }
 }
 
 # Display model diagnostics
 cat("\n=== MODEL DIAGNOSTICS ===\n")
 cat("Sample sizes by category:\n")
 print(results$model_result$sample_by_category)
 
 cat("\nKey model statistics:\n")
 cat(sprintf("   Total observations: %d\n", results$model_result$n_obs))
 cat(sprintf("   R-squared: %.4f\n", results$model_result$r_squared))
 cat(sprintf("   Adjusted R-squared: %.4f\n", results$model_result$adj_r_squared))
 cat(sprintf("   Combined fixed effects: %d\n", results$model_result$n_combined_effects))
 
 # Check for any missing education or urbanization variables
 cat("\n=== VARIABLE AVAILABILITY CHECK ===\n")
 all_terms <- coef_df$term
 edu_terms <- grep("education_", all_terms, value = TRUE)
 urban_terms <- grep("Urbanisatiegraad|urbanization", all_terms, value = TRUE, ignore.case = TRUE)
 
 cat("Education variables found:", length(edu_terms), "\n")
 if(length(edu_terms) > 0) {
   cat("   Variables:", paste(edu_terms, collapse = ", "), "\n")
 }
 
 cat("Urbanization variables found:", length(urban_terms), "\n")
 if(length(urban_terms) > 0) {
   cat("   Variables:", paste(urban_terms, collapse = ", "), "\n")
 } else {
   cat("   Note: Urbanization effects may be captured by Municipality fixed effects\n")
 }

 

 
 

 # To get model summary details:
 summary(results$model_result$model)
 
 # To extract full coefficient table:
 results$coefficients
 
 # To test specific category differences:
 library(multcomp)
 glht(results$model_result$model, linfct = "smallh_nogarden - bigh_nogarden = 0")  
 