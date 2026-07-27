# =========================================================================
# VISUALIZE HOUSING PRICES: UNIFORM VS HETEROGENEOUS DEMOGRAPHICS
# =========================================================================
# This script compares the Baseline Equilibrium housing prices derived from
# the heterogeneous demographics model (sge_step5.R) vs. the uniform 
# demographics model (sge_step5_uniform.R).

library(ggplot2)
library(dplyr)
library(tidyr)
library(sf)

# 1. Run Baseline from Heterogeneous Model
message("--- Running Heterogeneous Model Baseline ---")
source("R_Code/sge_step1.R")
source("R_Code/sge_step2.R")
source("R_Code/sge_step3.R")
source("R_Code/sge_step4.R")
# To avoid running the shock in step 5, we just run up to the baseline
source("R_Code/sge_step5.R")
prices_hetero <- baseline_results$prices
locs_hetero <- homelocs

# 2. Run Baseline from Uniform Model
message("--- Running Uniform Model Baseline ---")
source("R_Code/sge_step1_uniform.R")
source("R_Code/sge_step2_uniform.R")
source("R_Code/sge_step3_uniform.R")
source("R_Code/sge_step4_uniform.R")
source("R_Code/sge_step5_uniform.R")
prices_uniform <- baseline_results$prices
locs_uniform <- homelocs

# 3. Align and Compare Prices
message("--- Aligning and Comparing Results ---")

if(!identical(locs_hetero, locs_uniform)) {
  warning("Locations in heterogeneous and uniform models do not perfectly match. Attempting to align.")
}

common_locs <- intersect(locs_hetero, locs_uniform)

# Extract indices for common locations
idx_het <- match(common_locs, locs_hetero)
idx_uni <- match(common_locs, locs_uniform)

# Calculate Percentage Change in Prices (Uniform vs Heterogeneous)
# Positive means Uniform model predicts HIGHER prices than Heterogeneous model
diff_prices <- (prices_uniform[, idx_uni] / prices_hetero[, idx_het] - 1) * 100

results_summary <- data.frame(
  Location = common_locs,
  Price_Change_Type1_Pct = diff_prices[1, ],
  Price_Change_Type2_Pct = diff_prices[2, ],
  Price_Change_Type3_Pct = diff_prices[3, ]
)

# 4. Prepare data for visualization
plot_data <- results_summary %>%
  pivot_longer(
    cols = starts_with("Price_Change"),
    names_to = "Housing_Type",
    values_to = "Price_Change_Pct"
  ) %>%
  mutate(
    Housing_Type = case_when(
      Housing_Type == "Price_Change_Type1_Pct" ~ "Type 1 (< 150 m2, No Garden)",
      Housing_Type == "Price_Change_Type2_Pct" ~ "Type 2 (< 150 m2, Garden)",
      Housing_Type == "Price_Change_Type3_Pct" ~ "Type 3 (> 150 m2)"
    )
  )

# =========================================================================
# OPTION 1: BAR CHARTS (Top 10 absolute price changes per housing type)
# =========================================================================
message("Generating Bar Charts...")

top_changes <- plot_data %>%
  group_by(Housing_Type) %>%
  slice_max(order_by = abs(Price_Change_Pct), n = 10, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(Housing_Type, Price_Change_Pct) %>%
  mutate(Loc_id = factor(paste(Location, Housing_Type, sep = "_"), levels = unique(paste(Location, Housing_Type, sep = "_"))))

p_bar <- ggplot(top_changes, aes(x = Price_Change_Pct, y = Loc_id, fill = Price_Change_Pct > 0)) +
  geom_col() +
  facet_wrap(~ Housing_Type, scales = "free_y") +
  scale_y_discrete(labels = function(x) gsub("_.*", "", x)) +
  scale_fill_manual(values = c("TRUE" = "steelblue", "FALSE" = "tomato"), guide = "none") +
  labs(
    title = "Top 10 Absolute Price Differences: Uniform vs Heterogeneous",
    subtitle = "Percentage Difference in Equilibrium Prices (Uniform relative to Heterogeneous)",
    x = "Price Difference (%)",
    y = "Municipality (Code)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

pdf("Graphs/price_diff_demog_bar_charts.pdf", width = 12, height = 6)
print(p_bar)
invisible(dev.off())
message("Saved bar charts to Graphs/price_diff_demog_bar_charts.pdf")


# =========================================================================
# OPTION 2: SPATIAL MAPS (Choropleth maps across all Netherlands)
# =========================================================================
cat("Retrieving 2019 gemeente shapefile from CBS...\n")
nl_sf <- cbsodataR::cbs_get_sf("gemeente", 2019)

# Merge shapefile with our reshaped results data
map_data <- nl_sf %>%
  left_join(plot_data, by = c("statcode" = "Location")) %>%
  filter(!is.na(Housing_Type))
  
  max_val <- max(abs(map_data$Price_Change_Pct), na.rm = TRUE)
  
  p_map <- ggplot(map_data) +
    geom_sf(aes(fill = Price_Change_Pct), color = "white", size = 0.1) +
    facet_wrap(~ Housing_Type, ncol = 3) +
    scale_fill_distiller(
      palette = "RdBu", 
      direction = -1, 
      limits = c(-max_val, max_val),
      name = "Price\nDiff (%)"
    ) +
    labs(
      title = "Spatial Distribution of Housing Price Differences",
      subtitle = "Uniform vs Heterogeneous Demographics (Uniform relative to Heterogeneous)"
    ) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 12, hjust = 0.5),
      legend.position = "bottom",
      legend.key.width = unit(2, "cm"),
      strip.text = element_text(size = 12, face = "bold", margin = margin(b=10))
    )
  
  pdf("Graphs/price_diff_demog_spatial_maps.pdf", width = 15, height = 7)
  print(p_map)
  invisible(dev.off())
  message("Saved spatial maps to Graphs/price_diff_demog_spatial_maps.pdf")
  
message("\nAll visualizations complete. Check the Graphs/ directory.")