# =========================================================================
# REPLICATE ROTTERDAM HOUSING SUPPLY COUNTERFACTUAL (FIGURE 9 / FIGURE 3.4)
# =========================================================================

# 1. Setup & Override Global Constants
epsilon <- 4.0      # Commuting elasticity
gamma   <- 0.002    # Updated agglomeration elasticity (from thesis)
alpha   <- 0.40      # Housing expenditure share (from thesis)
rho     <- 1.11      # Updated elasticity of substitution (from thesis)

# Load libraries
library(dplyr)
library(tidyr)
library(haven)
library(fixest)
library(sf)
library(ggplot2)
library(patchwork)
library(viridis)

# Run Step 1 (sets up subgroups and defines R packages, but we override parameters)
source("R_Code/sge_step1.R", local = FALSE)

# Force parameter values again to ensure they are overridden in global environment
rho     <- 1.11
gamma   <- 0.002
alpha   <- 0.40
epsilon <- 4.0

# 2. Run Step 2 (Data Loading and Gravity Model PPML)
source("R_Code/sge_step2.R", local = FALSE)

# 3. Run Step 3 (Fundamentals Recovery)
source("R_Code/sge_step3.R", local = FALSE)

# --- RE-CALIBRATE STEP 3 FUNDAMENTALS USING RHO = 1.11 AND UPDATED BETAS ---
# This is crucial because sge_step3.R calibrated amenities using rho = 2.0 and the old betas.
message("Re-calibrating residential amenities with updated parameters (rho = 1.11 and updated betas)...")

# Define updated beta matrix from Table 3.1 of the thesis (page 51)
beta_ij <- matrix(c(
  0.10, 0.52, 0.37,   # Type 1: <65, no children
  0.02, 0.43, 0.55,   # Type 2: <65, children
  0.12, 0.40, 0.48    # Type 3: Seniors (>=65)
), nrow = 3, ncol = 3, byrow = TRUE)

# Calculate baseline price matrix
df_price <- df %>%
  dplyr::select(homeloc, pricem21, pricem22, pricem23) %>%
  distinct() %>%
  arrange(match(homeloc, homelocs))

winsorize <- function(x, prob = 0.025) {
  q_low <- quantile(x, prob, na.rm = TRUE)
  q_high <- quantile(x, 1 - prob, na.rm = TRUE)
  pmax(pmin(x, q_high), q_low)
}

r_base <- rbind(
  winsorize(df_price$pricem21),
  winsorize(df_price$pricem22),
  winsorize(df_price$pricem23)
)

R_ir_base <- matrix(0, nrow = 3, ncol = length(homelocs))
for (i in 1:3) {
  sum_term <- colSums(beta_ij[i, ] * (r_base ^ (1 - rho)))
  R_ir_base[i, ] <- sum_term ^ (1 / (1 - rho))
}

A_raw_df <- df_fe_home %>%
  mutate(
    A_hh1 = exp(homefe1 / epsilon) * (R_ir_base[1, ] ^ alpha),
    A_hh2 = exp(homefe2 / epsilon) * (R_ir_base[2, ] ^ alpha),
    share_3 = hhover65 / sum(hhover65, na.rm = TRUE),
    A_hh3 = (share_3 ^ (1 / epsilon)) * (R_ir_base[3, ] ^ alpha)
  ) %>%
  dplyr::select(homeloc, A_hh1, A_hh2, A_hh3)

final_fundamentals_df <- fundamentals_df %>%
  left_join(A_raw_df, by = c("workloc" = "homeloc")) %>%
  rename(any_of(c(A_hh1 = "A_hh1", A_hh2 = "A_hh2", A_hh3 = "A_hh3"))) %>%
  filter(!is.na(workloc)) %>%
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(is.na(.), median(., na.rm = TRUE), .))) %>%
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(. <= 0, 1e-6, .)))

# Sort fundamentals to match our clean location list
final_fundamentals_df <- final_fundamentals_df %>%
  filter(workloc %in% homelocs) %>%
  arrange(match(workloc, homelocs))

# 4. Load Step 4 (GE Solver function)
source("R_Code/sge_step4.R", local = FALSE)

# Override beta_ij in global environment since sge_step4.R overwrote it
beta_ij <- matrix(c(
  0.10, 0.52, 0.37,
  0.02, 0.43, 0.55,
  0.12, 0.40, 0.48
), nrow = 3, ncol = 3, byrow = TRUE)

# Set solver params
params <- list(
  epsilon = epsilon,
  gamma = gamma,
  alpha = alpha,
  rho = rho,
  N_i = list(N_subgroups$hh1, N_subgroups$hh2, N_subgroups$hh3)
)

# 5. Build Housing Supply Matrix
H_supply_df <- df %>%
  mutate(homeloc = as.character(homeloc)) %>%
  filter(homeloc %in% homelocs) %>%
  dplyr::select(homeloc, floorspaceCBS, floorspace1, floorspace2, floorspace3) %>%
  distinct() %>%
  arrange(match(homeloc, homelocs)) %>%
  mutate(
    fs_sum = floorspace1 + floorspace2 + floorspace3,
    f1 = (floorspace1 / fs_sum) * floorspaceCBS,
    f2 = (floorspace2 / fs_sum) * floorspaceCBS,
    f3 = (floorspace3 / fs_sum) * floorspaceCBS
  ) %>%
  dplyr::select(f1, f2, f3)

H_supply_baseline <- t(as.matrix(H_supply_df))
H_supply_baseline[is.na(H_supply_baseline) | H_supply_baseline <= 0] <- 1e-6

# 6. Build Distance/Friction Matrix (d_rc)
message("Building sanitized Distance Matrix...")
dist_matrix_df <- df_gravity %>%
  mutate(homeloc = as.character(homeloc), workloc = as.character(workloc)) %>%
  dplyr::select(homeloc, workloc, lvldistdecay) %>%
  distinct() %>%
  filter(homeloc %in% homelocs, workloc %in% worklocs)

dist_matrix <- expand.grid(homeloc = homelocs, workloc = worklocs) %>%
  mutate(homeloc = as.character(homeloc), workloc = as.character(workloc)) %>%
  left_join(dist_matrix_df, by = c("homeloc", "workloc")) %>%
  mutate(lvldistdecay = if_else(is.na(lvldistdecay), 1e6, lvldistdecay)) %>%
  pivot_wider(names_from = workloc, values_from = lvldistdecay) %>%
  arrange(match(homeloc, homelocs)) %>%
  dplyr::select(all_of(homelocs)) %>%
  as.matrix()

# 7. Run Baseline Equilibrium
message("Running Baseline Equilibrium with updated parameters...")
baseline_results <- solve_ge_equilibrium(
  fundamentals = final_fundamentals_df,
  dist_matrix = dist_matrix,
  H_supply = H_supply_baseline,
  params = params,
  max_iter = 250,
  tol = 1e-6,
  damping = 0.5
)

# 7. Load 2019 CBS Shapefile and prepare mapping data
message("Loading CBS 2019 shapefile using cbsodataR...")
library(cbsodataR)
nl_munp_2019 <- cbs_get_sf(region = "gemeente", year = 2019)
nl_munp_2019$Location <- nl_munp_2019$statcode

# Get baseline population shares
pop_base_1 <- rowSums(baseline_results$flows[1,,]) * params$N_i[[1]]
pop_base_2 <- rowSums(baseline_results$flows[2,,]) * params$N_i[[2]]
pop_base_3 <- rowSums(baseline_results$flows[3,,]) * params$N_i[[3]]
total_pop_base <- pop_base_1 + pop_base_2 + pop_base_3
share_base_1 <- pop_base_1 / total_pop_base
share_base_2 <- pop_base_2 / total_pop_base
share_base_3 <- pop_base_3 / total_pop_base

# Define a unified academic theme for all plots
academic_theme <- theme_void() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(size = 8, face = "italic"),
    legend.text = element_text(size = 7.5),
    legend.key.size = unit(0.3, "cm"),
    legend.spacing.x = unit(0.1, "cm"),
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5)
  )

# Define Rotterdam location index
shock_loc_name <- "GM0599"
shock_loc_idx <- which(homelocs == shock_loc_name)
if (length(shock_loc_idx) == 0) {
  shock_loc_idx <- which(as.numeric(gsub("[^0-9]", "", homelocs)) == 599)
}

# Helper function to create dynamic bins for mapping
create_dynamic_bins <- function(values, shock_loc_idx, is_pct = TRUE, is_pp = FALSE) {
  rotterdam_val <- values[shock_loc_idx]
  other_vals <- values[-shock_loc_idx]
  is_positive_outlier <- (rotterdam_val > max(other_vals))
  q <- quantile(other_vals, probs = c(0, 0.25, 0.50, 0.75, 1.0))
  q <- unique(q)
  if (length(q) < 5) {
    breaks <- seq(min(other_vals), max(other_vals), length.out = 5)
  } else {
    breaks <- q
  }
  suffix <- ifelse(is_pp, " pp", ifelse(is_pct, "%", ""))
  if (is_positive_outlier) {
    all_breaks <- c(breaks[1] - 1e-6, breaks[2], breaks[3], breaks[4], breaks[5], rotterdam_val + 1e-6)
    labels <- c(
      sprintf("[%.4f, %.4f]%s", all_breaks[1]+1e-6, all_breaks[2], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[2], all_breaks[3], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[3], all_breaks[4], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[4], all_breaks[5], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[5], all_breaks[6], suffix)
    )
    colors <- c("#b2182b", "#d6604d", "#f4a582", "#fddbc7", "#2166ac")
  } else {
    all_breaks <- c(rotterdam_val - 1e-6, breaks[1], breaks[2], breaks[3], breaks[4], breaks[5] + 1e-6)
    labels <- c(
      sprintf("[%.4f, %.4f]%s", all_breaks[1]+1e-6, all_breaks[2], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[2], all_breaks[3], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[3], all_breaks[4], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[4], all_breaks[5], suffix),
      sprintf("(%.4f, %.4f]%s", all_breaks[5], all_breaks[6], suffix)
    )
    colors <- c("#b2182b", "#d1e5f0", "#92c5de", "#4393c3", "#2166ac")
  }
  bin_factor <- cut(values, breaks = all_breaks, labels = labels, include.lowest = TRUE)
  names(colors) <- labels
  return(list(bins = bin_factor, colors = colors))
}

# General function to run a housing supply reallocation shock and save maps
run_and_plot_counterfactual <- function(shock_cat, prefix) {
  message(sprintf("\n========================================================"))
  message(sprintf("RUNNING COUNTERFACTUAL FOR HOUSING CATEGORY %d (%s)", 
                  shock_cat, ifelse(shock_cat == 1, "Small, no garden", "Large")))
  message(sprintf("========================================================"))
  
  H_supply_cf <- H_supply_baseline
  total_floorspace <- sum(H_supply_baseline[, shock_loc_idx])
  share_shocked <- H_supply_baseline[shock_cat, shock_loc_idx] / total_floorspace
  
  # Reallocate +10 percentage points of total floorspace to the shocked category, conserving total floorspace
  H_supply_cf[shock_cat, shock_loc_idx] <- H_supply_baseline[shock_cat, shock_loc_idx] * (1 + 0.1 / share_shocked)
  
  # Contraction in the remaining two categories (prorated by baseline shares)
  other_cats <- setdiff(1:3, shock_cat)
  share_others <- sum(H_supply_baseline[other_cats, shock_loc_idx]) / total_floorspace
  for (oc in other_cats) {
    H_supply_cf[oc, shock_loc_idx] <- H_supply_baseline[oc, shock_loc_idx] * (1 - 0.1 / share_others)
  }
  
  cat(sprintf("Baseline Shares:   Cat 1 = %.2f%%, Cat 2 = %.2f%%, Cat 3 = %.2f%%\n",
              H_supply_baseline[1, shock_loc_idx]/total_floorspace*100,
              H_supply_baseline[2, shock_loc_idx]/total_floorspace*100,
              H_supply_baseline[3, shock_loc_idx]/total_floorspace*100))
  cat(sprintf("CF Shares:         Cat 1 = %.2f%%, Cat 2 = %.2f%%, Cat 3 = %.2f%%\n",
              H_supply_cf[1, shock_loc_idx]/total_floorspace*100,
              H_supply_cf[2, shock_loc_idx]/total_floorspace*100,
              H_supply_cf[3, shock_loc_idx]/total_floorspace*100))
  
  # Solve GE equilibrium for this counterfactual
  cf_results <- solve_ge_equilibrium(
    fundamentals = final_fundamentals_df,
    dist_matrix = dist_matrix,
    H_supply = H_supply_cf,
    params = params,
    max_iter = 250,
    tol = 1e-6,
    damping = 0.5
  )
  
  # House price changes (%)
  p_chg1 <- (cf_results$prices[1, ] / baseline_results$prices[1, ] - 1) * 100
  p_chg2 <- (cf_results$prices[2, ] / baseline_results$prices[2, ] - 1) * 100
  p_chg3 <- (cf_results$prices[3, ] / baseline_results$prices[3, ] - 1) * 100
  
  # Household populations and shares
  pop_cf_1 <- rowSums(cf_results$flows[1,,]) * params$N_i[[1]]
  pop_cf_2 <- rowSums(cf_results$flows[2,,]) * params$N_i[[2]]
  pop_cf_3 <- rowSums(cf_results$flows[3,,]) * params$N_i[[3]]
  total_pop_cf <- pop_cf_1 + pop_cf_2 + pop_cf_3
  share_cf_1 <- pop_cf_1 / total_pop_cf
  share_cf_2 <- pop_cf_2 / total_pop_cf
  share_cf_3 <- pop_cf_3 / total_pop_cf
  
  s_chg1 <- (share_cf_1 - share_base_1) * 100
  s_chg2 <- (share_cf_2 - share_base_2) * 100
  s_chg3 <- (share_cf_3 - share_base_3) * 100
  
  results_summary <- data.frame(
    Location = homelocs,
    Price_Change_Cat1_Pct = p_chg1,
    Price_Change_Cat2_Pct = p_chg2,
    Price_Change_Cat3_Pct = p_chg3,
    HH_Share_Change_Type1_PctPt = s_chg1,
    HH_Share_Change_Type2_PctPt = s_chg2,
    HH_Share_Change_Type3_PctPt = s_chg3
  )
  
  # Output Rotterdam results to console to check
  rdam_res <- results_summary[shock_loc_idx, ]
  cat(sprintf("Results in Rotterdam for Shock Cat %d (GM0599):\n", shock_cat))
  cat(sprintf("  Price Change Cat 1 (Small, No Garden):   %6.2f%%\n", rdam_res$Price_Change_Cat1_Pct))
  cat(sprintf("  Price Change Cat 2 (Small, Garden):      %6.2f%%\n", rdam_res$Price_Change_Cat2_Pct))
  cat(sprintf("  Price Change Cat 3 (Large):              %6.2f%%\n", rdam_res$Price_Change_Cat3_Pct))
  cat(sprintf("  HH Share Change Type 1 (<65, No Kids):   %6.2f pp\n", rdam_res$HH_Share_Change_Type1_PctPt))
  cat(sprintf("  HH Share Change Type 2 (<65, Kids):      %6.2f pp\n", rdam_res$HH_Share_Change_Type2_PctPt))
  cat(sprintf("  HH Share Change Type 3 (>=65):           %6.2f pp\n", rdam_res$HH_Share_Change_Type3_PctPt))
  
  # Save results summary to CSV
  readr::write_csv(results_summary, sprintf("results/%s_results.csv", prefix))
  
  # Join results with shapefile
  plot_sf <- nl_munp_2019 %>%
    inner_join(results_summary, by = "Location")
  
  # Define custom bins & colors dynamically to show spatial heterogeneity
  shock_loc_idx_sf <- which(plot_sf$Location == shock_loc_name)
  if (length(shock_loc_idx_sf) == 0) {
    shock_loc_idx_sf <- which(as.numeric(gsub("[^0-9]", "", plot_sf$Location)) == 599)
  }
  
  b_cat1 <- create_dynamic_bins(plot_sf$Price_Change_Cat1_Pct, shock_loc_idx_sf, is_pct = TRUE, is_pp = FALSE)
  plot_sf$Cat1_Bin <- b_cat1$bins
  cat1_colors <- b_cat1$colors
  
  b_cat2 <- create_dynamic_bins(plot_sf$Price_Change_Cat2_Pct, shock_loc_idx_sf, is_pct = TRUE, is_pp = FALSE)
  plot_sf$Cat2_Bin <- b_cat2$bins
  cat2_colors <- b_cat2$colors
  
  b_cat3 <- create_dynamic_bins(plot_sf$Price_Change_Cat3_Pct, shock_loc_idx_sf, is_pct = TRUE, is_pp = FALSE)
  plot_sf$Cat3_Bin <- b_cat3$bins
  cat3_colors <- b_cat3$colors
  
  b_hh1 <- create_dynamic_bins(plot_sf$HH_Share_Change_Type1_PctPt, shock_loc_idx_sf, is_pct = FALSE, is_pp = TRUE)
  plot_sf$HH1_Bin <- b_hh1$bins
  hh1_colors <- b_hh1$colors
  
  b_hh2 <- create_dynamic_bins(plot_sf$HH_Share_Change_Type2_PctPt, shock_loc_idx_sf, is_pct = FALSE, is_pp = TRUE)
  plot_sf$HH2_Bin <- b_hh2$bins
  hh2_colors <- b_hh2$colors
  
  b_hh3 <- create_dynamic_bins(plot_sf$HH_Share_Change_Type3_PctPt, shock_loc_idx_sf, is_pct = FALSE, is_pp = TRUE)
  plot_sf$HH3_Bin <- b_hh3$bins
  hh3_colors <- b_hh3$colors
  
  # Create Individual Plots
  p1 <- ggplot(plot_sf) +
    geom_sf(aes(fill = Cat1_Bin), color = NA) +
    scale_fill_manual(values = cat1_colors, guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 1)) +
    labs(title = NULL, fill = "Price Change") +
    academic_theme
  
  p2 <- ggplot(plot_sf) +
    geom_sf(aes(fill = Cat2_Bin), color = NA) +
    scale_fill_manual(values = cat2_colors, guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 1)) +
    labs(title = NULL, fill = "Price Change") +
    academic_theme
  
  p3 <- ggplot(plot_sf) +
    geom_sf(aes(fill = Cat3_Bin), color = NA) +
    scale_fill_manual(values = cat3_colors, guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 1)) +
    labs(title = NULL, fill = "Price Change") +
    academic_theme
  
  h1 <- ggplot(plot_sf) +
    geom_sf(aes(fill = HH1_Bin), color = NA) +
    scale_fill_manual(values = hh1_colors, guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 1)) +
    labs(title = NULL, fill = "Share Change") +
    academic_theme
  
  h2 <- ggplot(plot_sf) +
    geom_sf(aes(fill = HH2_Bin), color = NA) +
    scale_fill_manual(values = hh2_colors, guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 1)) +
    labs(title = NULL, fill = "Share Change") +
    academic_theme
  
  h3 <- ggplot(plot_sf) +
    geom_sf(aes(fill = HH3_Bin), color = NA) +
    scale_fill_manual(values = hh3_colors, guide = guide_legend(title.position = "top", title.hjust = 0.5, nrow = 1)) +
    labs(title = NULL, fill = "Share Change") +
    academic_theme
  
  # Combine with patchwork
  p_combined <- (p1 | p2 | p3) / (h1 | h2 | h3)
  
  # Save combined plots
  ggsave(sprintf("Graphs/%s_combined.pdf", prefix), p_combined, width = 14, height = 8)
  ggsave(sprintf("Graphs/%s_combined.png", prefix), p_combined, width = 14, height = 8, dpi = 300)
  
  # Save separate figures for each panel in local Graphs/
  ggsave(sprintf("Graphs/%sprice1.png", prefix), p1, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("Graphs/%sprice1.pdf", prefix), p1, width = 6, height = 5)
  ggsave(sprintf("Graphs/%sprice2.png", prefix), p2, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("Graphs/%sprice2.pdf", prefix), p2, width = 6, height = 5)
  ggsave(sprintf("Graphs/%sprice3.png", prefix), p3, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("Graphs/%sprice3.pdf", prefix), p3, width = 6, height = 5)
  
  ggsave(sprintf("Graphs/%shh1.png", prefix), h1, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("Graphs/%shh1.pdf", prefix), h1, width = 6, height = 5)
  ggsave(sprintf("Graphs/%shh2.png", prefix), h2, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("Graphs/%shh2.pdf", prefix), h2, width = 6, height = 5)
  ggsave(sprintf("Graphs/%shh3.png", prefix), h3, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("Graphs/%shh3.pdf", prefix), h3, width = 6, height = 5)
  
  # Save separate figures in results/figures/
  dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
  ggsave(sprintf("results/figures/%sprice1.png", prefix), p1, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("results/figures/%sprice2.png", prefix), p2, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("results/figures/%sprice3.png", prefix), p3, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("results/figures/%shh1.png", prefix), h1, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("results/figures/%shh2.png", prefix), h2, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("results/figures/%shh3.png", prefix), h3, width = 6, height = 5, dpi = 300)
  
  # Save separate figures in SM_PhDThesis/figures/
  dir.create("SM_PhDThesis/figures", recursive = TRUE, showWarnings = FALSE)
  ggsave(sprintf("SM_PhDThesis/figures/%sprice1.png", prefix), p1, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("SM_PhDThesis/figures/%sprice2.png", prefix), p2, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("SM_PhDThesis/figures/%sprice3.png", prefix), p3, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("SM_PhDThesis/figures/%shh1.png", prefix), h1, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("SM_PhDThesis/figures/%shh2.png", prefix), h2, width = 6, height = 5, dpi = 300)
  ggsave(sprintf("SM_PhDThesis/figures/%shh3.png", prefix), h3, width = 6, height = 5, dpi = 300)
  
  # Also copy PDF files to SM_PhDThesis/figures/ for LaTeX compilation flexibility
  file.copy(sprintf("Graphs/%sprice1.pdf", prefix), sprintf("SM_PhDThesis/figures/%sprice1.pdf", prefix), overwrite = TRUE)
  file.copy(sprintf("Graphs/%sprice2.pdf", prefix), sprintf("SM_PhDThesis/figures/%sprice2.pdf", prefix), overwrite = TRUE)
  file.copy(sprintf("Graphs/%sprice3.pdf", prefix), sprintf("SM_PhDThesis/figures/%sprice3.pdf", prefix), overwrite = TRUE)
  file.copy(sprintf("Graphs/%shh1.pdf", prefix), sprintf("SM_PhDThesis/figures/%shh1.pdf", prefix), overwrite = TRUE)
  file.copy(sprintf("Graphs/%shh2.pdf", prefix), sprintf("SM_PhDThesis/figures/%shh2.pdf", prefix), overwrite = TRUE)
  file.copy(sprintf("Graphs/%shh3.pdf", prefix), sprintf("SM_PhDThesis/figures/%shh3.pdf", prefix), overwrite = TRUE)
}

# Run both counterfactual simulations
run_and_plot_counterfactual(shock_cat = 1, prefix = "ShockRdamhtype1")
run_and_plot_counterfactual(shock_cat = 3, prefix = "ShockRdamhtype3")

message("\nAll simulations and figures completed successfully.")
