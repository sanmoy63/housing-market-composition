# --- replicate_figure3_3.R ---
# Replicates Figure 3.3: Demographic Aging Counterfactual (Seniors to 25%)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(sf)
  library(ggplot2)
  library(stringr)
})

cat("1. Loading Base SGE Framework and Fundamentals...\n")
source("R_Code/sge_step1.R", local = TRUE)
source("R_Code/sge_step2.R", local = TRUE)
source("R_Code/sge_step3.R", local = TRUE)
source("R_Code/sge_step4.R", local = TRUE)

# Prepare Clean Inputs (mirroring sge_step5.R / replicate_table3_4.R setup)
final_fundamentals_df <- final_fundamentals_df %>%
  rename(any_of(c(A_hh1 = "A_hh1", A_hh2 = "A_hh2", A_hh3 = "A_hh3"))) %>%
  filter(!is.na(workloc)) %>%
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(is.na(.), median(., na.rm = TRUE), .))) %>%
  mutate(across(c(w_c, B_c, a_c, A_hh1, A_hh2, A_hh3), ~if_else(. <= 0, 1e-6, .)))

homelocs <- sort(unique(final_fundamentals_df$workloc))
worklocs <- homelocs
L <- length(homelocs)

final_fundamentals_df <- final_fundamentals_df %>%
  filter(workloc %in% homelocs) %>%
  arrange(match(workloc, homelocs))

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
  dplyr::select(-homeloc) %>%
  as.matrix()

df <- read.csv('baselineOD_thin.csv'); H_supply_df <- df %>%
  mutate(homeloc = as.character(homeloc)) %>%
  filter(homeloc %in% homelocs) %>%
  dplyr::select(homeloc, floorspace1, floorspace2, floorspace3, floorspaceCBS) %>%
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

# Explicit Method 1 beta_ij (as requested in prior conversation)
beta_ij_m1 <- matrix(c(
  0.110, 0.545, 0.345,   
  0.024, 0.463, 0.513,   
  0.189, 0.350, 0.461    
), nrow = 3, ncol = 3, byrow = TRUE)

cat("2. Running Baseline General Equilibrium...\n")
params_base <- list(
  epsilon = epsilon, gamma = gamma, alpha = alpha, rho = rho,
  N_i = list(N_subgroups$hh1, N_subgroups$hh2, N_subgroups$hh3),
  beta_ij = beta_ij_m1
)

base_res <- solve_ge_equilibrium(
  fundamentals = final_fundamentals_df,
  dist_matrix = dist_matrix,
  H_supply = H_supply_baseline,
  params = params_base,
  max_iter = 250, tol = 1e-6, damping = 0.5
)

# Extract Baseline Populations by Municipality
N_total <- sum(unlist(params_base$N_i))
base_pop_r <- rowSums(base_res$flows[1, , ]) * params_base$N_i[[1]] + rowSums(base_res$flows[2, , ]) * params_base$N_i[[2]] + rowSums(base_res$flows[3, , ]) * params_base$N_i[[3]]
base_prob_r <- base_pop_r / N_total

cat("3. Running Counterfactual General Equilibrium (Aging)...\n")
# Demographic Shift: Seniors (hh3) to 35% of total
N3_cf <- 0.35 * N_total
remaining_pop <- N_total - N3_cf

# Distribute remaining 65% proportionally between hh1 and hh2
prop_hh1 <- params_base$N_i[[1]] / (params_base$N_i[[1]] + params_base$N_i[[2]])
N1_cf <- remaining_pop * prop_hh1
N2_cf <- remaining_pop * (1 - prop_hh1)

params_cf <- params_base
params_cf$N_i <- list(N1_cf, N2_cf, N3_cf)

cf_res <- solve_ge_equilibrium(
  fundamentals = final_fundamentals_df,
  dist_matrix = dist_matrix,
  H_supply = H_supply_baseline,
  params = params_cf,
  max_iter = 250, tol = 1e-6, damping = 0.5
)

cf_pop_r <- rowSums(cf_res$flows[1, , ]) * params_cf$N_i[[1]] + rowSums(cf_res$flows[2, , ]) * params_cf$N_i[[2]] + rowSums(cf_res$flows[3, , ]) * params_cf$N_i[[3]]
cf_prob_r <- cf_pop_r / N_total

cat("4. Calculating Spatial Changes in Local Household Shares (Percentage Points)...\n")
# Calculate group-specific local populations
base_pop1_r <- rowSums(base_res$flows[1, , ]) * params_base$N_i[[1]]
base_pop2_r <- rowSums(base_res$flows[2, , ]) * params_base$N_i[[2]]
base_pop3_r <- rowSums(base_res$flows[3, , ]) * params_base$N_i[[3]]
base_pop_r <- base_pop1_r + base_pop2_r + base_pop3_r

base_share1 <- base_pop1_r / base_pop_r
base_share2 <- base_pop2_r / base_pop_r
base_share3 <- base_pop3_r / base_pop_r

cf_pop1_r <- rowSums(cf_res$flows[1, , ]) * params_cf$N_i[[1]]
cf_pop2_r <- rowSums(cf_res$flows[2, , ]) * params_cf$N_i[[2]]
cf_pop3_r <- rowSums(cf_res$flows[3, , ]) * params_cf$N_i[[3]]
cf_pop_r <- cf_pop1_r + cf_pop2_r + cf_pop3_r

cf_share1 <- cf_pop1_r / cf_pop_r
cf_share2 <- cf_pop2_r / cf_pop_r
cf_share3 <- cf_pop3_r / cf_pop_r

# Delta local population shares in Percentage Points (pp)
delta_pp_1 <- (cf_share1 - base_share1) * 100
delta_pp_2 <- (cf_share2 - base_share2) * 100
delta_pp_3 <- (cf_share3 - base_share3) * 100

results_df <- data.frame(
  homeloc = homelocs,
  delta_pp_1 = delta_pp_1,
  delta_pp_2 = delta_pp_2,
  delta_pp_3 = delta_pp_3
)

# 5. Mapping
cat("5. Generating Maps...\n")
cat("Retrieving 2019 gemeente shapefile from CBS...\n")
nl_shp <- cbsodataR::cbs_get_sf("gemeente", 2019)

map_data <- nl_shp %>% inner_join(results_df, by = c("statcode" = "homeloc"))

# Diverging color palette mapped to quantiles
div_colors <- c("#2166AC", "#4393C3", "#92C5DE", "#FDDBC7", "#F4A582", "#D6604D", "#B2182B")

create_map <- function(data, col_name, map_title, filename) {
  # Create 7 quantile-based breaks so colors are evenly distributed for each group
  breaks_vec <- unique(quantile(data[[col_name]], probs = seq(0, 1, length.out = 8), na.rm = TRUE))
  
  data$cat <- cut(data[[col_name]], breaks = breaks_vec, include.lowest = TRUE, dig.lab = 2)
  
  p <- ggplot(data) +
    geom_sf(aes(fill = cat), color = "white", size = 0.1) +
    scale_fill_manual(values = colorRampPalette(div_colors)(length(levels(data$cat))), drop = FALSE) +
    labs(title = map_title, fill = "Delta pp") +
    theme_void() +
    theme(
      legend.position = "right",
      plot.title = element_text(hjust = 0.5, face = "bold", size=14)
    )
    
  ggsave(filename, p, width = 8, height = 8, dpi = 300)
}

dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)

create_map(map_data, "delta_pp_1", "(a) Change in HH < 65, no children", "results/figures/Figure3_3_a.png")
create_map(map_data, "delta_pp_2", "(b) Change in HH < 65, with children", "results/figures/Figure3_3_b.png")
create_map(map_data, "delta_pp_3", "(c) Change in HH > 65 (Seniors)", "results/figures/Figure3_3_c.png")

write.csv(results_df, "results/tables/Figure3_3_Data_byGroup.csv", row.names = FALSE)

cat("Successfully generated and saved 3 separate maps!\n")
