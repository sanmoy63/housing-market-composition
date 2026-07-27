library(dplyr)
library(tidyr)
library(haven)
library(fixest)
library(ggplot2)

cat("Running Gravity Equation by Household Type...\n")

df <- readr::read_csv("baselineOD_thin.csv", show_col_types = FALSE)

# Filter valid distance and flows
df_long <- df %>%
  dplyr::select(homeloc, workloc, distanceGIS, flow_hh1, flow_hh2) %>%
  mutate(
    raw_dist = as.numeric(distanceGIS),
    distance_final = pmax(raw_dist, 1.0, na.rm = TRUE),
    ldistance = log(distance_final)
  ) %>%
  pivot_longer(
    cols = c(flow_hh1, flow_hh2),
    names_to = "hhtype",
    values_to = "flow"
  ) %>%
  filter(!is.na(flow))

cat("Data prepared. Number of observations:", nrow(df_long), "\n")

# Model 1: Interacted Distance Decay (Stata lines 30-31)
# ppmlhdfe flowCBS i.children#c.ldistanceGIS, absorb(i.workid i.homeid#i.children)
cat("Estimating Model 1: Interaction of distance decay with household type...\n")
gravity_model_interact <- fepois(flow ~ ldistance:hhtype | workloc + homeloc^hhtype, data = df_long)
print(coef(gravity_model_interact))

# Model 2: Common Distance Decay but Type-Specific Origin FEs (Stata line 80)
# ppmlhdfe flowCBS c.ldistanceGIS, absorb(i.workid i.homeid#i.children, savefe)
cat("\nEstimating Model 2: Common distance decay (for FE extraction)...\n")
gravity_model_common <- fepois(flow ~ ldistance | workloc + homeloc^hhtype, data = df_long)
print(coef(gravity_model_common))

# Extract fixed effects from Model 2 (exactly as Stata does for calibration)
cat("\nExtracting Fixed Effects from Model 2...\n")
fes <- fixef(gravity_model_common)

# The fixed effects for homeloc^hhtype are named like "GM0014_flow_hh1"
home_fe <- fes$`homeloc^hhtype`

# Convert to a data frame
home_fe_df <- data.frame(
  name = names(home_fe),
  fe = as.numeric(home_fe)
) %>%
  extract(name, into = c("homeloc", "hhtype"), regex = "^(.*)_(flow_hh[12])$") %>%
  pivot_wider(names_from = hhtype, values_from = fe) %>%
  rename(homefe1 = flow_hh1, homefe2 = flow_hh2)

cat("Summary of estimated Origin FEs:\n")
print(summary(home_fe_df))

# Plot homefe1 vs homefe2 (Figure B.1 equivalent)
p <- ggplot(home_fe_df, aes(x = homefe1, y = homefe2)) +
  geom_point(alpha = 0.6, color = "#2c3e50") +
  labs(
    title = "Origin Fixed Effects by Household Type (Figure B.1 Equivalent)",
    x = "Origin FE: Singles/Couples <65 (homefe1)",
    y = "Origin FE: Families <65 (homefe2)",
    caption = "Estimated via PPML: flow ~ ldistance | workloc + homeloc^hhtype"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )

ggsave("results/figure_b1_home_fe.png", plot = p, width = 8, height = 6, dpi = 300)
cat("Saved scatter plot to results/figure_b1_home_fe.png\n")

# Compute correlation
cor_val <- cor(home_fe_df$homefe1, home_fe_df$homefe2, use = "complete.obs")
cat("Correlation between homefe1 and homefe2:", cor_val, "\n")

# Model 3: Type-Specific Origin AND Destination FEs (Stata line 63)
# ppmlhdfe flowCBS c.ldistanceGIS, absorb(i.workid#i.children i.homeid#i.children, savefe)
cat("\nEstimating Model 3: Type-specific Origin and Destination FEs...\n")
gravity_model_both <- fepois(flow ~ ldistance | workloc^hhtype + homeloc^hhtype, data = df_long)

cat("Extracting Fixed Effects from Model 3...\n")
fes_both <- fixef(gravity_model_both)

# Extract Origin FEs
home_fe_both <- fes_both$`homeloc^hhtype`
home_both_df <- data.frame(
  name = names(home_fe_both),
  fe = as.numeric(home_fe_both)
) %>%
  extract(name, into = c("homeloc", "hhtype"), regex = "^(.*)_(flow_hh[12])$") %>%
  pivot_wider(names_from = hhtype, values_from = fe) %>%
  rename(homefe1 = flow_hh1, homefe2 = flow_hh2)

# Extract Destination FEs
work_fe_both <- fes_both$`workloc^hhtype`
work_both_df <- data.frame(
  name = names(work_fe_both),
  fe = as.numeric(work_fe_both)
) %>%
  extract(name, into = c("workloc", "hhtype"), regex = "^(.*)_(flow_hh[12])$") %>%
  pivot_wider(names_from = hhtype, values_from = fe) %>%
  rename(workfe1 = flow_hh1, workfe2 = flow_hh2)

# ---- Normalization Step for Plotting ----
# Software packages distribute the global intercept differently across fixed effects.
# To match Stata's aesthetic scale (centered around 0), we mean-center the FEs.
# This does not change the correlation or the slope.
home_both_df <- home_both_df %>%
  mutate(
    homefe1 = homefe1 - mean(homefe1, na.rm = TRUE),
    homefe2 = homefe2 - mean(homefe2, na.rm = TRUE)
  )

work_both_df <- work_both_df %>%
  mutate(
    workfe1 = workfe1 - mean(workfe1, na.rm = TRUE),
    workfe2 = workfe2 - mean(workfe2, na.rm = TRUE)
  )
# -----------------------------------------

# Load patchwork for combined plotting
if (!requireNamespace("patchwork", quietly = TRUE)) install.packages("patchwork")
library(patchwork)

# Plot Origin FE
p_origin <- ggplot(home_both_df, aes(x = homefe2, y = homefe1)) +
  geom_point(alpha = 0.6, color = "#2c3e50") +
  geom_smooth(method = "lm", color = "blue", se = FALSE) +
  labs(
    #title = "Origin FE",
    x = "Origin FE children (homefe2)",
    y = "Origin FE no children (homefe1)"
  ) +
  theme_minimal()

# Plot Destination FE
p_dest <- ggplot(work_both_df, aes(x = workfe2, y = workfe1)) +
  geom_point(alpha = 0.6, color = "#2c3e50") +
  geom_smooth(method = "lm", color = "blue", se = FALSE) +
  labs(
    #title = "Destination FE",
    x = "Destination FE children (workfe2)",
    y = "Destination FE no children (workfe1)"
  ) +
  theme_minimal()

# Combine plots
p_combined <- p_origin + p_dest + plot_annotation(
  #title = "Fixed Effects by Children Status",
  caption = "Estimated via PPML: flow ~ ldistance | workloc^hhtype + homeloc^hhtype"
)

# Create directory if it doesn't exist
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)

ggsave("results/figures/FEbychildrenstatus.png", plot = p_combined, width = 12, height = 6, dpi = 300)
cat("Saved combined scatter plot to results/figures/FEbychildrenstatus.png\n")
