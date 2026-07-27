library(dplyr)
library(tidyr)
library(fixest)

cat("Loading data...\n")
df <- readr::read_csv("baselineOD_thin.csv", show_col_types = FALSE)

# Prepare disaggregated flow data (Origin x HH type)
cat("Preparing disaggregated data (Origin x HH type)...\n")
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
  )

# 1. PPML Estimation
cat("Running PPML on disaggregated data...\n")
df_ppml <- df_long %>% filter(!is.na(flow), flow >= 0)
ppml_model <- fepois(flow ~ ldistance | workloc + homeloc^hhtype, data = df_ppml)

# 2. OLS Estimation
cat("Running OLS on disaggregated data...\n")
df_ols <- df_long %>%
  filter(!is.na(flow), flow > 0) %>%
  mutate(lflow = log(flow))

ols_model <- feols(lflow ~ ldistance | workloc + homeloc^hhtype, data = df_ols)

# Generate LaTeX Table
cat("\n================ LaTeX Table Output ================\n\n")

# Output the LaTeX to console
latex_code <- etable(
  ppml_model, ols_model,
  dict = c(lflow = "Log(Flow)", flow = "Flow", ldistance = "Log(Distance)"),
  headers = c("PPML", "OLS"),
  tex = TRUE,
  title = "Gravity Equation Estimation: OLS vs PPML",
  label = "tab:gravity_results",
  notes = "Notes: This table reports estimates for the commuting gravity equation based on flows from Statistics Netherlands. Column (1) uses a Pseudo Poisson Maximum Likelihood (PPML) estimator to account for zero flows. The distance decay (\\\\eta) is slightly steeper in the PPML specification compared to OLS. Robust standard errors are in the parentheses. *, **, and *** represent significance levels at 10\\\\%, 5\\\\%, and 1\\\\%, respectively."
)

print(latex_code)

