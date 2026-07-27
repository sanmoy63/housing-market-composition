source("R_Code/test_beta.R")

# Convert the named numeric vector 'fes' into a data frame
df_gamma <- data.frame(
  name = names(fes),
  gamma = as.numeric(fes)
) %>%
  separate(name, into = c("hhtype", "house_catg"), sep = "_") %>%
  mutate(
    hhtype = as.numeric(hhtype),
    house_catg = as.numeric(house_catg),
    e_gamma = exp(gamma)
  ) %>%
  group_by(hhtype) %>%
  mutate(
    sum_e_gamma = sum(e_gamma),
    b_ij = e_gamma / sum_e_gamma
  ) %>%
  ungroup()

# Create Table 3 as a cross-tab (matrix)
table3 <- df_gamma %>%
  select(hhtype, house_catg, b_ij) %>%
  pivot_wider(names_from = house_catg, values_from = b_ij, names_prefix = "house_")

print("Table 3: Housing Parameters (b_ij) from expenditure regression:")
print(table3)
