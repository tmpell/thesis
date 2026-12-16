#-----------------------------------------------------------------------------------
# 2025 O'Neill Undergraduate Honors Program Thesis Code
#-----------------------------------------------------------------------------------

# Install and load necessary packages
#____________________________________________________________________________________
install.packages("fixest")

library(sf)      
library(readxl)  
library(dplyr)   
library(fixest)
library(tidyr)
library(spdep)
library(ggplot2)

#____________________________________________________________________________________

# Set working directory to Desktop folder
setwd("~/Desktop/Thesis Code Sources")
#____________________________________________________________________________________

#                     READING AND ORGANIZING DATA
#____________________________________________________________________________________

# Read each yearly sheet from EHD-DVC-Statewide.xlsx
ehd_dvc_2021 <- read_excel("EHD-DVC-Statewide.xlsx", sheet = "2021 EHD-DVC", skip = 1)
ehd_dvc_2022 <- read_excel("EHD-DVC-Statewide.xlsx", sheet = "2022 EHD-DVC")
ehd_dvc_2023 <- read_excel("EHD-DVC-Statewide.xlsx", sheet = "2023 EHD-DVC")
ehd_dvc_2024 <- read_excel("EHD-DVC-Statewide.xlsx", sheet = "2024 EHD-DVC")
ehd_dvc_2025 <- read_excel("EHD-DVC-Statewide.xlsx", sheet = "2025 EHD-DVC")

#Combining all five years into a single stacked data frame
ehd_dvc_all <- bind_rows(
  ehd_dvc_2021,
  ehd_dvc_2022,
  ehd_dvc_2023,
  ehd_dvc_2024,
  ehd_dvc_2025)

# Reading the 4-mile grid and Indiana border shapefile
grid_sf   <- st_read("State_grid_4mile")
border_sf <- st_read("Indiana_State_Boundary_2020")


# Assigning grid_id (1 to 3150) and ensuring both spatial layers share the exact same Coordinate Reference System (CRS)
grid_sf$grid_id <- seq_len(nrow(grid_sf))
if (st_crs(grid_sf) != st_crs(border_sf)) {
  border_sf <- st_transform(border_sf, st_crs(grid_sf))}

# Filtering grid_sf to keep only cells inside or intersecting the Indiana border
border_union <- st_union(border_sf)
keep_cells   <- st_intersects(grid_sf, border_union, sparse = FALSE)[, 1]
grid_indiana <- grid_sf[keep_cells, ]

# Ensuring grid_id is an integer in both datasets and merging grid ID to the EHD/DVC data
grid_indiana$grid_id <- as.integer(grid_indiana$grid_id)
ehd_dvc_all$grid_id  <- as.integer(ehd_dvc_all$grid_id)

grid_merged_all <- left_join(grid_indiana, ehd_dvc_all, by = "grid_id")


yearly_totals <- grid_merged_all %>%
  st_drop_geometry() %>%
  group_by(year) %>%
  summarise(
    EHD = sum(ehd_total, na.rm = TRUE),
    DVC = sum(dvc_total, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols      = c(EHD, DVC),
    names_to  = "Variable",
    values_to = "Total"
  ) %>%
  mutate(
    year = factor(year),
    Variable = recode(
      Variable,
      "EHD" = "Total EHD Cases",
      "DVC" = "Total Deer-Vehicle Collisions (DVCs)") )


p_yearly_totals <- ggplot(yearly_totals, aes(x = year, y = Total, fill = Variable)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  geom_text(
    aes(label = scales::comma(Total)),
    position = position_dodge(width = 0.75),
    vjust = -0.4,
    size = 3.2 ) +
  scale_fill_manual(
    values = c(
      "Total EHD Cases"                      = "#d7191c",
      "Total Deer-Vehicle Collisions (DVCs)" = "#2c7bb6" ),
    name = NULL ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = scales::comma) +
  theme_minimal() +
  labs(
    title = "Annual EHD Cases vs. Deer-Vehicle Collisions in Indiana (2021–2025)",
    x     = "Year",
    y     = "Statewide Total Count" ) +
  theme(
    legend.position  = "top",
    panel.grid.minor = element_blank())

ehd_maps_df <- grid_merged_all %>%
  mutate(
    year = factor(year, levels = 2021:2025),
    ehd_category = case_when(
      is.na(ehd_total) | ehd_total == 0 ~ "0 Cases",
      ehd_total >= 1 & ehd_total <= 4   ~ "1–4 Cases (Low)",
      ehd_total >= 5 & ehd_total <= 14  ~ "5–14 Cases (Moderate)",
      ehd_total >= 15                   ~ "15+ Cases (Severe)" ),
    ehd_category = factor(
      ehd_category,
      levels = c("0 Cases", "1–4 Cases (Low)", "5–14 Cases (Moderate)", "15+ Cases (Severe)")))

# ==============================================================================
#       Spatial Map of Annual EHD Reports Across Indiana (2021–2025)
# ==============================================================================
p_ehd_maps <- ggplot() +
  geom_sf(data = ehd_maps_df, aes(fill = ehd_category), color = NA) +
  geom_sf(data = border_sf, fill = "transparent", color = "black", linewidth = 0.4) +
  facet_wrap(~ year, nrow = 1) +
  scale_fill_manual(
    values = c(
      "0 Cases"               = "#f2f2f2",
      "1–4 Cases (Low)"       = "#fed976",
      "5–14 Cases (Moderate)" = "#fd8d3c",
      "15+ Cases (Severe)"    = "#bd0026" ),
    name = "Annual EHD Cases" ) +
  theme_void() +
  labs(
    title    = "Spatial Distribution of Reported EHD Cases Across Indiana (2021–2025)",
    subtitle = "4-Mile Statewide Grid Cells Stratified by Outbreak Severity Tier" ) +
  theme(
    plot.title      = element_text(face = "bold", size = 13, hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle   = element_text(size = 10, hjust = 0.5, color = "gray30", margin = margin(b = 10)),
    strip.text      = element_text(face = "bold", size = 11, margin = margin(b = 5)),
    legend.position = "bottom",
    legend.title    = element_text(face = "bold", size = 10),
    legend.text     = element_text(size = 9),
    plot.margin     = margin(10, 10, 10, 10))

dvc_maps_df <- grid_merged_all %>%
  mutate(
    year = factor(year, levels = 2021:2025),
    dvc_category = case_when(
      is.na(dvc_total) | dvc_total == 0  ~ "0 Collisions",
      dvc_total >= 1 & dvc_total <= 4    ~ "1–4 Collisions (Low)",
      dvc_total >= 5 & dvc_total <= 14   ~ "5–14 Collisions (Moderate)",
      dvc_total >= 15                    ~ "15+ Collisions (High)" ),
    dvc_category = factor(
      dvc_category,
      levels = c("0 Collisions", "1–4 Collisions (Low)", "5–14 Collisions (Moderate)", "15+ Collisions (High)") ) )

# ==============================================================================
#         Spatial Map of Annual DVCs Across Indiana (2021–2025)
# ==============================================================================
p_dvc_maps <- ggplot() +
  geom_sf(data = dvc_maps_df, aes(fill = dvc_category), color = NA) +
  geom_sf(data = border_sf, fill = "transparent", color = "black", linewidth = 0.4) +
  facet_wrap(~ year, nrow = 1) +
  scale_fill_manual(
    values = c(
      "0 Collisions"               = "#f2f2f2",
      "1–4 Collisions (Low)"       = "#bdd7e7",
      "5–14 Collisions (Moderate)" = "#3182bd",
      "15+ Collisions (High)"      = "#08306b"  ),
    name = "Annual DVCs" ) +
  theme_void() +
  labs(
    title    = "Spatial Distribution of Deer-Vehicle Collisions (DVCs) Across Indiana (2021–2025)",
    subtitle = "4-Mile Statewide Grid Cells Stratified by Annual Collision Tier" ) +
  theme(
    plot.title      = element_text(face = "bold", size = 13, hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle   = element_text(size = 10, hjust = 0.5, color = "gray30", margin = margin(b = 10)),
    strip.text      = element_text(face = "bold", size = 11, margin = margin(b = 5)),
    legend.position = "bottom",
    legend.title    = element_text(face = "bold", size = 10),
    legend.text     = element_text(size = 9),
    plot.margin     = margin(10, 10, 10, 10)  )


#-----------------------------------------------------------------------------
#                       GLOBAL & LOCAL BIVARIATE MORAN'S I
#-----------------------------------------------------------------------------

# 1. Summarize across 2021–2025 so each of the 2,405 grid cells appears once
grid_5yr <- grid_merged_all %>%
  group_by(grid_id) %>%
  summarise(
    ehd_sum = sum(ehd_total, na.rm = TRUE),
    dvc_sum = sum(dvc_total, na.rm = TRUE),
    .groups = "drop"  )

# 2. Define Queen contiguity neighbors and row-standardized spatial weights
nb <- poly2nb(grid_5yr, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

# 3. Global Bivariate Moran's I (999 Monte Carlo permutations)
set.seed(123)
biv_moran_5yr <- moran_bv(
  x     = grid_5yr$ehd_sum,
  y     = grid_5yr$dvc_sum,
  listw = lw,
  nsim  = 999)
print(biv_moran_5yr)

# 4. Local Bivariate Moran's I (Bivariate LISA)
local_bv_5yr <- localmoran_bv(
  x     = grid_5yr$ehd_sum,
  y     = grid_5yr$dvc_sum,
  listw = lw,
  nsim  = 999)

# 5. Classify significant spatial clusters (p < 0.05)
x_std     <- as.numeric(scale(grid_5yr$ehd_sum))
y_lag_std <- as.numeric(scale(lag.listw(lw, grid_5yr$dvc_sum, zero.policy = TRUE)))
p_vals    <- local_bv_5yr[, "Pr(folded) Sim"]

grid_5yr$cluster <- "Not Significant"
grid_5yr$cluster[x_std > 0 & y_lag_std > 0 & p_vals < 0.05] <- "High EHD - High DVC"
grid_5yr$cluster[x_std < 0 & y_lag_std < 0 & p_vals < 0.05] <- "Low EHD - Low DVC"
grid_5yr$cluster[x_std > 0 & y_lag_std < 0 & p_vals < 0.05] <- "High EHD - Low DVC"
grid_5yr$cluster[x_std < 0 & y_lag_std > 0 & p_vals < 0.05] <- "Low EHD - High DVC"

grid_5yr$cluster <- factor(
  grid_5yr$cluster,
  levels = c("High EHD - High DVC", "Low EHD - Low DVC",
             "High EHD - Low DVC", "Low EHD - High DVC", "Not Significant"))

# 6. Plot the 5-Year Bivariate LISA Cluster Map
p_lisa <- ggplot() +
  geom_sf(data = grid_5yr, aes(fill = cluster), color = NA) +
  geom_sf(data = border_sf, fill = "transparent", color = "black", linewidth = 0.7) +
  scale_fill_manual(
    values = c(
      "High EHD - High DVC" = "#d7191c",
      "Low EHD - Low DVC"   = "#2c7bb6",
      "High EHD - Low DVC"  = "#fdae61",
      "Low EHD - High DVC"  = "#abd9e9",
      "Not Significant"     = "#eeeeee" ),
    name = "Bivariate LISA (p < 0.05)" ) +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 6, angle = 45, hjust = 1)) +
  labs(
    title    = "Bivariate Spatial Cross-Correlation (2021–2025 Totals): EHD vs. Lagged DVC",
    subtitle = paste0("Global Bivariate Moran's I = ", round(biv_moran_5yr$t0, 4)) )

#-----------------------------------------------------------------------------
#                       GLOBAL BIVARIATE MORAN'S I
#-----------------------------------------------------------------------------



# 1. Build a single clean spatial weights list (lw) from the 2,405 Indiana grid cells
# Neighbors only computed once, as grid geometry is identical across all years
grid_base <- grid_merged_all %>%
  filter(year == 2021) %>%
  arrange(grid_id) %>%
  select(grid_id)

nb <- poly2nb(grid_base, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

# 2. Create a helper function to run Global Bivariate Moran's I and extract key stats
run_biv_moran <- function(x_vec, y_vec, label, listw_obj, nsim = 999) {
  set.seed(123)
  res <- moran_bv(x = x_vec, y = y_vec, listw = listw_obj, nsim = nsim)
  
  # Calculate empirical pseudo p-value (two-sided)
  p_val <- (sum(abs(res$t) >= abs(res$t0)) + 1) / (nsim + 1)
  
  data.frame(
    Period           = label,
    Bivariate_Moran_I = round(res$t0, 4),
    Sim_Mean         = round(mean(res$t), 4),
    Sim_SD           = round(sd(res$t), 4),
    Pseudo_P_Value   = round(p_val, 4),
    EHD_Total        = sum(x_vec, na.rm = TRUE),
    DVC_Total        = sum(y_vec, na.rm = TRUE))}

# 3. Run Global Bivariate Moran's I for each individual year (2021–2025)
years <- sort(unique(grid_merged_all$year))
yearly_results <- lapply(years, function(yr) {
  df_yr <- grid_merged_all %>%
    st_drop_geometry() %>%
    filter(year == yr) %>%
    arrange(grid_id)
  
  run_biv_moran(
    x_vec     = df_yr$ehd_total,
    y_vec     = df_yr$dvc_total,
    label     = as.character(yr),
    listw_obj = lw)})

# 4. Run Global Bivariate Moran's I for the 5-Year Combined Total (2021–2025)
df_5yr <- grid_merged_all %>%
  st_drop_geometry() %>%
  group_by(grid_id) %>%
  summarise(
    ehd_5yr = sum(ehd_total, na.rm = TRUE),
    dvc_5yr = sum(dvc_total, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(grid_id)

result_5yr <- run_biv_moran(
  x_vec     = df_5yr$ehd_5yr,
  y_vec     = df_5yr$dvc_5yr,
  label     = "2021-2025 Total",
  listw_obj = lw)

# 5. Combine all results into one  comparison table
comparison_table <- bind_rows(bind_rows(yearly_results), result_5yr)
print(comparison_table)

# 6. Plot the side-by-side Global Bivariate Moran's I comparison
comparison_table <- comparison_table %>%
  mutate(
    Period = factor(Period, levels = c(as.character(years), "2021-2025 Total")),
    Bar_Group = case_when(
      Pseudo_P_Value >= 0.05      ~ "Not Significant",
      Period == "2021-2025 Total" ~ "5-Year Total (p < 0.05)",
      TRUE                        ~ "Annual (p < 0.05)" ),
    Bar_Group = factor(
      Bar_Group,
      levels = c("Annual (p < 0.05)", "5-Year Total (p < 0.05)", "Not Significant") ),
    # Places labels above positive bars and below negative bars
    label_vjust = ifelse(Bivariate_Moran_I >= 0, -0.35, 1.3))

p_moran_bar <- ggplot(comparison_table, aes(x = Period, y = Bivariate_Moran_I, fill = Bar_Group)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_text(
    aes(
      label = sprintf("%.4f\n(p=%.3f)", Bivariate_Moran_I, Pseudo_P_Value),
      vjust = label_vjust ),
    size = 3.5 ) +
  scale_fill_manual(
    values = c(
      "Annual (p < 0.05)"       = "#2c7bb6",  
      "5-Year Total (p < 0.05)" = "#e66101",
      "Not Significant"         = "#bdbdbd" )) +
  expand_limits(
    y = c(
      min(0, min(comparison_table$Bivariate_Moran_I) * 1.35),
      max(comparison_table$Bivariate_Moran_I) * 1.25 ) ) +
  theme_minimal() +
  labs(
    title    = "Global Bivariate Moran's I: EHD vs. Spatial Lag of DVC",
    subtitle = "Annual Comparison (2021–2025) vs. 5-Year Combined Total (999 Permutations)",
    x        = "Time Period",
    y        = "Global Bivariate Moran's I",
    fill     = "Period & Significance" )

#-----------------------------------------------------------------------------
#           TWO-WAY FIXED EFFECTS USING GRID AND YEAR EFFECTS
#-----------------------------------------------------------------------------


# 1. Compute the spatial lag of EHD for each year (average EHD in neighboring cells)
grid_base <- grid_merged_all %>%
  filter(year == 2021) %>%
  arrange(grid_id)

nb <- poly2nb(grid_base, queen = TRUE)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

panel_df <- grid_merged_all %>%
  st_drop_geometry() %>%
  arrange(year, grid_id) %>%
  group_by(year) %>%
  mutate(
    ehd_spatial_lag = lag.listw(lw, ehd_total, zero.policy = TRUE)
  ) %>%
  ungroup() %>%
  arrange(grid_id, year) %>%
  group_by(grid_id) %>%
  mutate(
    ehd_prev_year = lag(ehd_total, n = 1) # Previous year's EHD (tests population depletion)
  ) %>%
  ungroup()

# 2. Two-Way Fixed Effects Negative Binomial Model
# Controls for permanent grid cell differences (grid_id) and statewide annual shocks (year)
fe_model <- fenegbin(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data = panel_df)

summary(fe_model)

# 3. Optional: Include previous year's EHD to separate immediate behavioral spikes from delayed die-off drops
fe_lag_model <- fenegbin(
  dvc_total ~ ehd_total + ehd_spatial_lag + ehd_prev_year | grid_id + year,
  data = panel_df)

summary(fe_lag_model)


#-----------------------------------------------------------------------------
#         USING POISSONFE TO CREATE INCIDENCE RATE RATIOS
#-----------------------------------------------------------------------------

pois_clustered <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag + ehd_prev_year | grid_id + year,
  data    = panel_df,
  cluster = ~grid_id)

summary(pois_clustered)


# 1. Extract IRRs and 95% confidence intervals cleanly
irr_df <- data.frame(
  Term     = c("Same-Cell EHD (t)", "Neighbor Spatial Lag EHD (t)", "Prior-Year EHD (t - 1)"),
  IRR      = exp(coef(pois_clustered)),
  CI_Lower = exp(confint(pois_clustered)[, 1]),
  CI_Upper = exp(confint(pois_clustered)[, 2]))

# Preserve top-to-bottom order on the plot
irr_df$Term <- factor(irr_df$Term, levels = rev(irr_df$Term))

# 2. Plot Incidence Rate Ratios with 95% Confidence Intervals
p_irr <- ggplot(irr_df, aes(x = IRR, y = Term)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray40") +
  geom_errorbarh(aes(xmin = CI_Lower, xmax = CI_Upper), height = 0.2, color = "#2c7bb6", linewidth = 0.8) +
  geom_point(size = 3.5, color = "#d7191c") +
  geom_text(
    aes(label = sprintf("%.4f", IRR)),
    vjust = -1.2,
    size = 3.8,
    fontface = "bold",
    color = "gray15") +
  theme_minimal() +
  labs(
    title    = "Effect of EHD Outbreaks on Annual Deer-Vehicle Collisions (2022–2025)",
    subtitle = "Two-Way Fixed Effects Poisson Model (Clustered SEs by Grid Cell; IRR < 1 = DVC Reduction)",
    x        = "Incidence Rate Ratio (IRR) per +1 EHD Case (with 95% CI)",
    y        = NULL)


# 3. Print a clean table in the console
etable(pois_clustered, se.below = TRUE, digits = 4)


# Ensure panel_df has the required indicator and severity tier variables
panel_robust <- panel_df %>%
  mutate(
    # 1. Period indicator: 1 for major outbreak years (2024–2025), 0 for 2021–2023
    is_2024_2025 = ifelse(year >= 2024, 1, 0),
    
    # 2. Outbreak severity categories to test non-linear / threshold effects
    ehd_tier = case_when(
      ehd_total == 0                 ~ "0 Cases (None)",
      ehd_total >= 1 & ehd_total <= 4  ~ "1–4 Cases (Low)",
      ehd_total >= 5 & ehd_total <= 14 ~ "5–14 Cases (Moderate)",
      ehd_total >= 15                ~ "15+ Cases (Severe)" ),
    ehd_tier = factor(
      ehd_tier,
      levels = c("0 Cases (None)", "1–4 Cases (Low)", "5–14 Cases (Moderate)", "15+ Cases (Severe)")) )


#----------------------------------------------------------------------------
#                          ROBUSTNESS TESTING
#----------------------------------------------------------------------------


# ==============================================================================
# TEST 1: Era Interaction Model (2021–2023 Baseline vs. 2024–2025 Outbreak Era)
# ==============================================================================
# Tests whether the EHD slope in 2024–2025 differs from 2021–2023
# (Note: is_2024_2025 main effect is absorbed by the 'year' fixed effects)
m_era <- fepois(
  dvc_total ~ ehd_total + ehd_total:is_2024_2025 + ehd_spatial_lag | grid_id + year,
  data    = panel_robust,
  cluster = ~grid_id
)

summary(m_era)

# Compute the exact combined slope, SE, and p-value for 2024–2025
wald(m_era, "ehd_total + ehd_total:is_2024_2025 = 0")

panel_robust <- panel_robust %>% mutate(is_2021_2023 = 1 - is_2024_2025)

m_era2 <- fepois(
  dvc_total ~ ehd_total:is_2021_2023 + ehd_total:is_2024_2025 + ehd_spatial_lag | grid_id + year,
  data = panel_robust, cluster = ~grid_id
)
summary(m_era2)

# ==============================================================================
# TEST 2: Leave-One-Year-Out Sensitivity (Dropping 2024 or 2025 Individually)
# ==============================================================================
m_no_2024 <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data    = filter(panel_robust, year != 2024),
  cluster = ~grid_id
)

m_no_2025 <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data    = filter(panel_robust, year != 2025),
  cluster = ~grid_id
)

m_2021_2023_only <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data    = filter(panel_robust, year <= 2023),
  cluster = ~grid_id
)

# Side-by-side comparison table across sub-periods
etable(
  list(
    "All Years (21-25)" = fepois(dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year, data = panel_robust, cluster = ~grid_id),
    "Excl. 2024"        = m_no_2024,
    "Excl. 2025"        = m_no_2025,
    "2021–2023 Only"    = m_2021_2023_only
  ),
  se.below = TRUE,
  digits   = 4
)

# ==============================================================================
# TEST 3: Non-Linear Severity Tier Model (Threshold Effect)
# ==============================================================================
# Checks whether DVC drops require severe mortality (15+ cases) vs. minor EHD presence
m_tiers <- fepois(
  dvc_total ~ ehd_tier + ehd_spatial_lag | grid_id + year,
  data    = panel_robust,
  cluster = ~grid_id
)

summary(m_tiers)

# View Incidence Rate Ratios (IRRs) for each outbreak severity tier
exp(coef(m_tiers))




# 1. Build a plotting dataframe (including the 0-case baseline reference)
tier_df <- data.frame(
  Tier     = c("0 Cases\n(Baseline)", "1–4 Cases\n(Low)", "5–14 Cases\n(Moderate)", "15+ Cases\n(Severe)"),
  IRR      = c(1.0000, exp(coef(m_tiers)[1:3])),
  CI_Lower = c(1.0000, exp(confint(m_tiers)[1:3, 1])),
  CI_Upper = c(1.0000, exp(confint(m_tiers)[1:3, 2])),
  Sig      = c("Reference", "Not Significant", "p < 0.05", "p < 0.01"))

tier_df$Tier <- factor(tier_df$Tier, levels = tier_df$Tier)

# 2. Plot the non-linear threshold drop in DVCs across EHD severity tiers
p_tiers <- ggplot(tier_df, aes(x = Tier, y = IRR, color = Sig)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.15, linewidth = 0.9) +
  geom_point(size = 4) +
  geom_text(
    aes(label = scales::percent(IRR, accuracy = 0.1)), # Displays e.g. "92.4%" to match y-axis
    hjust = 0,                                         # Left-aligns text starting right of the dot
    nudge_x = 0.12,                                    # Offsets text horizontally past the point
    size = 3.6,
    fontface = "bold",
    show.legend = FALSE,                                # Prevents "a" from appearing in legend dots ) +
  scale_color_manual(
    values = c("Reference" = "gray30", "Not Significant" = "#999999",
               "p < 0.05" = "#fdae61", "p < 0.01" = "#d7191c"),
    name   = "Significance")) +
  scale_x_discrete(expand = expansion(add = c(0.4, 0.7))) + # Gives extra room on the right for the last label
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal() +
  labs(
    title    = "Threshold Effect of EHD Outbreak Severity on Annual Deer-Vehicle Collisions",
    subtitle = "Two-Way Fixed Effects Poisson Model (Clustered SEs; Reference = 0 EHD Cases at 100%)",
    x        = "Annual EHD Outbreak Severity Tier (Per 4-Mile Grid Cell)",
    y        = "Relative DVC Rate (Incidence Rate Ratio)")

#_____________________________________________________________________________

#     Effect of EHD on Annual DVC using Two-Way Fixed Effects Poisson Model
#                 (Incidence Rate Ratio (IRR) per +1 EHD Case)

#-----------------------------------------------------------------------------


# 1. Extract IRRs and 95% confidence intervals cleanly
irr_df <- data.frame(
  Term     = c("Same-Cell EHD (t)", "Neighbor Spatial Lag EHD (t)", "Prior-Year EHD (t - 1)"),
  IRR      = exp(coef(pois_clustered)),
  CI_Lower = exp(confint(pois_clustered)[, 1]),
  CI_Upper = exp(confint(pois_clustered)[, 2]))

# Preserve top-to-bottom order on the plot
irr_df$Term <- factor(irr_df$Term, levels = rev(irr_df$Term))

# 2. Plot Incidence Rate Ratios with 95% Confidence Intervals
ggplot(irr_df, aes(x = IRR, y = Term)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray40") +
  geom_errorbarh(aes(xmin = CI_Lower, xmax = CI_Upper), height = 0.2, color = "#2c7bb6", linewidth = 0.8) +
  geom_point(size = 3.5, color = "#d7191c") +
  theme_minimal() +
  labs(
    title    = "Effect of EHD Outbreaks on Annual Deer-Vehicle Collisions (2022–2025)",
    subtitle = "Two-Way Fixed Effects Poisson Model (Clustered SEs by Grid Cell; IRR < 1 = DVC Reduction)",
    x        = "Incidence Rate Ratio (IRR) per +1 EHD Case (with 95% CI)",
    y        = NULL)

# 3. Print a clean, publication-formatted table in the console
etable(pois_clustered, se.below = TRUE, digits = 4)


# Ensure panel_df has the required indicator and severity tier variables
panel_robust <- panel_df %>%
  mutate(
    # 1. Period indicator: 1 for major outbreak years (2024–2025), 0 for 2021–2023
    is_2024_2025 = ifelse(year >= 2024, 1, 0),
    
    # 2. Outbreak severity categories to test non-linear / threshold effects
    ehd_tier = case_when(
      ehd_total == 0                 ~ "0 Cases (None)",
      ehd_total >= 1 & ehd_total <= 4  ~ "1–4 Cases (Low)",
      ehd_total >= 5 & ehd_total <= 14 ~ "5–14 Cases (Moderate)",
      ehd_total >= 15                ~ "15+ Cases (Severe)"),
    ehd_tier = factor(
      ehd_tier,
      levels = c("0 Cases (None)", "1–4 Cases (Low)", "5–14 Cases (Moderate)", "15+ Cases (Severe)")))

# ==============================================================================
# TEST 1: Era Interaction Model (2021–2023 Baseline vs. 2024–2025 Outbreak Era)
# ==============================================================================
# Tests whether the EHD slope in 2024–2025 differs from 2021–2023
# (Note: is_2024_2025 main effect is absorbed by the 'year' fixed effects)
m_era <- fepois(
  dvc_total ~ ehd_total + ehd_total:is_2024_2025 + ehd_spatial_lag | grid_id + year,
  data    = panel_robust,
  cluster = ~grid_id)

summary(m_era)

# Compute the exact combined slope, SE, and p-value for 2024–2025
wald(m_era, "ehd_total + ehd_total:is_2024_2025 = 0")

# ==============================================================================
# TEST 2: Leave-One-Year-Out Sensitivity (Dropping 2024 or 2025 Individually)
# ==============================================================================
m_no_2024 <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data    = filter(panel_robust, year != 2024),
  cluster = ~grid_id,)

m_no_2025 <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data    = filter(panel_robust, year != 2025),
  cluster = ~grid_id)

m_2021_2023_only <- fepois(
  dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year,
  data    = filter(panel_robust, year <= 2023),
  cluster = ~grid_id)

# Side-by-side comparison table across sub-periods
etable(
  list(
    "All Years (21-25)" = fepois(dvc_total ~ ehd_total + ehd_spatial_lag | grid_id + year, data = panel_robust, cluster = ~grid_id),
    "Excl. 2024"        = m_no_2024,
    "Excl. 2025"        = m_no_2025,
    "2021–2023 Only"    = m_2021_2023_only ),
  se.below = TRUE,
  digits = 4)

# ==============================================================================
#  TEST 3: Non-Linear Severity Tier Model (Threshold Effect)
# ==============================================================================
# Checks whether DVC drops require severe mortality (15+ cases) vs. minor EHD presence
m_tiers <- fepois(
  dvc_total ~ ehd_tier + ehd_spatial_lag | grid_id + year,
  data    = panel_robust,
  cluster = ~grid_id)

summary(m_tiers)

# View Incidence Rate Ratios (IRRs) for each outbreak severity tier
exp(coef(m_tiers))


# 1. Build a plotting dataframe (including the 0-case baseline reference)
tier_df <- data.frame(
  Tier     = c("0 Cases\n(Baseline)", "1–4 Cases\n(Low)", "5–14 Cases\n(Moderate)", "15+ Cases\n(Severe)"),
  IRR      = c(1.0000, exp(coef(m_tiers)[1:3])),
  CI_Lower = c(1.0000, exp(confint(m_tiers)[1:3, 1])),
  CI_Upper = c(1.0000, exp(confint(m_tiers)[1:3, 2])),
  Sig      = c("Reference", "Not Significant", "p < 0.05", "p < 0.01"))

tier_df$Tier <- factor(tier_df$Tier, levels = tier_df$Tier)

# 2. Plot the non-linear threshold drop in DVCs across EHD severity tiers
ggplot(tier_df, aes(x = Tier, y = IRR, color = Sig)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.15, linewidth = 0.9) +
  geom_point(size = 4) +
  scale_color_manual(
    values = c("Reference" = "gray30", "Not Significant" = "#999999",
               "p < 0.05" = "#fdae61", "p < 0.01" = "#d7191c"),
    name   = "Significance" ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal() +
  labs(
    title    = "Threshold Effect of EHD Outbreak Severity on Annual Deer-Vehicle Collisions",
    subtitle = "Two-Way Fixed Effects Poisson Model (Clustered SEs; Reference = 0 EHD Cases at 100%)",
    x        = "Annual EHD Outbreak Severity Tier (Per 4-Mile Grid Cell)",
    y        = "Relative DVC Rate (Incidence Rate Ratio)" )

#--------------------------------------------------------------------------------
#                   EXPORT ALL GGPLOT FIGURES AS PNGs 
#--------------------------------------------------------------------------------

fig_dir <- "figures"
dir.create(fig_dir, showWarnings = FALSE)

# 1. Annual EHD vs. DVC statewide totals (bar chart)
ggsave(file.path(fig_dir, "Annual_EHD_vs_DVC_Totals.png"),
       plot = p_yearly_totals, width = 6.5, height = 4, dpi = 300, bg = "white")

# 2. EHD severity-tier maps, 2021-2025
ggsave(file.path(fig_dir, "Indiana_EHD_5Yr_Maps.png"),
       plot = p_ehd_maps, width = 7.5, height = 4, dpi = 300, bg = "white")

# 3. DVC tier maps, 2021-2025
ggsave(file.path(fig_dir, "Indiana_DVC_5Yr_Maps.png"),
       plot = p_dvc_maps, width = 7.5, height = 4, dpi = 300, bg = "white")

# 4. Bivariate LISA cluster map (2021-2025 totals)
ggsave(file.path(fig_dir, "Bivariate_LISA_Cluster_Map.png"),
       plot = p_lisa, width = 9, height = 4, dpi = 300, bg = "white")

# 5. Global bivariate Moran's I comparison (annual vs. 5-year total)
ggsave(file.path(fig_dir, "Global_Bivariate_Moran_I.png"),
       plot = p_moran_bar, width = 6.5, height = 5, dpi = 300, bg = "white")

# 6. IRR coefficient plot (main Poisson model)
ggsave(file.path(fig_dir, "IRR_Main_Model.png"),
       plot = p_irr, width = 8.5, height = 4, dpi = 300, bg = "white")

# 7. Severity tier threshold plot
ggsave(file.path(fig_dir, "EHD_Severity_Tier_Threshold.png"),
       plot = p_tiers, width = 7.5, height = 4, dpi = 300, bg = "white")