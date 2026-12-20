# Name: xx_4_4a_DiDModels.R
# Purpose: Run 2xT event study and TWFE models 
# Created On: 12/18/26
# Last Edited: 12/18/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Packages & Set Paths and Constants ------------------------------------

# Load packages 
library(dplyr)
library(geobr)
library(sf)
library(ggplot2)
library(fixest)
library(spdep)
library(modelsummary)
library(flextable) # for saving the table 

# Set Paths 
folder_source <- "../Data_Source/"
folder_derived <- "../Data_Derived/" 


# 1) Load & Prep Data ---- 

## 1.2) Load & Set Treat + Post ----
# Load df from "append" scripts
df_attgt <- readRDS(file.path(folder_derived, "df_did_appendeddata.rds"))

# Prepare Event Study data by explicating treated vs. control 
df_2t <- df_attgt %>%
  mutate(
    treated = if_else(
      group_alltime == "E",
      1,
      0
    ),
    post = if_else(
      year >= 2012,
      1,
      0
    ),
    event_time = year - 2012
  ) %>% 
  filter(destination == "TOTAL")

# 2) Estimating TWFE Models --------

## 2.1a) TWFE Area Sum MOdels -----
# Annual model with clustering 
m_1y_sum_twfe_clust <- feols(
  soy_area ~ treated:post + cattle + ha_pasture | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)

# 2Y model without clustering
m_2y_sum_twfe_noclust <- feols(
  soy_area_2yr_sum ~ treated:post + cattle + ha_pasture | 
    muni_id + year,
  data = df_2t)

# 2Y model with clustering
m_2y_sum_twfe_clust <- feols(
  soy_area_2yr_sum ~ treated:post + cattle + ha_pasture | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)

# 3Y model without clustering
m_3y_sum_twfe_noclust <- feols(
  soy_area_3yr_sum ~ treated:post + cattle + ha_pasture | 
    muni_id + year,
  data = df_2t)

# 3Y model with clustering
m_3y_sum_twfe_clust <- feols(
  soy_area_3yr_sum ~ treated:post + cattle + ha_pasture | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)


## 2.1b) TWFE Area Sum Tables -------
# print model summary
modelsummary(
  list(
    "2-Year FE Model" = m_2y_sum_twfe_noclust,
    "2-Year FE with SE clustered on Muni" = m_2y_sum_twfe_clust,
    "3-Year FE Model" = m_3y_sum_twfe_noclust,
    "3-Year FE with SE clustered on Muni" = m_3y_sum_twfe_clust
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

# print model summary for 1-year vs. 2-year 
modelsummary(
  list(
    "1-Year FE with SE clustered on Muni" = m_1y_sum_twfe_clust,
    "2-Year FE with SE clustered on Muni" = m_2y_sum_twfe_clust
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

# 3) 2xT Event Study -------

# Model adapted from Baker et al., 2026 (Section 5.1): 

## 3.1a) 2xT Area Sum Models ------
m_1y_sum_event_cov <- feols(
  soy_area ~
    i(year, treated, ref = 2011) +
    cattle +
    ha_pasture |
    muni_id + year,
  data = df_2t %>%
    filter(year >= 2007),
  cluster = ~muni_id
)

m_2y_sum_event_cov <- feols(
  soy_area_2yr_sum ~
    i(year, treated, ref = 2011) +
    cattle +
    ha_pasture |
    muni_id + year,
  data = df_2t %>%
    filter(year >= 2007),
  cluster = ~muni_id
)

m_3y_sum_event_cov <- feols(
  soy_area_3yr_sum ~
    i(year, treated, ref = 2011) +
    cattle +
    ha_pasture |
    muni_id + year,
  data = df_2t %>%
    filter(year >= 2007),
  cluster = ~muni_id
)

## 3.1b) 2xT Area Sum Tables -------
# print model summary
modelsummary(
  list(
    "Annual Area Event-Study" = m_1y_sum_event_cov,
    "2-Year Sum Area Event-Study" = m_2y_sum_event_cov
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

# print annual vs. 2-year FE model
modelsummary(
  list(
    "Annual Area Event-Study" = m_1y_sum_event_cov,
    "2-Year Sum Area Event-Study" = m_2y_sum_event_cov#,
    #"3-Year Sum Area Event-Study" = m_3y_sum_event_cov
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

## 3.1c) 2xT Area Sum Figures ------- 
iplot(m_2y_sum_event_cov)

# 4) Plot Residuals for a Given Model ----------

## 4.0) Set Model to plot -----
res_model <- m_2y_sum_event_cov

## 4.1) Get Residuals from a given model ----

# Create df of residuals  
df_2t_resid <- df_2t %>%
  mutate(
    fitted = fitted(res_model),
    residual = resid(res_model)
  )

# Residuals in 2013
df_2t_resid_2013 <- df_2t_resid %>%
  filter(year == 2013) %>%
  select(
    muni_id,
    fitted,
    resid2013 = residual
  )
# Other Potential Residuals to explore

## Mean Residual by Municipality
# df_2t_resid_mean_muni <- df_2t_resid %>%
#   group_by(muni_id) %>%
#   summarize(
#     mean_residual =
#       mean(residual, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# 

# Mean Post-2012 Residuals

df_2t_resid_post <- df_2t %>%
  mutate(
    fitted = fitted(m_2y_sum_twfe_clust),
    residual = resid(m_2y_sum_twfe_clust)
  )

df_2t_resid_post <- df_2t_resid_post %>%
  filter(year >= 2012) %>%
  group_by(muni_id) %>%
  summarize(
    mean_post_residual = mean(residual, na.rm = TRUE),
    mean_post_fitted = mean(fitted, na.rm = TRUE),
    .groups = "drop"
  )

## 4.2) Plot Residuals ------

### 4.2.0) Event Study Residuals --------

# 1. Histogram of residuals
(p_hist <- ggplot(df_2t_resid, aes(x = residual)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(x = "Residuals", y = "Frequency") +
  theme_classic()
)

# 2. QQ plot with reference line
p_qq <- ggplot(df_2t_resid, aes(sample = residual)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_classic()

# 3. Residuals vs. fitted values
p_resid <- ggplot(df_2t_resid, aes(x = fitted, y = residual)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Fitted Values", y = "Residuals") +
  theme_classic()

## Combined 
p_diagnostics <- (p_hist | p_qq | p_resid) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(size = 14, face = "bold")
  )

p_diagnostics

### 4.2.1) 2013 Residuals --------
# 1. Histogram of residuals
p_hist_2013 <- ggplot(df_2t_resid_2013, aes(x = resid2013)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(x = "Residuals", y = "Frequency") +
  theme_classic()

# 2. QQ plot with reference line
p_qq_2013 <- ggplot(df_2t_resid_2013, aes(sample = resid2013)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_classic()

# 3. Residuals vs. fitted values
p_resid_2013 <- ggplot(df_2t_resid_2013, aes(x = fitted, y = resid2013)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Fitted Values", y = "Residuals") +
  theme_classic()

## Combined 
p_diagnostics_2013 <- (p_hist_2013 | p_qq_2013 | p_resid_2013) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(size = 14, face = "bold")
  )

p_diagnostics_2013

### 4.2.2) Post-Shock Residuals --------
# NOTE: this is estimated from a different model! We use the TWFE, which estimates Treatment x Post 
(p_hist_post <- ggplot(df_2t_resid_post, aes(x = mean_post_residual)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(x = "Residuals", y = "Frequency") +
  theme_classic()
)

# 2. QQ plot with reference line
(p_qq_post <- ggplot(df_2t_resid_post, aes(sample = mean_post_residual)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_classic()
)

# 3. Residuals vs. fitted values
(p_resid_post <- ggplot(df_2t_resid_post, aes(x = mean_post_fitted, y = mean_post_residual)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Fitted Values", y = "Residuals") +
  theme_classic()
)

## Combined
p_diagnostics_post <- (p_hist_post | p_qq_post | p_resid_post) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(size = 14, face = "bold")
  )

p_diagnostics_post

## 4.X) Function? -----

# f_p_resid_diagnostic <- function(p_res_model, p_res_x, p_res_title,
#                                  p_res_fitted = "fitted") {
#   
#   # Histogram of residuals
#   p_hist <- ggplot(p_res_model, aes(x = .data[[p_res_x]])) +
#     geom_histogram(bins = 30, fill = "steelblue", color = "black") +
#     labs(x = "Residuals", y = "Frequency") +
#     theme_classic()
#   
#   # QQ plot with reference line
#   p_qq <- ggplot(p_res_model, aes(sample = .data[[p_res_x]])) +
#     stat_qq() +
#     stat_qq_line(color = "red") +
#     labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
#     theme_classic()
#   
#   # Residuals vs. fitted values
#   p_resid <- ggplot(
#     p_res_model,
#     aes(x = .data[[p_res_fitted]], y = .data[[p_res_x]])
#   ) +
#     geom_point(alpha = 0.5) +
#     geom_hline(yintercept = 0, color = "red") +
#     labs(x = "Fitted Values", y = "Residuals") +
#     theme_classic()
#   
#   # Combine diagnostic plots
#   p_diagnostics <- (p_hist | p_qq | p_resid) +
#     plot_annotation(
#       title = p_res_title,
#       tag_levels = "A"
#     ) &
#     theme(
#       plot.tag = element_text(size = 14, face = "bold")
#     )
#   
#   return(p_diagnostics)
# }
# 
# f_p_resid_diagnostic(
#   p_res_model = df_2t_resid_2013,
#   p_res_x  = "residual_2013",
#   p_res_title = paste0("2013 Residuals from", res_model)
# )

# 5) Map Residuals -----

## 5.1) Load Spatial Data ---

## Cerradp Munis
sf_map_alltime_munis <- readRDS("../Data_Derived/sf_map_alltime_munis.rds") %>%
  rename(muni_id = code_muni)

# load data from 00_GetShapefiles.R 
load("../Data_Derived/land_trans_shp.RData")

## Load MATOPIBA outline 
# shp_muni_matopiba <- readRDS("../Data_Derived/shp_muni_matopiba.rds")


## Join Residuals to Municipalities
map_resid <- sf_map_alltime_munis %>%
  left_join(
    df_2t_resid_post,
    by = "muni_id"
  ) %>%
  left_join(
    df_2t_resid_2013,
    by = "muni_id"
  ) %>%
  na.omit()

## Map Residuals 
## Residual Map for 2013
(p_map_resid <- ggplot(map_resid) +
  geom_sf(
    data = shp_muni_cerrado_wholemuni,
    fill = NA,
    color = "grey50",
    linewidth = 0.1
  ) +
  geom_sf(
    data = shp_mt_state,
    fill = NA,
    color = "grey30",
    linewidth = 0.6
  ) +
  
  geom_sf(
    data = shp_muni_matopiba,
    fill = NA,
    color = "grey30",
    linewidth = 0.6
  ) +
  geom_sf(
    aes(fill = resid2013),
    color = NA
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "Residual"
  ) +
  theme_void()
)

# 6) Spatial Autocorrelation ----

## 6.0) Set Spatial Weights -------
## Construct Spatial Weights to prep for Moran's I calculations 
coords <- st_coordinates(
  st_centroid(map_resid)
)

### K-nearest neighbors 
knn <- knearneigh(
  coords,
  k = 5
)

nb_knn <- knn2nb(knn)

lw_knn <- nb2listw(
  nb_knn,
  style = "W"
)

### Queen's Contiguity (for Robustness)
## Construct Spatial Weights using Queen Contiguity

# Identify neighboring municipalities
nb_queen <- poly2nb(
  map_resid,
  queen = TRUE
)

# Check for municipalities with no neighbors
sum(card(nb_queen) == 0)

# Construct row-standardized spatial weights
lw_queen <- nb2listw(
  nb_queen,
  style = "W",
  zero.policy = TRUE
)

## 6.1) Global Moran's I ------

## run once
moran.test(
  map_resid$resid2013,
  lw_knn
)

## Robustness with Queen's 
moran.test(
  map_resid$resid2013,
  lw_queen,
  zero.policy = TRUE
  )

## Permutation Moran's I
set.seed(20261219)

moran.mc(
  map_resid$resid2013,
  lw_knn,
  nsim = 999
)

## 6.2) Local Moran's I ------

### 6.2.1) Calculate Local Moran's I ------
lisa <- localmoran(
  map_resid$resid2013,
  lw_knn
)

map_resid <- map_resid %>%
  mutate(
    lisa_I = lisa[, 1],
    lisa_p = lisa[, 5]
  )

### 6.2.2) Map Local Moran's I ------

## Map Local Moran's I
ggplot(map_resid) +
  geom_sf(
    data = shp_muni_cerrado_wholemuni,
    fill = NA,
    color = "grey50",
    linewidth = 0.1
  ) +
  
  geom_sf(
    data = shp_mt_state,
    fill = NA,
    color = "grey30",
    linewidth = 0.6
  ) +
  
  geom_sf(
    data = shp_muni_matopiba,
    fill = NA,
    color = "grey30",
    linewidth = 0.6
  ) +
  
  geom_sf(
    aes(fill = lisa_I),
    color = NA
  ) +
  
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "Local Moran's I"
  ) +
  
  theme_void()

## 6.3) LISA Clusters -------

### 6.3.1) Classify LISA Clusters -----

# Standardize residuals
z_resid <- as.numeric(scale(map_resid$resid2013))

# Calculate spatial lag of standardized residuals
lag_resid <- lag.listw(
  lw_knn,
  z_resid
)

# Classify clusters
map_resid <- map_resid %>%
  mutate(
    z_resid = z_resid,
    lag_resid = lag_resid,
    
    lisa_cluster = case_when(
      is.na(lisa_p) ~ "Not Significant",
      lisa_p >= 0.05 ~ "Not Significant",
      
      z_resid > 0 & lag_resid > 0 ~ "High-High",
      z_resid < 0 & lag_resid < 0 ~ "Low-Low",
      z_resid > 0 & lag_resid < 0 ~ "High-Low",
      z_resid < 0 & lag_resid > 0 ~ "Low-High",
      
      TRUE ~ "Not Significant"
    )
  )

# Check classifications
table(map_resid$lisa_cluster)

### 6.3.2) Map LISA Clusters -----

(p_map_lisa <- ggplot(map_resid) +
  geom_sf(
    data = shp_muni_cerrado_wholemuni,
    fill = NA,
    color = "grey50",
    linewidth = 0.1
  ) +
  
  geom_sf(
    data = shp_mt_state,
    fill = NA,
    color = "grey30",
    linewidth = 0.6
  ) +
  
  geom_sf(
    data = shp_muni_matopiba,
    fill = NA,
    color = "grey30",
    linewidth = 0.6
  ) +
  
  geom_sf(
    aes(fill = lisa_cluster),
    color = NA
  ) +
  
  scale_fill_manual(
    values = c(
      "High-High" = "#D7191C",
      "Low-Low" = "#2C7BB6",
      "High-Low" = "#FDAE61",
      "Low-High" = "#ABD9E9",
      "Not Significant" = "grey90"
    ),
    name = "LISA Cluster"
  ) +
  
  labs(
    title = "LISA Cluster Map: 2013 Residuals",
    subtitle = "KNN (k = 5), p < 0.05"
  ) +
  
  theme_void()
)

# 7) Save & Arrange Figures -----

## 7.1) Table with model findings (Table 1) ----

# print model summary
(table_summary <- modelsummary(
  list(
    "2-Year Area FE with clustered SE" = m_2y_sum_twfe_clust,
    "2-Year Area Event Study" = m_2y_sum_event_cov
  ),
  # list(
  #   "Annual Area Event-Study" = m_1y_event_cov,
  #   "2-Year Sum Area Event-Study" = m_2y_event_cov#,
  #   #"3-Year Sum Area Event-Study" = m_3y_event_cov
  # ),
  stars = c('.' = .1, '*' = .05, '**' = .01),
  output = "flextable")
)

# save model summary

## save as word table 
# save_as_docx(table_summary, path = "../Figures/_table_modelresults.docx")

## save as PNG
save_as_image(
  table_summary,
  "../Figures/_table_modelresults.png",
  scale = 3
)


## 7.2) Event Study Plot (Figure 5) -----

## plot and edit title 


## save 
png(
  filename = "../Figures/_fig_eventstudy_area_2y.png",
  width = 8,
  height = 5,
  units = "in",
  res = 600
)

# plot
iplot(
  m_2y_sum_event_cov,
  
  # Title and labels
  main = "Dynamic Effects of Treatment on 2-Year Cumulative Soybean Area",
  xlab = "",
  ylab = "Estimated Treatment Effect (ha)"#,
  
  # # Points and lines
  # col = "black",
  # pt.pch = 16,
  # pt.cex = 1.2,
  
  # Formatting
  # grid = TRUE
  )

# Close graphics device and save
dev.off()

## 7.3) Figure with Full Model Residuals & 2013 Residual Map & 2013 LISA  ----

### 7.3.1) Save Residual Plots ---------
p_diagnostics <- (p_hist | p_qq | p_resid) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(size = 14, face = "bold")
  )

p_diagnostics

ggsave(
  filename = "../Figures/_fig_residuals.png",
  plot = p_diagnostics,
  width = 18,
  height = 6,
  units = "in",
  dpi = 600,
  bg = "white"
)

### 7.3.2) Save Map of Residuals -------
ggsave(
  filename = "../Figures/_fig_residuals_map.png",
  plot = p_map_resid,
  width = 9,
  height = 9,
  units = "in",
  dpi = 600,
  bg = "white"
)

### 7.3.3) Save LISA Map ------
ggsave(
  filename = "../Figures/_fig_residuals_lisa.png",
  plot = p_map_lisa,
  width = 9,
  height = 9,
  units = "in",
  dpi = 600,
  bg = "white"
)
