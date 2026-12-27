# Name: xx_4_4a_DiDModels.R
# Purpose: Run 2xT event study and TWFE models 
# Created On: 12/18/26
# Last Edited: 12/22/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Packages & Set Paths and Constants ------------------------------------

# Install missing packages
required_packages <- c(
  "dplyr",
  "fixest",
  "sf",
  "fixest",
  "ggplot2",
  "spdep",
  "modelsummary",
  "lme4",
  "clubSandwich",
  "flextable",
  "did"
)

missing_packages <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

# Load packages 
library(dplyr)
library(fixest) # for event study models 
library(sf) # for plotting 
library(ggplot2) # for plotting 
library(spdep) # for Moran's I
library(modelsummary) # for creating tables 
library(lme4) # for mlm check 
library(clubSandwich) # for clustering of the comparison MLM
library(flextable) # for saving the table 
library(did) # for getting parallel trends assumption

# Set Paths -- Ignore if running locally 
folder_source <- "../Data_Source/"
folder_derived <- "../Data_Derived/" 
folder_fig <- "../Figures/"


# 1) Load & Prep Data ---------------- 

# Load df from "append" scripts
df_attgt <- readRDS(file.path(folder_derived, "df_did_appendeddata.rds"))

# Load df from local folder -- uncomment if running locally 
# df_attgt <- readRDS("df_did_appendeddata.rds")

# Prepare Event Study data by marking treated vs. control 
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

# 2) Estimating Models ---------------------------------

## 2.0) Estimating Manuscript Models -----

### EQ. 1: 2x2 TWFE Model with clustered standard errors ########### 
m_1y_sum_twfe_clust_covpost <- feols(
  soy_area ~ treated:post + 
    cattle + 
    ha_pasture + 
    cattle:post + 
    ha_pasture:post 
  | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)

### EQ. 2: 2xT Event Study with 2-Year Area  with clustered standard errors ######### 
m_2y_sum_event_cov <- feols(
  soy_area_2yr_sum ~
    i(year, treated, ref = 2011) + 
    cattle +
    ha_pasture | # NOTE: we don't include cattle:post here because the goal of the event study is to estimate shock impact on each year 
    muni_id + year,
  data = df_2t,
  cluster = ~muni_id
)


### EQ. 3: Dynamic DiD with 2-Year Area ###########

## assign first.treat for the 'att_gt()' function
t_df_attgt <- df_2t %>% 
  mutate(first.treat = if_else(group_alltime == "E", 2012, 0))

## Fit the DiD model
m_attgt_x <- att_gt(
  yname = "soy_area_2yr_sum",
  gname = "first.treat",
  idname = "muni_id",
  tname = "year",
  xformla = ~ ha_pasture + cattle, # note: Dynamic DiD does not need cov:post as variables 
  data = t_df_attgt
)

# get summary to show parallel trends estimate
summary(m_attgt_x)

## Add the 'dynamic' specification to test for group estimate from Dynamic DiD
m_attgt_dyn_x <- aggte(m_attgt_x, type = "dynamic")
summary(m_attgt_dyn_x)


### EQ. 4: Multi-Level Model to compare against 2x2 design ############

# get MLM
m_1y_sum_mlm <- lmer(
  soy_area ~ treated +
    treated:post +
    cattle +
    ha_pasture +
    cattle:post +
    ha_pasture:post +
    factor(year) + # add factor(year) as a fixed effect
    (1 | muni_id),
  data = df_2t
)

# compare to 2x2 
modelsummary(
  
  # add models to table 
  list(
    "Annual Area TWFE" = m_1y_sum_twfe_clust_covpost, 
    "Annual Area MLM" = m_1y_sum_mlm
  ),
  
  # cluster standard errors for TWFE and MLM (CR2 because of different number of municipalities per group)
  vcov = list(
    vcov(m_1y_sum_twfe_clust_covpost),
    as.matrix(clubSandwich::vcovCR(m_1y_sum_mlm, type = "CR2"))
  ),
  
  # omit the results from each year to more directly compare the results
  coef_omit = "^factor\\(year\\)",
  
  # instead, just add rows to show that both have fixed effects 
  add_rows = data.frame(
    term = "Year Fixed Effects",
    TWFE = "Yes",
    MLM = "Yes"
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01)
)

## 2.1) Estimating TWFE Models --------

### 2.1.1) TWFE Area Sum Models -----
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


### 2.1.2) TWFE Area Sum Tables -------
# print model summary
modelsummary(
  list(
    "1-Year FE Model with SE clustered on Muni" = m_1y_sum_twfe_clust,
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

# Model adapted from Baker et al., 2026 (Section 5.1): https://pubs.aeaweb.org/doi/10.1257/jel.20251650

## 3.1) 2xT Area Sum Models ------

### 3.1.1) 2xT Models: 1y, 2y, 3y Area Sum Models ------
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

### 3.1.2) 2xT Area Sum Tables -------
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


### 3.1.3) 2xT Area Sum Figures ------- 
iplot(m_2y_sum_event_cov)

## 3.2) Dynamic DiD to get parallel trends assumption -----
t_df_attgt <- df_2t %>% 
  filter(year >= 2007) %>%   
  mutate(first.treat = if_else(group_alltime == "E", 2012, 0))

m_attgt_x <- att_gt(
  yname = "soy_area_2yr_sum",
  gname = "first.treat",
  idname = "muni_id",
  tname = "year",
  xformla = ~ ha_pasture + cattle,
  data = t_df_attgt
)

summary(m_attgt_x)


m_attgt_dyn_x <- aggte(m_attgt_x, type = "dynamic")
summary(m_attgt_dyn_x)

# Generate the did plot
p_m_attgt_dyn_x <- ggdid(m_attgt_dyn_x)

# Add descriptive titles regarding variable and filters 
annotate_figure(p_m_attgt_dyn_x, 
                top = text_grob(paste0("Dynamic DiD for 2-Year Soybean Area w Covariates:",
                                       "\nPasture Area + Heads of Cattle"), 
                                color = "black", face = "bold", size = 14)#,
                #bottom = text_grob(paste0(desc_DiD), color = "grey25", size = 10, hjust = 0, x = 0)
)

# m_att_gt_group_effects <- aggte(m_attgt_x, type = "group")
# summary(m_att_gt_group_effects)
# 

# 4) Alternative Model Designs -----

## 4.1) TWFE with "cov x post" -----

# 2Y model with clustering with cov x post 
m_2y_sum_twfe_clust <- feols(
  soy_area_2yr_sum ~ treated:post + 
    cattle + 
    ha_pasture | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)

# 2Y model with clustering with cov x post 
m_2y_sum_twfe_clust_covpost <- feols(
  soy_area_2yr_sum ~ treated:post + 
    cattle + 
    ha_pasture + 
    cattle:post + 
    ha_pasture:post 
  | 
    muni_id + year,
  data = df_2t %>% filter(year != 2012),
  vcov = ~ muni_id)

# 1y model with clustering with cov x post 
m_1y_sum_twfe_clust_covpost <- feols(
  soy_area ~ treated:post + 
    cattle + 
    ha_pasture + 
    cattle:post + 
    ha_pasture:post 
  | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)

# compare to model w/o cov x post
modelsummary(
  list(
    "2-Year FE with SE clustered on Muni" = m_2y_sum_twfe_clust,
    "2-Year FE with SE clustered on Muni and Cov x Post" = m_2y_sum_twfe_clust_covpost,
    "1-Year FE with SE clustered on Muni and Cov x Post" = m_1y_sum_twfe_clust_covpost
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

## 4.2) Multi-Level Model as TWFE for robustness --------

df_2t_mlm <- df_2t %>%
  group_by(muni_id) %>%
  mutate(cattle_mean       = mean(cattle),
         pasture_mean      = mean(ha_pasture),
         cattle_post_mean  = mean(cattle * post),
         pasture_post_mean = mean(ha_pasture * post)) %>%
  ungroup()

# MLM with averages added back in (Mundlak Approach)
# For more details, see: 
## Bell & Jones, 2014 (https://doi.org/10.1017/psrm.2014.7)
## Wooldridge 2025 (https://doi.org/10.1007/s00181-025-02807-z)

m_1y_sum_mlm_mundlak <- lmer(
  soy_area ~ treated + treated:post + factor(year) +
    cattle + ha_pasture + cattle:post + ha_pasture:post +
    cattle_mean + pasture_mean + cattle_post_mean + pasture_post_mean +
    (1 | muni_id),
  data = df_2t_mlm
)

# Simple MLM 
m_1y_sum_mlm <- lmer(
  soy_area ~ treated +
    treated:post +
    cattle +
    ha_pasture +
    cattle:post +
    ha_pasture:post +
    factor(year) + # add factor(year) as a fixed effect
    (1 | muni_id),
  data = df_2t
)

# model summary omitting all of the factor(year)
modelsummary(
  list(
    "Annual Area TWFE" = m_1y_sum_twfe_clust_covpost, 
    "Annual Area MLM" = m_1y_sum_mlm
  ),
  vcov = list(
    vcov(m_1y_sum_twfe_clust_covpost),
    as.matrix(clubSandwich::vcovCR(m_1y_sum_mlm, type = "CR2"))
  ),
  coef_omit = "^factor\\(year\\)",
  add_rows = data.frame(
    term = "Year Fixed Effects",
    TWFE = "Yes",
    MLM = "Yes"
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01)
)

## TWFE ##
# 1y model with clustering with co x post 
m_1y_sum_twfe_clust_covpost <- feols(
  soy_area ~ treated:post + 
    cattle + 
    ha_pasture + 
    cattle:post + 
    ha_pasture:post 
  | 
    muni_id + year,
  data = df_2t,
  vcov = ~ muni_id)

## MLM ##
# post on its own is absorbed by the year indicators
# If lmer warns about scales, divide cattle and ha_pasture by 1000 above
m_1y_sum_mlm <- lmer(
  soy_area ~ treated + treated:post + factor(year) +
    cattle + ha_pasture + cattle:post + ha_pasture:post +
    (1 | muni_id),
  data = df_2t
)

modelsummary(
  list(
    "1-Year FE with SE clustered on Muni and Cov x Post" = m_1y_sum_twfe_clust_covpost,
    "1-Year MLM" = m_1y_sum_mlm
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

## 4.3) Different 2xT Event Study Estimations (from Baker et al., 2026) -----

# Prepare data
t_df_attgt <- df_2t %>% 
  filter(year >= 2007) %>% 
  mutate(first.treat = if_else(group_alltime == "E", 2012, 0))


# Estimate the CS Model 3 ways with the three estimation types provided by Baker et al., 2026
# Make a function to run CS, varying the estimation type
run_cs <- function(method) {
  
  # Get the ATT(g, t) estimates
  att_gt(
    yname = "soy_area_2yr_sum",
    tname = "year",
    idname = "muni_id",
    gname = "first.treat",
    xformla = ~ ha_pasture + cattle,
    data = t_df_attgt,
    panel = TRUE,
    
    # CHANGED: Explicitly specify never-treated controls
    control_group = "nevertreated",
    
    bstrap = TRUE,
    cband = TRUE,
    
    # CHANGED: Actually vary the estimation method
    est_method = method,
    
    base_period = "universal",
    biters = 25000
    
  ) %>% 
    
    # Aggregate to event time (dynamic)
    aggte(
      type = "dynamic",
      na.rm = TRUE
    ) %>% 
    
    # Convert estimates to dataframe
    broom::tidy(conf.int = TRUE) %>% 
    
    # CHANGED: Identify which estimator produced each result
    mutate(
      type = method,
      
      # CHANGED: Calculate pointwise 95% confidence intervals
      point.conf.low = estimate - 1.96 * std.error,
      point.conf.high = estimate + 1.96 * std.error
    )
}


# Estimate using all three methods
# CHANGED: Explicitly call purrr::map_dfr()
out <- purrr::map_dfr(
  c("reg", "ipw", "dr"),
  run_cs
)


# CHANGED: Inspect results before plotting
print(out)


# Make plot for Figure 4 - 2xT Event Study with Covariates

p_cs_robustness <- out %>% 
  
  # Refactor labels for plot
  mutate(
    type = case_match(
      type,
      "reg" ~ "Regression",
      "ipw" ~ "IPW",
      "dr" ~ "Doubly Robust"
    )
  ) %>% 
  
  mutate(
    type = factor(
      type,
      levels = c("Regression", "IPW", "Doubly Robust")
    )
  ) %>% 
  
  # Plot estimates and confidence intervals
  ggplot(aes(x = event.time, y = estimate)) + 
  
  # Simultaneous confidence intervals
  geom_linerange(
    aes(ymin = conf.low, ymax = conf.high),
    color = "darkred"
  ) + 
  
  # Pointwise confidence intervals
  geom_linerange(
    aes(
      ymin = point.conf.low,
      ymax = point.conf.high
    )
  ) + 
  
  geom_point() + 
  
  geom_vline(
    xintercept = -1,
    linetype = "dashed"
  ) + 
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) + 
  
  facet_wrap(~type) + 
  
  scale_x_continuous(breaks = -5:5) + 
  
  # CHANGED: Correct outcome label
  labs(
    title = "Alternative DiD Estimators",
    subtitle = "2-Year Soybean Area with Covariates",
    x = "Event Time",
    y = "Treatment \n Effect \n on \n 2-Year \n Soybean \n Area"
  ) + 
  
  theme(
    axis.title.y = element_text(
      hjust = 0.5,
      vjust = 0.5,
      angle = 360
    ),
    strip.text = element_text(size = 14),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 1
    ),
    legend.title = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  )


# CHANGED: Explicitly print the plot
print(p_cs_robustness)

## 4.4) Sensitivity Analysis for 2xT Event Study Design ----

# NOTE: uses the DiD from section 3.2 

library(HonestDiD)
library(dplyr)
library(knitr)
library(kableExtra)

# Load custom HonestDiD function
library(HonestDiD)
source("5_honestdid.R")

# slightly modify att_gt model to fit honest_did requirements 
m_attgt_x <- att_gt(
  yname = "soy_area_2yr_sum",
  gname = "first.treat",
  idname = "muni_id",
  tname = "year",
  xformla = ~ ha_pasture + cattle,
  data = t_df_attgt,
  panel = TRUE,
  control_group = "nevertreated",
  bstrap = TRUE,
  cband = TRUE,
  est_method = "dr",
  
  # IMPORTANT: Required for HonestDiD
  base_period = "universal",
  
  biters = 25000
)

# Aggregate CS event study estimates
es <- did::aggte(
  m_attgt_x,
  type = "dynamic",
  min_e = -5,
  max_e = 5
)

# Calculate robust confidence intervals
robust_ci <- honest_did(
  es = es,
  type = "relative_magnitude"
)$robust_ci

# Generate table
table_honestdid <- robust_ci %>%
  select(lb, ub, Mbar) %>%
  mutate(
    across(c(lb, ub), ~ round(.x, 2))
  ) %>%
  knitr::kable(
    col.names = c(
      "Lower Bound",
      "Upper Bound",
      "Relative Magnitude"
    ),
    align = "c",
    booktabs = TRUE,
    caption = "HonestDiD Sensitivity Analysis: 2-Year Soybean Area"
  ) %>%
  kableExtra::kable_styling()

# 5) Plot Residuals for a Given Model ----------

## 5.0) Set Model to plot -----
res_model <- m_2y_sum_event_cov

## 5.1) Get Residuals from a given model ----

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

## 5.2) Plot Residuals ------

### 5.2.1) Event Study Residuals --------

## Histogram of residuals
(p_hist <- ggplot(df_2t_resid, aes(x = residual)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(x = "Residuals", y = "Frequency") +
  theme_classic()
)

## QQ plot with reference line
p_qq <- ggplot(df_2t_resid, aes(sample = residual)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_classic()

## Residuals vs. fitted values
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

### 5.2.2) 2013 Residuals --------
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


# 6) Map Residuals -----

## Load Spatial Data ---

## Cerradp Munis
sf_map_alltime_munis <- readRDS(file.path(folder_derived, "sf_map_alltime_munis.rds")) %>%
  rename(muni_id = code_muni)

# load data from 00_GetShapefiles.R 
load(file.path(folder_derived, "land_trans_shp.RData"))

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

## Map Residuals ---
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

# 7) Spatial Autocorrelation ----

## 7.0) Set Spatial Weights -------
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

## 7.1) Global Moran's I ------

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

## 7.2) Local Moran's I ------

### 7.2.1) Calculate Local Moran's I ------
lisa <- localmoran(
  map_resid$resid2013,
  lw_knn
)

map_resid <- map_resid %>%
  mutate(
    lisa_I = lisa[, 1],
    lisa_p = lisa[, 5]
  )

### 7.2.2) Map Local Moran's I ------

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

## 7.3) LISA Clusters -------

### 7.3.1) Classify LISA Clusters -----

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

### 7.3.2) Map LISA Clusters -----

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

# 8) Save & Arrange Figures -----

## 8.1) Table with model findings (Table 1) ----

# print model summary
(table_summary <- modelsummary(
  list(
    "Annual Area FE with clustered SE" = m_1y_sum_twfe_clust_covpost,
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

confint(m_1y_sum_twfe_clust_covpost, level = 0.95)
confint(m_1y_sum_twfe_clust_covpost, level = 0.90)


# save model summary

## save as word table 
save_as_docx(table_summary, path = file.path(folder_fig, "_table_modelresults.docx"))

## save as PNG
save_as_image(
  table_summary,
  file.path(folder_fig, "_table_modelresults.png"),
  scale = 3
)


## 8.2) Event Study Plot (Figure 5) -----

## plot and edit title 


## save 
png(
  filename = file.path(folder_fig, "_fig_eventstudy_area_2y_95.png"),
  width = 8,
  height = 5,
  units = "in",
  res = 600
)

# plot
iplot(
  m_2y_sum_event_cov,
  
  # Title and labels
  main = "2xT Event Study: 2-Year Cumulative Soybean Area Increases between \nInternational Trade through TNCs and Domestic Trade",
  xlab = "",
  ylab = "Estimated Treatment Effect (ha) and 95% CI",
  
  # # Points and lines
  # col = "black",
  # pt.pch = 16,
  # pt.cex = 1.2,
  
  # Formatting
  # grid = TRUE
  ci_level = 0.95
  )

# Close graphics device and save
dev.off()

png(
  filename = file.path(folder_fig, "_fig_eventstudy_area_2y_90.png"),
  width = 8,
  height = 5,
  units = "in",
  res = 600
)

# plot
iplot(
  m_2y_sum_event_cov,
  
  # Title and labels
  main = "",
  xlab = "",
  ylab = "Estimated Treatment Effect (ha) and 90% CI",
  
  # # Points and lines
  # col = "black",
  # pt.pch = 16,
  # pt.cex = 1.2,
  
  # Formatting
  # grid = TRUE
  ci_level = 0.90
)

# Close graphics device and save
dev.off()

## 8.3) Figure with Full Model Residuals & 2013 Residual Map & 2013 LISA  ----

### 8.3.1) Save Residual Plots ---------
p_diagnostics <- (p_hist | p_qq | p_resid) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(size = 14, face = "bold")
  )

p_diagnostics

ggsave(
  filename = file.path(folder_fig, "_fig_residuals.png"),
  plot = p_diagnostics,
  width = 18,
  height = 6,
  units = "in",
  dpi = 600,
  bg = "white"
)

### 8.3.2) Save Map of Residuals -------
ggsave(
  filename = file.path(folder_fig, "_fig_residuals_map.png"),
  plot = p_map_resid,
  width = 9,
  height = 9,
  units = "in",
  dpi = 600,
  bg = "white"
)

### 8.3.3) Save LISA Map ------
ggsave(
  filename = file.path(folder_fig, "_fig_residuals_lisa.png"),
  plot = p_map_lisa,
  width = 9,
  height = 9,
  units = "in",
  dpi = 600,
  bg = "white"
)

## 8.4) DiD results -----
summary(m_attgt_dyn_x)

# get results for table 
# Average treatment effect
m_attgt_dyn_x$overall.att

# Standard error
m_attgt_dyn_x$overall.se

# Create custom model for Dynamic DiD
# Create custom model for Dynamic DiD
m_attgt_table <- list(
  tidy = data.frame(
    term = "Average Treatment Effect",
    estimate = m_attgt_dyn_x$overall.att,
    std.error = m_attgt_dyn_x$overall.se
  ),
  glance = data.frame()
)

# Add p-values and test statistics
library(dplyr)

m_attgt_table$tidy <- m_attgt_table$tidy %>%
  mutate(
    statistic = estimate / std.error,
    p.value = 2 * pnorm(-abs(statistic))
  )


class(m_attgt_table) <- "modelsummary_list"


# Compare models
table_summary_2x2_2xT_DynDiD <- modelsummary(
  list(
    "Annual Area FE with clustered SE" =
      m_1y_sum_twfe_clust_covpost,
    
    "2-Year Area Event Study" =
      m_2y_sum_event_cov,
    
    "2-Year Dynamic DiD" =
      m_attgt_table
  ),
  
  statistic = "({std.error})",
  fmt = 2,
  output = "flextable",
 stars = c('.' = .1, '*' = .05, '**' = .01)
)

# save model summary

## save as word table 
save_as_docx(table_summary_2x2_2xT_DynDiD, path = file.path(folder_fig, "_table_modelresults_wDynDid.docx"))

## save as PNG
save_as_image(
  table_summary_2x2_2xT_DynDiD,
  file.path(folder_fig, "_table_modelresults_2x2_2xT_DynDid.png"),
  scale = 3
)

## 8.5 Robustness checks -------

modelsummary(
  list(
    "1-Year FE with SE clustered on Muni and Cov x Post" = m_1y_sum_twfe_clust_covpost,
    "1-Year MLM" = m_1y_sum_mlm
  ),
  stars = c('.' = .1, '*' = .05, '**' = .01))

p_cs_robustness

table_honestdid
