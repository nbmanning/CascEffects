# Name: xx_4_4a_DiDModels.R
# Purpose: Run 2xT event study and TWFE models 
# Created On: 12/18/26
# Last Edited: 12/28/26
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
  "did",
  "ggspatial",
  "HonestDiD",
  "knitr",
  "kableExtra",
  "grid",
  "patchwork"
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
library(ggspatial) # for scale bar and north arrow
library(HonestDiD) # for parallel trends sensitivity
library(knitr) # for parallel trends sensitivity
library(kableExtra) # for parallel trends sensitivity
library(patchwork) # for saving final figures
library(grid) # for saving final figures 

# Set Paths -- Ignore if running locally 
folder_source <- "../Data_Source/"
folder_derived <- "../Data_Derived/" 
folder_fig <- "../Figures/"


# 1) Load & Prep Data ---------------- 

# Load df from "append" scripts
df_attgt <- readRDS(file.path(folder_derived, "df_did_appendeddata.rds"))

# get 'sf' to get lat/long
sf_attgt <-  readRDS(file.path(folder_derived, "sf_map_alltime_munis.rds"))
sf_attgt_latlong <- sf_attgt %>% 
  select(code_muni, latitude, longitude) %>%
  st_drop_geometry() %>% 
  rename(muni_id = code_muni)
  
# add lat/long to df
df_attgt <- df_attgt %>% left_join(sf_attgt_latlong, by = "muni_id")

# Prepare Event Study data by marking treated vs. control 
df_2t <- df_attgt %>%
  mutate(
    treated = if_else(
      group_alltime == "B",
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

# 2) Estimating Manuscript Models ---------------------------------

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
    ha_pasture +
    cattle:post + 
    ha_pasture:post |
    muni_id + year,
  data = df_2t %>% 
      # remove 2012 to avoid pre-treatment (2012 = 2011+2012)
      filter( year != 2012),
  cluster = ~muni_id
)

### EQ. 3: Dynamic DiD with 2-Year Area ###########

## assign first.treat for the 'att_gt()' function
t_df_attgt <- df_2t %>% 
  mutate(first.treat = if_else(group_alltime == "B", 2012, 0))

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


# # 3) Alternative Model Designs ---------
# 
# ## 3.1) Estimating TWFE Models --------
# 
# ### 3.1.1) TWFE Area Sum Models -----
# # Annual model with clustering 
# m_1y_sum_twfe_clust <- feols(
#   soy_area ~ treated:post + cattle + ha_pasture | 
#     muni_id + year,
#   data = df_2t,
#   vcov = ~ muni_id)
# 
# # 2Y model without clustering
# m_2y_sum_twfe_noclust <- feols(
#   soy_area_2yr_sum ~ treated:post + cattle + ha_pasture | 
#     muni_id + year,
#   data = df_2t)
# 
# # 2Y model with clustering
# m_2y_sum_twfe_clust <- feols(
#   soy_area_2yr_sum ~ treated:post + cattle + ha_pasture | 
#     muni_id + year,
#   data = df_2t,
#   vcov = ~ muni_id)
# 
# # 3Y model without clustering
# m_3y_sum_twfe_noclust <- feols(
#   soy_area_3yr_sum ~ treated:post + cattle + ha_pasture | 
#     muni_id + year,
#   data = df_2t)
# 
# # 3Y model with clustering
# m_3y_sum_twfe_clust <- feols(
#   soy_area_3yr_sum ~ treated:post + cattle + ha_pasture | 
#     muni_id + year,
#   data = df_2t,
#   vcov = ~ muni_id)
# 
# 
# ### 3.1.2) TWFE Area Sum Tables -------
# # print model summary
# modelsummary(
#   list(
#     "1-Year FE Model with SE clustered on Muni" = m_1y_sum_twfe_clust,
#     "2-Year FE Model" = m_2y_sum_twfe_noclust,
#     "2-Year FE with SE clustered on Muni" = m_2y_sum_twfe_clust,
#     "3-Year FE Model" = m_3y_sum_twfe_noclust,
#     "3-Year FE with SE clustered on Muni" = m_3y_sum_twfe_clust
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01))
# 
# # print model summary for 1-year vs. 2-year 
# modelsummary(
#   list(
#     "1-Year FE with SE clustered on Muni" = m_1y_sum_twfe_clust,
#     "2-Year FE with SE clustered on Muni" = m_2y_sum_twfe_clust
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01))
# 
# ## 3.2) TWFE with "cov x post" -----
# 
# # 2Y model with clustering with cov x post 
# m_2y_sum_twfe_clust <- feols(
#   soy_area_2yr_sum ~ treated:post + 
#     cattle + 
#     ha_pasture | 
#     muni_id + year,
#   data = df_2t,
#   vcov = ~ muni_id)
# 
# # 2Y model with clustering with cov x post 
# m_2y_sum_twfe_clust_covpost <- feols(
#   soy_area_2yr_sum ~ treated:post + 
#     cattle + 
#     ha_pasture + 
#     cattle:post + 
#     ha_pasture:post 
#   | 
#     muni_id + year,
#   data = df_2t %>% filter(year != 2012),
#   vcov = ~ muni_id)
# 
# # 1y model with clustering with cov x post 
# m_1y_sum_twfe_clust_covpost <- feols(
#   soy_area ~ treated:post + 
#     cattle + 
#     ha_pasture + 
#     cattle:post + 
#     ha_pasture:post 
#   | 
#     muni_id + year,
#   data = df_2t,
#   vcov = ~ muni_id)
# 
# # compare to model w/o cov x post
# modelsummary(
#   list(
#     "2-Year FE with SE clustered on Muni" = m_2y_sum_twfe_clust,
#     "2-Year FE with SE clustered on Muni and Cov x Post" = m_2y_sum_twfe_clust_covpost,
#     "1-Year FE with SE clustered on Muni and Cov x Post" = m_1y_sum_twfe_clust_covpost
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01))
# 
# ## 3.3) Multi-Level Model as TWFE for robustness --------
# 
# df_2t_mlm <- df_2t %>%
#   group_by(muni_id) %>%
#   mutate(cattle_mean       = mean(cattle),
#          pasture_mean      = mean(ha_pasture),
#          cattle_post_mean  = mean(cattle * post),
#          pasture_post_mean = mean(ha_pasture * post)) %>%
#   ungroup()
# 
# # MLM with averages added back in (Mundlak Approach)
# # For more details, see: 
# ## Bell & Jones, 2014 (https://doi.org/10.1017/psrm.2014.7)
# ## Wooldridge 2025 (https://doi.org/10.1007/s00181-025-02807-z)
# 
# m_1y_sum_mlm_mundlak <- lmer(
#   soy_area ~ treated + treated:post + factor(year) +
#     cattle + ha_pasture + cattle:post + ha_pasture:post +
#     cattle_mean + pasture_mean + cattle_post_mean + pasture_post_mean +
#     (1 | muni_id),
#   data = df_2t_mlm
# )
# 
# # Simple MLM 
# m_1y_sum_mlm <- lmer(
#   soy_area ~ treated +
#     treated:post +
#     cattle +
#     ha_pasture +
#     cattle:post +
#     ha_pasture:post +
#     factor(year) + # add factor(year) as a fixed effect
#     (1 | muni_id),
#   data = df_2t
# )
# 
# # model summary omitting all of the factor(year)
# modelsummary(
#   list(
#     "Annual Area TWFE" = m_1y_sum_twfe_clust_covpost, 
#     "Annual Area MLM" = m_1y_sum_mlm
#   ),
#   vcov = list(
#     vcov(m_1y_sum_twfe_clust_covpost),
#     as.matrix(clubSandwich::vcovCR(m_1y_sum_mlm, type = "CR2"))
#   ),
#   coef_omit = "^factor\\(year\\)",
#   add_rows = data.frame(
#     term = "Year Fixed Effects",
#     TWFE = "Yes",
#     MLM = "Yes"
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01)
# )
# 
# ## TWFE ##
# # 1y model with clustering with co x post 
# m_1y_sum_twfe_clust_covpost <- feols(
#   soy_area ~ treated:post + 
#     cattle + 
#     ha_pasture + 
#     cattle:post + 
#     ha_pasture:post 
#   | 
#     muni_id + year,
#   data = df_2t,
#   vcov = ~ muni_id)
# 
# ## MLM ##
# # post on its own is absorbed by the year indicators
# # If lmer warns about scales, divide cattle and ha_pasture by 1000 above
# m_1y_sum_mlm <- lmer(
#   soy_area ~ treated + treated:post + factor(year) +
#     cattle + ha_pasture + cattle:post + ha_pasture:post +
#     (1 | muni_id),
#   data = df_2t
# )
# 
# modelsummary(
#   list(
#     "1-Year FE with SE clustered on Muni and Cov x Post" = m_1y_sum_twfe_clust_covpost,
#     "1-Year MLM" = m_1y_sum_mlm
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01))
# 
# ## 3.4) 2xT Area Sum Models ------
# 
# # Model adapted from Baker et al., 2026 (Section 5.1): https://pubs.aeaweb.org/doi/10.1257/jel.20251650
# 
# ### 3.4.1) 2xT Models: 1y, 2y, 3y Area Sum Models ------
# m_1y_sum_event_cov <- feols(
#   soy_area ~
#     i(year, treated, ref = 2011) +
#     cattle +
#     ha_pasture |
#     muni_id + year,
#   data = df_2t %>%
#     filter(year >= 2007),
#   cluster = ~muni_id
# )
# 
# m_2y_sum_event_cov <- feols(
#   soy_area_2yr_sum ~
#     i(year, treated, ref = 2011) +
#     cattle +
#     ha_pasture |
#     muni_id + year,
#   data = df_2t %>%
#     filter(year >= 2007),
#   cluster = ~muni_id
# )
# 
# m_2y_sum_event_cov_no2012 <- feols(
#   soy_area_2yr_sum ~
#     i(year, treated, ref = 2011) +
#     cattle +
#     ha_pasture+
#     cattle:post +
#     ha_pasture:post
#   |
#     muni_id + year,
#   data = df_2t %>%
#     filter(year != 2012),
#   cluster = ~muni_id
# )
# 
# 
# 
# m_3y_sum_event_cov <- feols(
#   soy_area_3yr_sum ~
#     i(year, treated, ref = 2011) +
#     cattle +
#     ha_pasture |
#     muni_id + year,
#   data = df_2t %>%
#     filter(year >= 2007),
#   cluster = ~muni_id
# )
# 
# ### 3.4.2) 2xT Area Sum Tables -------
# # print model summary
# modelsummary(
#   list(
#     "Annual Area Event-Study" = m_1y_sum_event_cov,
#     "2-Year Sum Area Event-Study" = m_2y_sum_event_cov
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01))
# 
# # print annual vs. 2-year FE model
# modelsummary(
#   list(
#     "Annual Area Event-Study" = m_1y_sum_event_cov,
#     "2-Year Sum Area Event-Study" = m_2y_sum_event_cov#,
#     #"3-Year Sum Area Event-Study" = m_3y_sum_event_cov
#   ),
#   stars = c('.' = .1, '*' = .05, '**' = .01))
# 
# 
# ### 3.4.3) 2xT Area Sum Figures ------- 
# iplot(m_2y_sum_event_cov)


# 4) Sensitivity Analyses -----

## 4.1) Different 2xT Event Study Estimations (from Baker et al., 2026) -----

# Prepare data
t_df_attgt <- df_2t %>% 
  filter(year >= 2007) %>%
  mutate(first.treat = if_else(group_alltime == "B", 2012, 0)) %>% 
  filter(year != 2012)


### 4.1.1) Plot 95% CI -------

# Estimate the CS Model 3 ways with the three estimation types provided by Baker et al., 2026

# Make a function to run CS, varying the estimation type
run_cs_95 <- function(method) {
  
  # Get the ATT(g, t) estimates
  att_gt(
    yname = "soy_area_2yr_sum",
    tname = "year",
    idname = "muni_id",
    gname = "first.treat",
    xformla = ~ ha_pasture + cattle,
    data = t_df_attgt,
    panel = TRUE,
    
    # Explicitly specify never-treated controls
    control_group = "nevertreated",
    
    bstrap = TRUE,
    cband = TRUE,
    
    # Set to 95% CI here
    alp = 0.05,
    
    # Actually vary the estimation method
    est_method = method,
    
    base_period = "universal",
    biters = 25000
    
  ) %>% 
    
    # Aggregate to event time (dynamic)
    aggte(
      type = "dynamic",
      alp = 0.05,
      na.rm = TRUE
    ) %>% 
    
    # Convert estimates to dataframe
    broom::tidy(conf.int = TRUE) %>% 
    
    # Identify which estimator produced each result
    mutate(
      type = method,
      
      # Calculate pointwise 95% confidence intervals
      point.conf.low.95 = estimate - 1.96 * std.error,
      point.conf.high.95 = estimate + 1.96 * std.error,
    )
}


# Estimate using all three methods
out <- purrr::map_dfr(
  c("reg", "ipw", "dr"),
  run_cs_95
)


# Inspect results before plotting
print(out)


### PLOT ###

# Make plot for Figure 4 - 2xT Event Study with Covariates
p_cs_robustness_95 <- out %>% 
  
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
      ymin = point.conf.low.95,
      ymax = point.conf.high.95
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
  
  # Correct outcome label
  labs(
    title = "Alternative DiD Estimators",
    subtitle = "2-Year Soybean Area with Covariates (95% CI)",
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


# Explicitly print the plot
print(p_cs_robustness_95)

### 4.1.2) Plot 90% CI ---------

# Estimate the CS Model 3 ways with the three estimation types provided by Baker et al., 2026

# Make a function to run CS, varying the estimation type
run_cs_90 <- function(method) {
  
  # Get the ATT(g, t) estimates
  att_gt(
    yname = "soy_area_2yr_sum",
    tname = "year",
    idname = "muni_id",
    gname = "first.treat",
    xformla = ~ ha_pasture + cattle,
    data = t_df_attgt,
    panel = TRUE,
    
    # Explicitly specify never-treated controls
    control_group = "nevertreated",
    
    bstrap = TRUE,
    cband = TRUE,
    
    # set to 90% CI
     alp = 0.10,

    # Actually vary the estimation method
    est_method = method,
    
    base_period = "universal",
    biters = 25000
    
  ) %>% 
    
    # Aggregate to event time (dynamic)
    aggte(
      type = "dynamic",
      alp = 0.10,
      #alp = 0.05,
      na.rm = TRUE
    ) %>% 
    
    # Convert estimates to dataframe
    broom::tidy(conf.int = TRUE) %>% 
    
    # Identify which estimator produced each result
    mutate(
      type = method,
      
      # Calculate pointwise 90% confidence intervals
      point.conf.low.90 = estimate - 1.645 * std.error,
      point.conf.high.90 = estimate + 1.645 * std.error
    )
}


# Estimate using all three methods
out <- purrr::map_dfr(
  c("reg", "ipw", "dr"),
  run_cs_90
)


# Inspect results before plotting
print(out)


# Make plot for Figure 4 - 2xT Event Study with Covariates

p_cs_robustness_90 <- out %>% 
  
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
      ymin = point.conf.low.90,
      ymax = point.conf.high.90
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
  
  # Correct outcome label
  labs(
    title = "Alternative DiD Estimators",
    subtitle = "2-Year Soybean Area with Covariates (90% CI)",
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


# Explicitly print the plot
print(p_cs_robustness_90)


## 4.2) Sensitivity Analysis for 2xT Event Study Design ----

# NOTE: uses the DiD from Code Section 3.2 

# Load custom HonestDiD function from Baker et al., 2026: https://github.com/pedrohcgs/JEL-DiD/blob/main/scripts/R/5_honestdid.R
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

## PNAS figure colors
col_blue <- "#2166AC"
col_red  <- "#B2182B"
col_grey <- "#333333"

## PNAS figure theme
theme_pnas <- theme_classic(base_family = "Arial", base_size = 11) +
  theme(
    axis.title = element_text(size = 11, color = col_grey),
    axis.text = element_text(size = 9, color = col_grey),
    axis.line = element_line(color = col_grey, linewidth = 0.4),
    axis.ticks = element_line(color = col_grey, linewidth = 0.4),
    plot.tag = element_text(
      family = "Arial",
      size = 14,
      face = "bold"
    ),
    plot.background = element_rect(fill = "white", color = NA)
  )


## 5.1) Get Residuals from a given model ----

# Create df of residuals
# NOTE: need to take these extra steps because we dropped 2012 from the model
df_2t_resid <- df_2t %>%
  filter(year != 2012) %>%
  mutate(
    fitted = fitted(res_model),
    residual = resid(res_model)
  ) %>%
  bind_rows(
    df_2t %>%
      filter(year == 2012) %>%
      mutate(
        fitted = NA_real_,
        residual = NA_real_
      )
  ) %>%
  arrange(muni_id, year)

# Residuals in 2013
df_2t_resid_2013 <- df_2t_resid %>%
  filter(year == 2013) %>%
  select(
    muni_id,
    fitted,
    resid2013 = residual
  )

#Residuals in 2015
df_2t_resid_2015 <- df_2t_resid %>%
  filter(year == 2015) %>%
  select(
    muni_id,
    fitted,
    resid2015 = residual
  )


# # Mean Post-2012 Residuals
df_2t_resid_post <- df_2t_resid %>%
  filter(year >= 2012) %>%
  group_by(muni_id) %>%
  summarize(
    mean_post_residual = mean(residual, na.rm = TRUE),
    mean_post_fitted = mean(fitted, na.rm = TRUE),
    .groups = "drop"
  )

## 5.2) Plot Residuals ------

### 5.2.0) Set theme ------
# col_blue <- "#2166AC"
# col_red  <- "#B2182B"
# col_grey <- "#333333"
# 
# theme_pnas <- theme_classic(base_family = "Arial", base_size = 11) +
#   theme(
#     ## Axis titles
#     axis.title = element_text(
#       family = "Arial",
#       size = 11,
#       color = col_grey
#     ),
#     
#     ## Axis tick labels
#     axis.text = element_text(
#       family = "Arial",
#       size = 9,
#       color = col_grey
#     ),
#     
#     ## Axis lines
#     axis.line = element_line(
#       color = col_grey,
#       linewidth = 0.4
#     ),
#     
#     ## Axis ticks
#     axis.ticks = element_line(
#       color = col_grey,
#       linewidth = 0.4
#     ),
#     
#     ## Panel labels
#     plot.tag = element_text(
#       family = "Arial",
#       size = 14,
#       face = "bold",
#       color = "black"
#     ),
#     
#     plot.tag.position = c(0.02, 0.98),
#     
#     ## Background
#     panel.background = element_blank(),
#     plot.background = element_rect(
#       fill = "white",
#       color = NA
#     ),
#     
#     ## Margins
#     plot.margin = margin(10, 10, 10, 10)
#   )

### 5.2.1) Event Study Residuals --------

#### A) Histogram of residuals -----
(p_hist <- ggplot(df_2t_resid, aes(x = residual)) +
  geom_histogram(bins = 30, fill = col_blue, color = "white", linewidth = 0.25, alpha = 0.85) +
  #labs(x = "Residuals", y = "Frequency") +
  #theme_classic()
   geom_vline(
     xintercept = 0,
     linetype = "dashed",
     color = col_red,
     linewidth = 0.6
   ) +
   
   labs(
     x = "Residuals",
     y = "Frequency"
   ) +
   
   theme_pnas
)

#### B) QQ plot with reference line ----
(p_qq <- ggplot(df_2t_resid, 
               aes(sample = residual)
               ) +
  stat_qq(
    color = "grey10",
    alpha = 0.55,
    size = 0.8
  ) +
  stat_qq_line(color = col_red, linewidth = 0.7) +
  labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_pnas
)

#### C) Residuals vs. fitted values ----
p_resid <- ggplot(df_2t_resid, aes(x = fitted, y = residual)) +
  geom_point(
    #alpha = 0.5
    color = "grey10",
    alpha = 0.35,
    size = 0.8) +
  geom_hline(yintercept = 0, color = col_red, linetype = "dashed", linewidth = 0.7) +
  labs(x = "Fitted Values", y = "Residuals") +
  theme_pnas

#### ABC) Combine Plots ------- 
p_diagnostics <- (p_hist | p_qq | p_resid) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(family = "Arial", size = 14, face = "bold")
  )

p_diagnostics

# ### 5.2.2) 2013 Residuals --------
# # 1. Histogram of residuals
# p_hist_2013 <- ggplot(df_2t_resid_2013, aes(x = resid2013)) +
#   geom_histogram(bins = 30, fill = "steelblue", color = "black") +
#   labs(x = "Residuals", y = "Frequency") +
#   theme_classic()
# 
# # 2. QQ plot with reference line
# p_qq_2013 <- ggplot(df_2t_resid_2013, aes(sample = resid2013)) +
#   stat_qq() +
#   stat_qq_line(color = "red") +
#   labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
#   theme_classic()
# 
# # 3. Residuals vs. fitted values
# p_resid_2013 <- ggplot(df_2t_resid_2013, aes(x = fitted, y = resid2013)) +
#   geom_point(alpha = 0.5) +
#   geom_hline(yintercept = 0, color = "red") +
#   labs(x = "Fitted Values", y = "Residuals") +
#   theme_classic()
# 
# ## Combined 
# p_diagnostics_2013 <- (p_hist_2013 | p_qq_2013 | p_resid_2013) +
#   plot_annotation(tag_levels = "A") &
#   theme(
#     plot.tag = element_text(size = 14, face = "bold")
#   )
# 
# p_diagnostics_2013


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
    df_2t_resid_2013,
    by = "muni_id"
  ) %>%
  left_join(
    df_2t_resid_2015,
    by = "muni_id"
  ) %>%
  na.omit() %>% 
  left_join(
    df_2t_resid_post,
    by = "muni_id"
  )

### Map Residuals ###
# Residual Map for 2013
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
    linewidth = 0.9
  ) +
  
  geom_sf(
    data = shp_muni_matopiba,
    fill = NA,
    color = "grey30",
    linewidth = 0.4
  ) +
  geom_sf(
    aes(fill = resid2013),
    color = NA
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    name = "Residual"
  ) +
    ## Scale bar
    annotation_scale(
      location = "bl",
      width_hint = 0.25,
      unit_category = "metric",
      style = "bar",
      text_family = "Arial",
      text_cex = 0.8,
      pad_x = unit(0.3, "cm"),
      pad_y = unit(0.3, "cm")
    ) +
    
    ## North arrow
    annotation_north_arrow(
      location = "bl",
      which_north = "true",
      style = north_arrow_minimal(
        text_family = "Arial",
        text_size = 8
      ),
      height = unit(1.0, "cm"),
      width = unit(1.0, "cm"),
      pad_x = unit(0.3, "cm"),
      pad_y = unit(0.7, "cm")
    ) +
    
    ## PNAS-style theme
    theme_void(base_family = "Arial") +
    
    theme(
      legend.title = element_text(
        family = "Arial",
        size = 10
      ),
      legend.text = element_text(
        family = "Arial",
        size = 9
      ),
      legend.position = "right",
      plot.background = element_rect(
        fill = "white",
        color = NA
      ))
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

### 7.1.1) 2013 Global -------
## run once
moran.test(
  map_resid$resid2013,
  lw_knn
)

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

### 7.1.1) Avg. Post-Treatment Global -------

## NOTE: Spatial weights are the same as for 2013

# run once 
moran.test(
  map_resid$mean_post_residual,
  lw_knn
)

# permutation 
moran.mc(
  map_resid$mean_post_residual,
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
    #low = "blue",
    #mid = "white",
    #high = "red",
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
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

# # matching Residual map
# lisa_colors <- c(
#   "High-High"       = "#B2182B",
#   "Low-Low"         = "#2166AC",
#   "High-Low"        = "#D6604D",
#   "Low-High"        = "#67A9CF",
#   "Not Significant" = "#E6E6E6"
# )
# 
# # Standard from GeoDa
# lisa_colors <- c(
#   "High-High"       = "#FF0000",
#   "Low-Low"         = "#0000FF",
#   "High-Low"        = "#F4ADA8",
#   "Low-High"        = "#A7ADF9",
#   "Not Significant" = "#EEEEEE"
# )

# Muted Standard from GeoDa
lisa_colors <- c(
  "High-High"       = "#C9514E",
  "Low-Low"         = "#4A6FB0",
  "High-Low"        = "#E9B3AE",
  "Low-High"        = "#AFBCDD",
  "Not Significant" = "gray90"
)

(p_map_lisa <- ggplot(map_resid) +
    geom_sf(
      aes(fill = lisa_cluster),
      color = NA
    ) +
    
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
      linewidth = 0.9
    ) +
    
    geom_sf(
      data = shp_muni_matopiba,
      fill = NA,
      color = "grey30",
      linewidth = 0.4
    ) +
  
    ## Muted, consistent LISA colors
    scale_fill_manual(
      values = lisa_colors,
      breaks = c(
        "High-High",
        "Low-Low",
        "High-Low",
        "Low-High",
        "Not Significant"
      ),
      drop = FALSE,
      name = "LISA Cluster"
    ) +
  
  labs(
    #title = "LISA Cluster Map: 2013 Residuals"#,
    #subtitle = "KNN (k = 5), p < 0.05"
  ) +
    
    ## PNAS-style theme
    theme_void(base_family = "Arial") +
    
    theme(
      ## Legend title
      legend.title = element_text(
        family = "Arial",
        size = 10,
       # face = "bold",
        color = "#333333"
      ),
      
      ## Legend labels
      legend.text = element_text(
        family = "Arial",
        size = 9,
        color = "#333333"
      ),
      
      ## Legend placement
      legend.position = "right",
      
      ## Legend spacing
      legend.key.height = unit(0.45, "cm"),
      legend.key.width = unit(0.45, "cm"),
      
      ## Background
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      ## Margins
      plot.margin = margin(5, 5, 5, 5),
      
      ## Map title
      plot.title = element_text(
        family = "Arial",
        size = 11,
        face = "bold",
        color = "#333333",
        hjust = 0.5,
        margin = margin(b = 8)
      ),
      
      ## Center title relative to the entire plot
      plot.title.position = "plot",
    ) 
    
)

# 8) Save & Arrange Figures -----

## 8.1a) Table with model findings (Table 1) ----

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

confint(m_2y_sum_event_cov, level = 0.95)
confint(m_2y_sum_event_cov, level = 0.90)

summary(m_attgt_dyn_x)
# save model summary

## save as word table 
save_as_docx(table_summary, path = file.path(folder_fig, "_table_modelresults.docx"))

## save as PNG
save_as_image(
  table_summary,
  file.path(folder_fig, "_table_modelresults.png"),
  scale = 3
)

## 8.1b) Table with p-values for 2 x T --------
library(tibble)

year_results <- coeftable(m_2y_sum_event_cov) %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  filter(grepl("year::", term)) %>%
  mutate(
    year = as.numeric(sub(".*year::([0-9]{4}).*", "\\1", term))
  ) %>%
  select(
    term,
    year,
    estimate = Estimate,
    std_error = `Std. Error`,
    p_value = `Pr(>|t|)`
  )

ci <- confint(m_2y_sum_event_cov, level = 0.95) %>%
  as.data.frame() %>%
  rownames_to_column("term")

year_results <- year_results %>%
  left_join(ci, by = "term") %>%
  arrange(year)

print(year_results)
## 8.2) Event Study Plot (Figure 5) -----

## plot and edit title 


## save 
png(
  filename = file.path(folder_fig, "_fig5a_eventstudy_area_2y_95.png"),
  width = 7.5,
  height = 5,
  units = "in",
  res = 600
)

# plot
iplot(
  m_2y_sum_event_cov,
  
  # Title and labels
  # main = "2xT Event Study: 2-Year Cumulative Soybean Area Increases between \nInternational Trade through TNCs and Domestic Trade",
  main = "",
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
  filename = file.path(folder_fig, "_fig5b_eventstudy_area_2y_90.png"),
  width = 7.5,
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

## 8.3) SI Figure with Full Model Residuals & 2013 Residual Map & 2013 LISA  ----

### 8.3.1) Standardize panel appearance ------

theme_panel <- theme(
  plot.tag = element_text(
    family = "Arial",
    size = 14,
    face = "bold",
    color = "black"
  ),
  
  plot.tag.position = c(0.02, 0.98),
  
  plot.margin = margin(5, 5, 5, 5),
  
  plot.background = element_rect(
    fill = "white",
    color = NA
  )
)

### 8.3.2) Top row: Diagnostic plots (A, B, C) ----
p_top <- (
  p_hist |
    p_qq |
    p_resid
) +
  plot_layout(
    ncol = 3,
    widths = c(1, 1, 1)
  )


### 8.3.3) Bottom row: Spatial maps (D, E) ------

p_bottom <- (
  p_map_resid |
    p_map_lisa
) +
  plot_layout(
    ncol = 2,
    widths = c(1, 1)
  )


### 8.3.4) Combine all panels -------

p_final_residuals <- (
  p_top /
    p_bottom
) +
  
  plot_layout(
    heights = c(1, 1.8)
  ) +
  
  plot_annotation(
    tag_levels = "A"
  ) &
  
  theme_panel


### 8.3.5) Display final figure ------

p_final_residuals


### 8.3.6) Export high-resolution PNG -------
ggsave(
  filename = file.path(
    folder_fig,
    "_SIFig_Residual_Diagnostics_Maps_18x22.png"
  ),
  plot = p_final_residuals,
  width = 22,
  height = 18,
  units = "cm",
  dpi = 600,
  bg = "white"
)

### 8.3.7) Export vector PDF ----
ggsave(
  filename = file.path(
    folder_fig,
    "_SIFig_Residual_Diagnostics_Maps.pdf"
  ),
  plot = p_final_residuals,
  width = 12,
  height = 9,
  units = "in",
  device = cairo_pdf,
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

# print p-value
m_attgt_table$tidy

# Add p-values and test statistics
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

table_summary_2x2_2xT_DynDiD
# save model summary

## save as word table 
save_as_docx(table_summary_2x2_2xT_DynDiD, path = file.path(folder_fig, "_table_modelresults_wDynDid.docx"))

## save as PNG
save_as_image(
  table_summary_2x2_2xT_DynDiD,
  file.path(folder_fig, "_table_modelresults_2x2_2xT_DynDid.png"),
  scale = 3
)

## 8.5) Robustness checks -------

### 8.5.1) SI Table for Annual vs. 2-Year --------
table_event_1y_vs_2y <- modelsummary(
  list(
    "Annual Area Event-Study" = m_1y_sum_event_cov,
    "2-Year Sum Area Event-Study" = m_2y_sum_event_cov
  ),
  output = "flextable",
  stars = c('.' = .1, '*' = .05, '**' = .01),
  )

save_as_docx(table_event_1y_vs_2y, 
             path = file.path(folder_fig, "_table_modelresults_wDynDidtable_event_1y_vs_2y.docx"))

### 8.5.2) SI Table for 1-Year FE vs MLM ----
# table_1y_fe_vs_mlm <- modelsummary(
#   list(
#     "1-Year FE with SE clustered on Muni and Cov x Post" = m_1y_sum_twfe_clust_covpost,
#     "1-Year MLM" = m_1y_sum_mlm
#   ),
#   output = "flextable",
#   stars = c('.' = .1, '*' = .05, '**' = .01))

table_1y_fe_vs_mlm <- modelsummary(
  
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
  output = "flextable",
  stars = c('.' = .1, '*' = .05, '**' = .01)
)

save_as_docx(table_1y_fe_vs_mlm, 
             path = file.path(folder_fig, "_table_1y_fe_vs_mlm.docx"))


### 8.5.3) SI Figure for Honest DiD ----
ggsave(
  filename = file.path(
    folder_fig,
    "_SIFig_Robustness_90.png"
  ),
  plot = p_cs_robustness_90,
  width = 9,
  height = 6,
  dpi = 600,
  #units = "cm",
  bg = "white"
)

ggsave(
  filename = file.path(
    folder_fig,
    "_SIFig_Robustness_95.png"
  ),
  plot = p_cs_robustness_95,
  width = 9,
  height = 6,
  dpi = 600,
  #units = "cm",
  bg = "white"
)

### 8.5.3) SI Table for Honest DiD ----
str(table_honestdid)

# save robust_ci as flextable instead
table_honestdid <- robust_ci %>%
  select(lb, ub, Mbar) %>%
  mutate(
    across(c(lb, ub), ~ round(.x, 2))
  ) %>%
  flextable::flextable() %>%
  flextable::set_header_labels(
    lb = "Lower Bound",
    ub = "Upper Bound",
    Mbar = "Relative Magnitude"
  ) %>%
  flextable::set_caption(
    caption = "HonestDiD Sensitivity Analysis: 2-Year Soybean Area"
  ) %>%
  flextable::align(
    align = "center",
    part = "all"
  ) %>%
  flextable::theme_booktabs() %>%
  flextable::autofit()

save_as_docx(table_honestdid, 
             path = file.path(folder_fig, "_table_honestdid.docx"))

