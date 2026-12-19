# Name: xx_4_3_PlotDiDGroups.R
# Purpose: Recreated manuscript figure by mapping groups and by creating line and violin plots
# Created On: 12/18/26
# Last Edited: 12/18/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Libraries & Set Paths and Constants ------------------------------------

library(ggplot2)
library(dplyr)
library(sf)
library(scales)
library(patchwork)

# 1) Map ----------

## 1.0) Load Data -----
# load data from 00_GetShapefiles.R 
load("../Data_Derived/land_trans_shp.RData")

## Load MATOPIBA outline 
shp_muni_matopiba <- readRDS("../Data_Derived/shp_muni_matopiba.rds")

## Load df of groups 
df_did_data <- readRDS("../Data_Derived/df_did_appendeddata.rds") 


## 1.1) Clean & Join ------
# get df of alltime
df_map_did_data <- df_did_data %>%
  filter(
    group_alltime %in% c("A", "E")
  ) %>%
  distinct(muni_id, group_alltime) %>% 
  rename(code_muni = muni_id)

sf_map_alltime_munis <- shp_muni_cerrado_wholemuni %>%
  left_join(
    df_map_did_data,
    by = "code_muni"
  )


## 1.2) Plot Maps-------

# Set colors 
color_A <- "goldenrod"
color_E <- "firebrick4"

colors_groups <- c(
  "A" = color_A,
  "E" = color_E
)

# Count municipalities by group
n_E <- sum(sf_map_alltime_munis$group_alltime == "E", na.rm = TRUE)
n_A <- sum(sf_map_alltime_munis$group_alltime == "A", na.rm = TRUE)

# Plot
p_map <- ggplot() +
  # Municipalities
  geom_sf(
    data = sf_map_alltime_munis,
    aes(fill = group_alltime)#,
    #color = NA
  ) +
  
  # # Cerrado boundary
  # geom_sf(
  #   data = shp_cerr,
  #   fill = NA,
  #   color = "grey50",
  #   linewidth = 0.3
  # ) +
  
  # State outline
  geom_sf(
    data = shp_mt_state,
    fill = NA,
    color = "grey20",
    linewidth = 0.6
  ) +
  geom_sf(
    data = shp_muni_matopiba,
    fill = NA,
    color = "grey20",
    linewidth = 0.6
  ) +
  
  scale_fill_manual(
    values = colors_groups,
    breaks = c("E", "A"),
    na.value = "white"
  ) +
  
  labs(
    fill = "Group",
    title = "Municipalities in Exporting (E) and Domestic (A) Groups",
    subtitle = paste0(
      "Municipality Counts: Group E = ", scales::comma(n_E),
      " | Group A = ", scales::comma(n_A))
    ) +
  
  theme_void()

### 1.2.2) Get Counts --------
# get counts - SLOW
# sf_map_alltime_munis %>% count(group_alltime)

# rename alltime & 1-year for DiD
df_did_data <- df_did_data %>% 
  filter(
    group_alltime %in% c("A", "E")
  )

ls_munis_AE <- df_did_data %>% 
  select(muni_id, group_alltime) %>% 
  unique()

# 2) Line Plot -------
# NOTE: Hard-Coded for 2-year

# Calculate summary statistics for each group and year
df_summary <- df_did_data %>%
  group_by(year, group_alltime) %>%
  summarise(
    mean_soy = mean(soy_area_2yr_sum, na.rm = TRUE),
    #q25 = quantile(soy_area_2yr, 0.25, na.rm = TRUE),
    #q75 = quantile(soy_area_2yr, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

# Group colors
group_colors <- c("A" = "goldenrod", "E" = "firebrick4")


# Plot
(p_mean <- ggplot(
  df_summary,
  aes(x = year, y = mean_soy, color = group_alltime)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(
    xintercept = 2012,
    linetype = "dashed"
  ) +
  scale_color_manual(
    values = colors_groups,
    breaks = c("E", "A")) +
  scale_x_continuous(breaks = 2007:2017) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    x = NULL,
    y = "Mean 2-Year Soybean Area (ha)",
    color = "Group"
  ) +
  theme_classic(base_size = 12)
)

# 3) Violin Plot -------
(p_dist <- ggplot(
  df_did_data,
  aes(
    x = factor(year),
    y = soy_area_2yr_sum,
    fill = group_alltime
  )
) +
  geom_violin(
    position = position_dodge(width = 0.8),
    trim = TRUE,
    alpha = 0.5
  ) +
  scale_fill_manual(
    values = colors_groups,
    breaks = c("E", "A")) +
  #scale_y_continuous(labels = label_comma()) +
  scale_y_log10(labels = scales::comma)+
  labs(
    x = "Year",
    y = "2-Year Soybean Area (ha)",
    fill = "Group"
  ) +
  theme_classic(base_size = 12))

# 4) Combine & Save -----
# Combine plots using patchwork 
(p_fig <- 
    (p_map | (p_mean / p_dist)) +
    plot_layout(
      widths = c(1.2, 1),
      guides = "collect"
    ) &
    theme(legend.position = "bottom")
)

# Save 
ggsave(
  filename = "../Figures/_Figure4.png",
  plot = p_fig,
  width = 12,
  height = 7,
  units = "in",
  dpi = 600,
  bg = "white"
)
