# Name: 4_3_PlotDiDGroups.R
# Purpose: Recreated manuscript figure by mapping groups and by creating line and violin plots
# Created On: 12/18/26
# Last Edited: 12/29/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Libraries & Set Paths and Constants ------------------------------------

library(ggplot2)
library(dplyr)
library(sf)
library(scales)
library(patchwork)
library(ggspatial)

folder_source <- "../Data_Source/"
folder_derived <- "../Data_Derived/" 
folder_fig <- "../Figures/"

# 1) Map ----------

## 1.0) Load Data -----
# load data from 00_GetShapefiles.R 
load(file.path(folder_derived, "land_trans_shp.RData"))

## Load MATOPIBA outline 
shp_muni_matopiba <- readRDS(file.path(folder_derived, "shp_muni_matopiba.rds"))

## Load df of groups 
df_did_data <- readRDS(file.path(folder_derived, "df_did_appendeddata.rds")) 


## 1.1) Clean & Join ------
# get df of alltime
df_map_did_data <- df_did_data %>%
  filter(
    group_alltime %in% c("A", "B")
  ) %>%
  distinct(muni_id, group_alltime) %>% 
  rename(code_muni = muni_id)

sf_map_alltime_munis <- shp_muni_cerrado_wholemuni %>%
  left_join(
    df_map_did_data,
    by = "code_muni"
  )

### 1.1.2) Get Lat/Long of 'sf' file -----
# Step 1: Transform to a projected CRS appropriate for Brazil - get from EPSG4674
sf_projected <- st_transform(sf_map_alltime_munis, 5880)

# Step 2: Calculate centroids
centroids <- st_centroid(sf_projected)

# Step 3: Transform centroids back to geographic coordinates
centroids <- st_transform(centroids, 4674)

# Step 4: Extract longitude and latitude
coords <- st_coordinates(centroids)

# Step 5: Add coordinates to original sf dataframe
sf_map_alltime_munis <- sf_map_alltime_munis %>%
  mutate(
    longitude = coords[, 1],
    latitude = coords[, 2]
  )

saveRDS(
  sf_map_alltime_munis,
  file.path(file.path(folder_derived, "sf_map_alltime_munis.rds"))
)

## 1.2) Plot Maps-------

# Set colors 
color_A <- "goldenrod"
color_B <- "firebrick4"

color_A <- "#747C9D"
color_B <- "#C3A17B"

colors_groups <- c(
  "A" = color_A,
  "B" = color_B
)

# Count municipalities by group
n_B <- sum(sf_map_alltime_munis$group_alltime == "B", na.rm = TRUE)
n_A <- sum(sf_map_alltime_munis$group_alltime == "A", na.rm = TRUE)

# Plot
(p_map <- ggplot() +
  # Municipalities
  # geom_sf(
  #   data = sf_map_alltime_munis,
  #   aes(fill = group_alltime)#,
  #   #color = NA
  # ) +
  geom_sf(
    data = sf_map_alltime_munis,
    aes(fill = group_alltime),
    color = "grey65",
    linewidth = 0.08
  )+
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
    linewidth = 0.2
  ) +
  
  scale_fill_manual(
    values = colors_groups,
    breaks = c("B", "A"),
    labels = c("B", "A"),
    na.value = "white"
  ) +
  
  # labs(
  #   fill = "Group",
  #   title = "Municipalities in Exporting (B) and Domestic (A) Groups",
  #   subtitle = paste0(
  #     "Municipality Counts: Group B = ", scales::comma(n_B),
  #     " | Group A = ", scales::comma(n_A))
  #   ) +
    
    labs(fill = "Group") +
  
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
  
  theme_void()
)

### 1.2.2) Get Counts --------
# get counts - SLOW
# sf_map_alltime_munis %>% count(group_alltime)

# rename alltime & 1-year for DiD
df_did_data <- df_did_data %>% 
  filter(
    group_alltime %in% c("A", "B")
  )

ls_munis_AB <- df_did_data %>% 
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

# Plot
(p_mean <- ggplot(
  df_summary,
  aes(x = year, y = mean_soy, color = group_alltime)
) +
  geom_line(linewidth = 0.65) +
  geom_point(size = 1.5) +
  # geom_vline(
  #   xintercept = 2012,
  #   linetype = "dashed"
  # ) +
    geom_vline(
      xintercept = 2012,
      linetype = "dashed",
      linewidth = 0.35,
      color = "red"
    )+
  scale_color_manual(
    values = colors_groups,
    breaks = c("B", "A"),
    labels = c("B", "A"),
  ) +
  scale_x_continuous(breaks = seq(2007, 2017, by = 2)) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    x = NULL,
    y = "Mean 2-Year Soybean Area (ha)",
    color = "Group"
  ) +
  #theme_classic(base_size = 12)
    theme_classic(base_size = 9) +
    theme(
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9),
      axis.line = element_line(linewidth = 0.3),
      axis.ticks = element_line(linewidth = 0.3)
    )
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
  # geom_violin(
  #   position = position_dodge(width = 0.8),
  #   trim = TRUE,
  #   alpha = 0.5
  # ) +
  geom_violin(
    position = position_dodge(width = 0.8),
    trim = TRUE,
    alpha = 0.75,
    linewidth = 0.3,
    color = "grey30"
  )+
  scale_fill_manual(
    values = colors_groups,
    breaks = c("B", "A"),
    labels = c("B", "A"),
  ) +
  scale_x_discrete(
    breaks = as.character(
      seq(2007, 2017, by = 2)
    )
  ) +
  #scale_y_continuous(labels = label_comma()) +
  scale_y_log10(labels = scales::comma)+
  labs(
    x = "Year",
    y = "2-Year Soybean Area (ha)",
    fill = "Group"
  ) +
  #theme_classic(base_size = 12))
  theme_classic(base_size = 9) +
  theme(
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 9),
    axis.line = element_line(linewidth = 0.3),
    axis.ticks = element_line(linewidth = 0.3)
  )
)

# 4) Combine & Save -----
# # Combine plots using patchwork 
# (p_fig <- 
#     (p_map | (p_mean / p_dist)) +
#     plot_layout(
#       widths = c(1.2, 1),
#       guides = "collect"
#     ) &
#     theme(legend.position = "bottom")
# )
# 
# # Save 
# ggsave(
#   filename = "../Figures/_Figure4.png",
#   plot = p_fig,
#   width = 12,
#   height = 7,
#   units = "in",
#   dpi = 600,
#   bg = "white"
# )

# Suppress legends in the map and mean plot
p_map <- p_map +
  theme(legend.position = "none")

p_mean <- p_mean +
  theme(legend.position = "none")

# Keep one legend in the violin plot
p_dist <- p_dist +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 8),
    legend.key.size = grid::unit(3, "mm")
  )

# Combine plots
# 4) Combine & Save -----

# Collect legends into one centered legend
# Keep map and line plot legends; remove violin legend
p_map  <- p_map + labs(fill = "Group")
p_mean <- p_mean + labs(color = "Group")
p_dist <- p_dist + guides(fill = "none")

# Combine plots with centered legends at bottom
(p_fig <-
    (p_map | (p_mean / p_dist)) +
    plot_layout(
      widths = c(1.2, 1),
      guides = "collect"
    ) &
    theme(
      legend.position = "bottom",
      legend.justification = "center",
      legend.box.just = "center",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8),
      legend.key.size = grid::unit(4, "mm"),
      legend.spacing.x = grid::unit(2, "mm")
    )
)

ggsave(
  filename = file.path(folder_fig, "_Figure4_18x22.png"),
  plot = p_fig,
  width = 22,
  height = 18,
  units = "cm",
  dpi = 600,
  bg = "white"
)
