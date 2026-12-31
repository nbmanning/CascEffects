# title: 2_Figure1_ConceptualMap.R
# author: Nick Manning
# purpose: Plot trade between US/Brazil as exporters and EU/China as importers 

# Created: Dec 2026
# Last Updated: Dec 2026

# REQUIRES:
## ../Data_Derived/prod_price_area_yield_exports.RData 
### from 1_Data_Import_Clean.R

## ../Data_Source/FAOSTAT_BrUS_2000_2020_ExportQuantity.csv" 
### Soybean export quantity data from FAOSTAT, available at https://www.fao.org/faostat/en/#data/TM

## ../Data_Derived/land_trans_tosoy_df.RData 
### cleaned MapBiomas data, from 00_GetShapefiles.R

## ../Data_Derived/land_trans_toclasses_df.RData 
### cleaned MapBiomas data, from 00_GetShapefiles.R

## ../Data_Source/Terrabrasilis_CerradoDeforestation.csv
### A CSV of Cerrado deforestation data from Brazil's INPE (National Institute for Space Research) - PRODES, available from https://terrabrasilis.dpi.inpe.br/app/dashboard/deforestation/biomes/cerrado/increments

## ../Data_Source/Terrabrasilis_CerradoDeforestation.csv
### A CSV of several species and their Cerrado habitats (km2) and probabilities of persistence from Green et al., 2019 Table S4, available at: https://www.pnas.org/doi/suppl/10.1073/pnas.1905618116/suppl_file/pnas.1905618116.sapp.pdf

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())
getwd()

# 0: Load Libraries & Set Constants and Paths ------

### Libraries ###
library(ggplot2)
library(dplyr)
library(stringr)
library(terra)
library(patchwork)
library(grid)
library(sf)
library(tigris)
library(rnaturalearth)

## Paths ###
# NOTE: Users should change these to their local file structure
folder_source <- "../Data_Source/"
folder_derived <- "../Data_Derived/"
folder_figures <- "../Figures/"

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # 

# 1: Load basemap of countries/regions ----- 
# Get world map
world <- ne_countries(scale = "medium", returnclass = "sf")

# Assign colors to highlighted countries
world <- world %>%
  mutate(group = case_when(
    admin == "Brazil" ~ "Brazil",
    admin == "United States of America" ~ "USA",
    admin == "China" ~ "China",
    admin %in% c("Austria", "Belgium", "Bulgaria", "Croatia",
                   "Cyprus", "Czechia", "Denmark", "Estonia",
                   "Finland", "France", "Germany", "Greece",
                   "Hungary", "Ireland", "Italy", "Latvia",
                   "Lithuania", "Luxembourg", "Malta",
                   "Netherlands", "Poland", "Portugal",
                   "Romania", "Slovakia", "Slovenia",
                   "Spain", "Sweden"
                 ) ~ "EuropeUnion",
    TRUE ~ "Other"
  ))


# 2: Load sub-regions (US-MW and Cerrado) -------- 

options(tigris_use_cache = TRUE)

## 2.1: US-MW -------
# set abbrevations 
mw_st_abv <- c("ND", "SD", "NE","KS", "MO", "IA", "MN", "WI", "IL", "IN", "OH", "MI")

# Get all US states
states <- tigris::states(cb = TRUE, year = 2024) %>%
  st_transform(5070)

# Filter to US Midwest
states_mw <- states %>%
  filter(STUSPS %in% mw_st_abv)

# dissolve
states_mw_diss <- states_mw %>%
  summarise()

## 2.2 Cerrado ------

# load from previous script 00_GetShapefiles
load(file = file.path(folder_derived, "land_trans_shp.RData"))


# 3: Create map with flows  -----

## 3.1: Prep Data ----
# Extract USA
world_us <- world %>%
  filter(group == "USA")

# Extract Brazil
world_br <- world %>%
  filter(group == "Brazil")

# Extract China
world_china <- world %>%
  filter(group == "China")

# Dissolve EU countries into one polygon - have to scale first to not include French Guiana
europe_box <- st_bbox(c(xmin = -32, ymin = 27, xmax = 45, ymax = 72),
                      crs = st_crs(world))

world_eu_diss <- world %>%
  filter(group == "EuropeUnion") %>%
  st_geometry() %>%
  st_crop(europe_box) %>%
  st_union() %>%
  st_as_sf()

# Remove EU, China, USA, and Brazil from basemap
world_basemap <- world %>%
  filter(!group %in% c("EuropeUnion", "China", "USA", "Brazil"))

## 3.2: Plot Map -----

# Define map colors
col_land <- "gray90"
col_dest <- "thistle3"         # EU and China
col_us <- "lemonchiffon2"      # USA
col_br <- "lightcyan2"        # Brazil
col_mw <- "darkgoldenrod"      # US-Midwest
col_cerr <- "steelblue4"      # Cerrado
col_line <- "grey45"          # USA and Brazil outlines
col_flow_us <- "chocolate3"   # US-Midwest flow arrows
col_flow_br <- "darkseagreen4" # Cerrado flow arrows

# Define additional outline colors
col_mw_line <- "darkgoldenrod4"
col_cerr_line <- "steelblue4"

# Define destination fill and outline transparency
destination_fill <- scales::alpha(col_dest, 0.7)
destination_color <- scales::alpha(col_dest, 0.9)

flow <- function(from, to, width, col, curv, linetype = "solid") {
  annotate("curve",
           x = from[1], y = from[2], xend = to[1], yend = to[2],
           curvature = curv, colour = col, linewidth = width,
           linetype = linetype,
           lineend = "butt",
           arrow = grid::arrow(length = grid::unit(0.12 + 0.05 * width, "cm"),
                               angle = 25, type = "closed"),
           arrow.fill = col)
}

# Flow widths 
# To scale to volume: width = 2.2 * volume / max(volume)
w_us_eu <- 0.15
w_us_cn <- 1.3
w_br_eu <- 0.27
w_br_cn <- 1.7

# Create map
(fig_map_conceptual <- ggplot() +
  
  # Basemap excluding EU, China, USA, and Brazil
  geom_sf(
    data = world_basemap,
    fill = col_land,
    color = "white",
    linewidth = 0.15
  ) +
  
  # Dissolved EU polygon
  geom_sf(
    data = world_eu_diss,
    fill = destination_fill,
    color = destination_color,
    linewidth = 0.4
  ) +
  
  # China (same fill and outline as EU)
  geom_sf(
    data = world_china,
    fill = destination_fill,
    color = destination_color,
    linewidth = 0.4
  ) +
  
  # USA
  geom_sf(
    data = world_us,
    fill = col_us,
    color = col_line,
    linewidth = 0.5
  ) +
  
  # Brazil
  geom_sf(
    data = world_br,
    fill = col_br,
    color = col_line,
    linewidth = 0.5
  ) +
  
  # Dissolved US-Midwest region
  geom_sf(
    data = states_mw_diss,
    fill = col_mw,
    color = col_mw_line,
    linewidth = 0.2
  ) +
  
  # Dissolved Cerrado region
  geom_sf(
    data = shp_br_cerr,
    fill = col_cerr,
    color = col_cerr_line,
    linewidth = 0.2
  ) +
  # Flows: start inside the Midwest and Cerrado
  # from, to, width, col, curve
  flow(c(-95, 42),  c(10, 50),  w_us_eu, col_flow_us, -0.30) +
  flow(c(-95, 42),  c(105, 35), w_us_cn, col_flow_us, -0.30) +
  flow(c(-48, -13), c(10, 50),  w_br_eu, col_flow_br, -0.25) +
  flow(c(-48, -13), c(105, 35), w_br_cn, col_flow_br, -0.25) +
  
  # US-Midwest to Cerrado (dotted connection)
  flow(c(-95, 42), c(-65, -17), 0.5, "grey40", 0.80, "dotdash") +
  
  # Map extent
  coord_sf(
    crs = 4326,
    xlim = c(-170, 180),
    ylim = c(-55, 80),
    expand = FALSE
  ) +
  
  theme_void() +
  theme(
    legend.position = "none"
  )
)

## 3.3) Save ------

ggsave(file.path(folder_figures, "_Figure1_ConceptualMap.pdf"), fig_map_conceptual,
       width = 17.8, height = 6.9, units = "cm", device = cairo_pdf)

ggsave(file.path(folder_figures, "_Figure1_ConceptualMap_9x9.png"), fig_map_conceptual,
       width = 9, height = 9, units = "cm", dpi = 600)

