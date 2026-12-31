# Section 00: Script Details ----------------

# title: 2_Figure2_LinePlots.R
# author: Nick Manning
# purpose: Import the data from 1_data_import_clean.R and change the years to
# represent the similar harvests temporally (e.g. US harvests before Brazil;
# 2012 US Harvest + 2012-2013 US Market Year --> 2012-2013 US Harvest+MY; 2012-2013 Brazil
# Harvest + MY --> 2012-2013 Harvest+MY) so we can compare the two 

# Description: Added a “Harvest + Market Year” variable then moved the Brazil year 
# to be the ending year (e.g. Brazil Year of Soybean Production 
# Stat = 2012, Brazil HMY = 2011-2012, USA HMY = 2012-2013) 

# Created: Feb 2024
# Last Updated: Dec 2025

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

### Plotting Constants ###
breaks <- c(2007, 2012, 2017)

col_US = "darkgoldenrod"
col_BR = "dodgerblue4"

col_pas = "purple"
col_soy = "green"
pt_us = 17 # triangle
pt_br = 16 # circle
pt_size = 4

### Paths ###
# NOTE: Users should change these to their local file structure
path_data_source <- "../Data_Source/"
path_data_derived <- "../Data_Derived/"
path_figures <- "../Figures/"

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # 

# create function that adds a market year column 
## NOTE: the {{}} is used to dynamically refer to the column specified by user rather than having it as a character
F_add_marketyear <- function(df, year_col, area_col){
  df <- df %>% 
    # create new column
    mutate(harvest_marketyr = paste0(as.character({{year_col}}), "-", as.character({{year_col}}+1))) %>% 
    # if country == BR, then harvest_yr equals the previous year
    mutate(harvest_marketyr = case_when(
      {{area_col}} == "Brazil" ~  paste0(as.character({{year_col}}-1), "-", as.character({{year_col}})),
      TRUE ~ harvest_marketyr
    )) 
  
  return(df)
}


# 1: Plot Line Plots -----

# load cleaned stats from previous script - see Section 00 for details
load(paste0(path_data_derived, "prod_price_area_yield_exports.RData"))

## 1.0 : Create Plotting Function --------
F_plot_harvestMY <- function(df, x_var, y_var, group_var, title, subtitle, y_axis_title) {
  ggplot(df, aes(x = {{x_var}}, y = {{y_var}}, group = {{group_var}})) +
    
    # set line and color shape based on fxn input (probably "country")
    geom_line(aes(color = {{group_var}})) + 
    geom_point(aes(color = {{group_var}}, shape = {{group_var}}), size = pt_size) +
    
    # create a vertical dashed line on the 2012-2013 harvest season
    geom_vline(aes(xintercept = "2012-2013"), color = "red", linetype = "dashed", linewidth = 0.5) +
    theme_bw() +
    
    # set up legend manually 
    scale_color_manual(
      name = "Country",
      values = c(US = col_US, Brazil = col_BR),
      breaks = c("US", "Brazil")
    ) +
    scale_shape_manual(
      name = "Country",
      values = c(US = pt_us, Brazil = pt_br),
      breaks = c("US", "Brazil")
    ) +
    
    # add labels
    labs(
      title = title,
      subtitle = subtitle,
      x = "",
      y = y_axis_title
    ) +
    
    # adjust theme to turn labels vertical and remove legend for plotting fxn
    theme(
      axis.text.x = element_text(angle = 90, vjust = 0.8),
      legend.position = "none"
    )
}

## 1.1: Production --------

# add Harvest + Market Year Variable
df2_prod_USMW_BRCerr <- F_add_marketyear(df_prod_USMW_BRCerr, yr, country)
df2_prod_USBR <- F_add_marketyear(df_prod_USBR, yr, country)


y_upper <- max(df2_prod_USBR$prod/1000000)
y_lower <- min(df2_prod_USMW_BRCerr$prod/1000000)
y_limits <- range(y_lower, y_upper)

### 1.1.1: Regional (US-MW & Cerrado) -----

# plot 
(p_prod_regional <-
    ggplot(df2_prod_USMW_BRCerr, aes(x = harvest_marketyr, y = prod/1000000, group = country)) +
    geom_point(aes(color = country, shape = country), size = pt_size) +
    geom_line(aes(color = country)) + 
    ylim(y_limits) + # use NA for lower limits
    geom_vline(aes(xintercept = "2012-2013"), color = "red", linetype = "dashed", linewidth = 0.5) +
    theme_bw() +
    
    scale_color_manual(
      name = "Country",
      values = c(US = col_US, Brazil = col_BR),
      breaks = c("US", "Brazil")
    ) +
    scale_shape_manual(
      name = "Country",
      values = c(US = pt_us, Brazil = pt_br), # 16 = filled circle, 17 = filled triangle
      breaks = c("US", "Brazil")
    ) +
    scale_x_discrete() +
    
    labs(
      title = "Annual Regional Soybean Production",
      subtitle = "Data Sources: USDA-NASS & SIDRA",
      x = "",
      y = "Reg. Production (Mmt)"
    ) +
    
    theme(axis.text.x = element_text(angle = 90, vjust = 0.8))  # keep legend on one plot for the final graph

)



### 1.1.2: National (US & BR) ----------

# Plotted manually so we can compare axes more easily
(p_prod_national <- 
    ggplot(df2_prod_USBR, aes(x=harvest_marketyr, y=prod/1000000, group = country)) +
   geom_point(aes(color = country, shape = country), size = pt_size) +
   geom_line(aes(color = country)) + 
    ylim(y_limits) +  # Use NA for the lower limit
    geom_vline(aes(xintercept = "2012-2013"), color = "red",
               linetype="dashed", linewidth=0.5)+
    theme_bw()+
    scale_color_manual(
      name = "Country",
      values = c(
        US = col_US,
        Brazil = col_BR),
      breaks = c("US", "Brazil"),
    )+
   scale_shape_manual(
     name = "Country",
     values = c(US = pt_us, Brazil = pt_br),
     breaks = c("US", "Brazil")
   ) +
    scale_x_discrete()+
    labs(
      title = "Annual National Soybean Production",
      subtitle = "Data Sources: USDA-NASS & SIDRA",
      x = "",
      y = "Natl. Production (Mmt)"
    )+
   
    theme(axis.text.x = element_text(angle = 90, vjust = 0.8),
          legend.position = "bottom",
          legend.text = element_text(size = 20),
          legend.title = element_text(size = 20)
    )
)


## 1.2: Exports -------

### 1.2.1: Export Quantity (World) -------
# import csv of export quantities from FAOSTAT
exports_usbr <-read.csv(paste0(path_data_source, "FAOSTAT_BrUS_2000_2020_ExportQuantity.csv"))
exports_usbr<- exports_usbr %>% 
  select(Area, Year, Element, Value) %>% 
  filter(Year >= 2007 & Year <= 2017)

# change to USA for consistency
exports_usbr$Area <- str_replace(exports_usbr$Area, "United States of America", "US")

# add MY
exports2_usbr <- F_add_marketyear(exports_usbr, Year, Area)

# plot
(p_exportqty_usbr_toworld <- F_plot_harvestMY(
  df = exports2_usbr, 
  x_var = harvest_marketyr, y_var = Value/1000000, group_var = Area,
  title = "Annual Soybean Export Quantity to World",
  subtitle = "Data Source: FAOSTAT",
  y_axis_title = "Natl. Export Quantity (Mmt)"
))


## 1.3: Yield -------

### 1.3.1 Regional Yield ------
df2_yield_USMW_BRCerr <- F_add_marketyear(df_yield_USMW_BRCerr, yr, country)

# plot
(p_yield_usmwbrcerr <- F_plot_harvestMY(
  df = df2_yield_USMW_BRCerr, 
  x_var = harvest_marketyr, y_var = yield/1000, group_var = country,
  title = "Annual Regional Soybean Yield",
  subtitle = "Data Sources: USDA-NASS & SIDRA",
  y_axis_title = "Reg. Yield (1000 kg/ha)"
))


## 1.4: Area (Regional) ------------

### 1.4.1 Area Harvested ---------

# add Market Year
df2_area_h_USMW_BRCerr <- F_add_marketyear(df_area_h_USMW_BRCerr, yr, country)

# plot
(p_area_h_regional <- 
    ggplot(df2_area_h_USMW_BRCerr, aes(x=harvest_marketyr, y=area_harvested/1000000, group = country)) +
    geom_point(aes(color = country, shape = country), size = pt_size) +
    geom_line(aes(color = country)) + 
    geom_vline(aes(xintercept = "2012-2013"), color = "red",
               linetype="dashed", linewidth=0.5)+
    theme_bw()+
    scale_color_manual(
      name = "Country",
      values = c(
        US = col_US,
        Brazil = col_BR),
      breaks = c("US", "Brazil")
    )+
    scale_shape_manual(
      name = "Country",
      values = c(US = pt_us, Brazil = pt_br),
      breaks = c("US", "Brazil")
    ) +
    scale_x_discrete()+
    labs(
      title = "Annual Regional Soybean Area Harvested",
      subtitle = "Data Sources: USDA-NASS & SIDRA",
      x = "",
      y = "Reg. Area Harvested (Mha)"
    )+
    
    theme(legend.position="bottom",
          legend.text = element_text(size = 20),
          legend.title = element_text(size = 20))+
    theme(axis.text.x = element_text(angle = 90, vjust = 0.8)
    )
)


# 2: DATA NOT RELIANT ON AGRICULTURAL YEAR --------------------------------

## 2.1: Market Price -----

# plot 
(p_price_usmwbrcerr<-
   ggplot(df_price_USMW_BRCerr, aes(x=date, y=price)) +
   geom_point(aes(color = country, shape = country), size = pt_size) +
   geom_line(aes(color = country)) +  
   theme_bw()+
   scale_x_date(date_breaks = "1 year", date_labels = "%Y")+
   theme(axis.text.x = element_text(size = 6))+
   scale_color_manual(
     name = "Country",
     values = c(
       US = col_US,
       Brazil = col_BR),
     breaks = c("US", "Brazil"))+
  
    scale_shape_manual(
     name = "Country",
     values = c(US = pt_us, Brazil = pt_br),
     breaks = c("US", "Brazil")
   ) +
   geom_vline(aes(xintercept = as.Date("2012-07-01")), color = "red",linetype="dashed", linewidth=0.5, alpha = 0.5)+
   labs(
     title = "Monthly Price of Soybean",
     subtitle = "Data Sources: USDA-NASS & CEPEA",
     x = "",
     y = "Soybean Price (USD/bu)"
   )+
   
   theme(legend.position="none", legend.text = element_text(size = 12))+
   theme(axis.text.x = element_text(angle = 90, vjust = 0.8))
 
)

## 2.2: Land Conversion -------

br_int_yr <- 2012

labels2 <- paste(seq(2006, 2017, 1), seq(2007, 2018, 1), sep = "-")
breaks2 <- seq(2007, 2018, 1)

### 2.2.1: Land Conversion in the Cerrado --------

load(paste0(path_data_derived, "land_trans_tosoy_df.RData"))

# filter to time frame
df_trans_to_soy_BRCerr_muni <- df_trans_to_soy_BRCerr_muni %>% 
  filter(yr >= 2007 & yr <= 2017) %>% 
  mutate(to_level_4 = str_replace(to_level_4, "Soybeans", "Soy"))

# plot
(p_trans_tosoy <-
    ggplot(df_trans_to_soy_BRCerr_muni, aes(x=yr, y=trans/1000000, color = to_level_4)) +
    geom_point(size = pt_size, aes(shape = to_level_4)) +
    geom_line() + 
    geom_vline(aes(xintercept = br_int_yr), color = "red",
               linetype="dashed", linewidth=0.5)+
    
    scale_color_manual(
      name = "",
      values = c(
        Pasture = "darkgreen",
        Soy = "purple"),
      breaks = c("Pasture", "Soy"))+
    
    scale_shape_manual(
      name = "",
      values = c(Pasture = 15, Soy = 23),
      breaks = c("Pasture", "Soy")
    ) +

    scale_x_continuous(breaks = breaks2, labels = labels2)+
    
    theme_bw()+  
    labs(
      title = "Annual Cerrado Land Conversion to Pasture or Soy",
      subtitle = "Data Source: Aggregated from municipality-level MapBiomas",
      x = "",
      y = "Cerrado Land Conversion (Mha)"
    )+
    theme(
      #legend.position= c(0.9, 0.4), 
      legend.position = "bottom",    
      legend.title = element_blank())+
    theme(axis.text.x = element_text(angle = 90, vjust = 0.8))

)

### 2.2.2: Land Conversion of Other Classes in the Cerrado --------
# load(paste0(path_data_derived, "land_trans_toclasses_df.RData"))
# 
# # NOTE: Other Classes includes "Soy Beans", "Pasture",
# # "Other Temporary Crops", "Mosaic of Agriculture and Pasture",
# # "Sugar Cane", "Other Non Vegetated Area", "Coffee" ("Coffe"),
# # "Other Non Forest Natural Formation", "Citrus", and "Rice"
# 
# # filter to time frame
# df_trans_to_classes_BRCerr_muni <- df_trans_to_classes_BRCerr_muni %>% filter(yr >= 2007 & yr <= 2017)
# 
# # plot
# (p_trans_toclasses <-
#     ggplot(df_trans_to_classes_BRCerr_muni, 
#            aes(x=yr, y=trans/1000000)) +
#     geom_line(color = col_BR) + 
#     geom_point(color = col_BR, size = pt_size) +
#     geom_vline(aes(xintercept = br_int_yr), color = "red",
#                linetype="dashed", linewidth=0.5)+
#     theme_bw()+  
#     scale_x_continuous(breaks = seq(2000, 2017, 1), labels = seq(2000, 2017, 1))+
#     
#     labs(
#       title = "Annual Cerrado Land Conversion to Soy & Other Non-Native Cover",
#       subtitle = "Aggregated from municipality-level MapBiomas",
#       x = "",
#       y = "Cerrado Land Conversion (Mha)"
#     )+
#     
#     theme(legend.position="none")+
#     theme(axis.text.x = element_text(angle = 90, vjust = 0.8))
# )

## 2.3 TerraBrasilis Deforestation --------
# import TerraBrasilis - PRODES CSV: https://terrabrasilis.dpi.inpe.br/app/dashboard/deforestation/biomes/cerrado/increments
df_trans_deforest <- read.csv(paste0(path_data_source, "Terrabrasilis_CerradoDeforestation.csv"))

# filter to only 2007-2017
df_trans_deforest <- df_trans_deforest %>% filter(year >= 2007 & year <= 2017)

(p_trans_deforest <-
    ggplot(df_trans_deforest, aes(x=year, y=area_km2)) +
    geom_line(color = col_BR) + 
    geom_point(color = col_BR, size = pt_size) +
    geom_vline(aes(xintercept = br_int_yr), color = "red",
               linetype="dashed", linewidth=0.5)+
    scale_x_continuous(breaks = seq(2000, 2017, 1), labels = seq(2000, 2017, 1))+
    theme_bw()+  
    labs(
      title = "Annual Cerrado Deforestation",
      subtitle = "Data Source: TerraBrasilis",
      x = "",
      y = "Cerrado Deforestation (km^2)"
    )+
    
    theme(legend.position="none")+
    theme(axis.text.x = element_text(angle = 90, vjust = 0.8))
)

# 3: Biodiversity Impact ---------
# NOTE: This section is not in the line plot!

## 3.1 Load in CSV of All Taxa from Green 2019

# Read data (treat everything as character first to clean it)
df_biodiv <- read.csv(paste0(path_data_source, "TableS4_AllTaxa_Green2019_PNAS.csv"))

# Clean numeric columns (remove commas, convert "-" to NA)
## quick function to clean
clean_num <- function(x) {
  x %>%
    str_replace_all(",", "") %>%
    na_if("-") %>%
    as.numeric()
}

# apply function to all numeric columns (i.e. except Taxa & Species)
df_biodiv_clean <- df_biodiv %>%
  mutate(
    across(
      .cols = -c(Taxa, Species),
      .fns  = clean_num
    )
  )

## 3.2  Calculate Habitat Loss per Taxa per 

# Compute differences and percent changes
df_biodiv_out <- df_biodiv_clean %>%
  mutate(
    # Habitat change
    Diff_Habitat_20122014 = Habitat_2012 - Habitat_2014,
    DiffPct_Habitat_20122014 = 100 * Diff_Habitat_20122014 / Habitat_2012,
    
    # Persistence change
    Diff_PrPersistence_20122014 = PrPersistence_2012 - PrPersistence_2014,
    DiffPct_PrPerst20122014 = 100 * Diff_PrPersistence_20122014 / PrPersistence_2012
  ) %>% 
  # original order
  # select("Taxa", "Species", "Prop_Global_Range_Within_Cerrado",
  #        "Habitat_Original", "Habitat_2000",       "Habitat_2010",      
  #        "Habitat_2012",       "Habitat_2014",       "PrPersistence_Original",          
  #        "PrPersistence_2000", "PrPersistence_2010", "PrPersistence_2012",              
  #        "PrPersistence_2014", "Diff_Habitat_20122014", "DiffPct_Habitat_20122014",        
  #        "Diff_PrPersistence_20122014",  "DiffPct_PrPerst20122014") %>% 
  # only keep 2012-2014
  select("Taxa", 
         "Species", 
         "Prop_Global_Range_Within_Cerrado",
         #"Habitat_Original", 
         "Habitat_2000",       
         #"Habitat_2010",      
         "Habitat_2012",       
         "Habitat_2014",       
         "Diff_Habitat_20122014", 
         "DiffPct_Habitat_20122014",        
         #"PrPersistence_Original",          
         "PrPersistence_2000", 
         #"PrPersistence_2010", 
         "PrPersistence_2012",              
         "PrPersistence_2014", 
         "Diff_PrPersistence_20122014",  
         "DiffPct_PrPerst20122014")

# calculate means for endemic plants (>= 0.7 global range in Cerrado, from Green et al., 2019)
df_biodiv_mean_h_pp_2014 <- df_biodiv_out %>%
  filter(Prop_Global_Range_Within_Cerrado >= 0.7 & Taxa == "Plants") %>% 
  group_by(Taxa) %>%
  summarise(
    mean_Habitat_2000 = round(mean(Habitat_2000, na.rm = TRUE), 3),
    mean_Habitat_2012 = round(mean(Habitat_2012, na.rm = TRUE), 3),
    mean_Habitat_2014 = round(mean(Habitat_2014, na.rm = TRUE), 3),
    mean_PrPersistence_2000 = round(mean(PrPersistence_2000, na.rm = TRUE), 3),
    mean_PrPersistence_2012 = round(mean(PrPersistence_2012, na.rm = TRUE), 3),
    mean_PrPersistence_2014 = round(mean(PrPersistence_2014, na.rm = TRUE), 3)) %>% 
  mutate(
    DifAvgHab_2012_2014 = mean_Habitat_2014 - mean_Habitat_2012,
    DiffPct_Habitat_2012_2014 = 100 * DifAvgHab_2012_2014 / mean_Habitat_2012,
    
    DifAvgPP_2012_2014 = mean_PrPersistence_2014 - mean_PrPersistence_2012,
    DiffPct_PP_2012_2014 = 100 * DifAvgPP_2012_2014 / mean_PrPersistence_2012
  )

# pull examples (orchid and Maned Wolf)
df_biodiv_out_ex <- df_biodiv_out %>% 
  filter(
    Species == "Cyrtopodium hatschbachii" | Species == "Chrysocyon brachyurus"
  )

# 4: Arrange Plots ------------
(p_trans_tosoy <-
   ggplot(df_trans_to_soy_BRCerr_muni, aes(x=yr, y=trans/1000000, color = to_level_4)) +
   geom_point(size = pt_size, aes(shape = to_level_4)) +
   geom_line() + 
   geom_vline(aes(xintercept = br_int_yr), color = "red",
              linetype="dashed", linewidth=0.5)+
   
   scale_color_manual(
     name = "",
     values = c(
       Pasture = "darkgreen",
       Soy = "purple"),
     breaks = c("Pasture", "Soy"))+
   
   scale_shape_manual(
     name = "",
     values = c(Pasture = 15, Soy = 23),
     breaks = c("Pasture", "Soy")
   ) +
   
   scale_x_continuous(breaks = breaks2, labels = labels2)+
   
   theme_bw()+  
   labs(
     title = "Annual Cerrado Land Conversion to Pasture or Soy",
     subtitle = "Data Source: Aggregated from municipality-level MapBiomas",
     x = "",
     y = "Cerrado Land Conversion (Mha)"
   )+
   theme(
     #legend.position= c(0.9, 0.4), 
     legend.position = "bottom",    
     legend.title = element_blank())+
   theme(axis.text.x = element_text(angle = 90, vjust = 0.8))
 
) 

## 4.1: Arrange Final Figure ----

# Reduce point sizes across all plots
theme_point_size <- function(p, size = 1.3) {
  for (i in seq_along(p$layers)) {
    if (inherits(p$layers[[i]]$geom, "GeomPoint")) {
      p$layers[[i]]$aes_params$size <- size
    }
  }
  return(p)
}

# Apply to individual plots
p_yield_usmwbrcerr <- theme_point_size(p_yield_usmwbrcerr)
p_prod_regional <- theme_point_size(p_prod_regional)
p_prod_national <- theme_point_size(p_prod_national)
p_price_usmwbrcerr <- theme_point_size(p_price_usmwbrcerr)
p_area_h_regional <- theme_point_size(p_area_h_regional)
p_exportqty_usbr_toworld <- theme_point_size(p_exportqty_usbr_toworld)
p_trans_deforest <- theme_point_size(p_trans_deforest)
p_trans_tosoy <- theme_point_size(p_trans_tosoy)

# Set consistent text sizes for PNAS
theme_text_sizes <- theme(
  
  # Remove titles
  plot.title = element_blank(),
  plot.subtitle = element_blank(),
  
  # X-axis
  axis.title.x = element_text(size = 10),
  axis.text.x = element_text(size = 8),
  
  # Y-axis
  axis.title.y = element_text(size = 9),
  axis.text.y = element_text(size = 9),
  
  # Reduce margins around each subplot
  plot.margin = margin(3, 3, 3, 3, unit = "pt"),
  
  # Consistent legend formatting
  legend.text = element_text(size = 10),
  legend.title = element_text(size = 10)
)

# Arrange panels
p1 <-
  (p_yield_usmwbrcerr +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  plot_spacer() +
  
  (p_prod_regional +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  (p_prod_national +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  plot_spacer() +
  
  (p_price_usmwbrcerr +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  (p_area_h_regional +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  plot_spacer() +
  
  (p_exportqty_usbr_toworld +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  (p_trans_deforest +
     theme(legend.position = "none") +
     theme_text_sizes) +
  
  plot_spacer() +
  
  (p_trans_tosoy +
   theme_text_sizes +
   theme(
     legend.position = "inside",
     legend.position.inside = c(0.35, 0.32),
     legend.justification = c(1, 0),
     legend.background = element_blank(),
     legend.key = element_blank(),
     legend.title = element_blank(),
     legend.text = element_text(size = 6)
   ))

# Layout
p2 <- p1 +
  plot_layout(
    nrow = 4,
    widths = c(1, 0.08, 1)) 

# Add panel labels
p2 <- p2 +
  plot_annotation(
    tag_levels = "A"
  ) &
  theme(
    plot.tag = element_text(
      size = 16,
      face = "bold"
    )#,
   # plot.tag.position = c(-0.04, 1.02)
  )

## 4.2: Save Final Figure ----

# Vector version (recommended)
ggsave(
  filename = paste0(
    path_figures,
    "_XXFig2_soybeanstats_harvestmarketyear.pdf"
  ),
  plot = p2,
  width = 18,
  height = 22,
  units = "cm",
  device = cairo_pdf,
  bg = "white"
)

# High-resolution PNG version
ggsave(
  filename = paste0(
    path_figures,
    "_XX_soybeanstats_harvestmarketyear.png"
  ),
  plot = p2,
  width = 18,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)

## 4.1: (old) Arrange Final Figure ----
# Set themes
theme_text_sizes <- theme(
  # Set size and style for the title
  plot.title = element_blank(),
  plot.subtitle = element_blank(),
  
  # Set size for x-axis text
  axis.title.x = element_text(size = 12),
  axis.text.x = element_text(size = 15),  
  
  # Set size for y-axis text
  axis.title.y = element_text(size = 18),
  axis.text.y = element_text(size = 15)  
) 

# get and arrange plots with spacers (ABC where B is spacer)
p1 <- 
  (p_yield_usmwbrcerr + theme(legend.position = "none")+ theme_text_sizes) + plot_spacer() +
  (p_prod_regional + theme(legend.position = "none") + theme_text_sizes) +
  (p_prod_national + theme(legend.position = "none")+ theme_text_sizes) + plot_spacer() +
  (p_price_usmwbrcerr + theme(legend.position = "none")+  theme_text_sizes) + 
  (p_area_h_regional+ theme(legend.position = "none")+theme_text_sizes) + plot_spacer() +
  (p_exportqty_usbr_toworld + theme(legend.position = "none")+ theme_text_sizes) + 
  (p_trans_deforest + theme(legend.position = "none")+ theme_text_sizes) + plot_spacer() +
  (p_trans_tosoy + theme(legend.title = element_blank()) + theme_text_sizes + 
     theme(legend.text = element_text(size = 12), legend.title = element_blank()))

# re-arrange plots to fit correctly with margins
p2 <- p1 +
  plot_layout(nrow = 4, widths = c(1, 0.08, 1))

# add tags
p2 <- p2 + 
  plot_annotation(tag_levels = 'A') & 
  theme(plot.tag = element_text(size = 16))


################



## 4.2: Save Final Figure
ggsave(filename = paste0(path_figures, "soybeanstats_harvestmarketyear.png"),
       p2, height = 22, width = 18, 
       dpi = 300)  

ggsave(
  filename = paste0(
    path_figures,
    "_XFig2_soybeanstats_harvestmarketyear.pdf"
  ),
  plot = p2,
  width = 18,
  height = 22,
  units = "cm",
  device = cairo_pdf,
  bg = "white"
)

