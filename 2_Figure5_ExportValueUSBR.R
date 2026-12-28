# Section 00: Script Details ----------------

# title: 2_Figure5_ExportValueUSBR.R
# Purpose: Plot change in exports to top trade partners of US and Brazil. 
# This will be Figure 4
# Date: 7/10/24
# Last Updated: December 2025
# Author: Nick Manning

# REQUIRES:
## ../Data_Source/UNComtrade_USBR_Exports_20072019_sheet.xlsx, sheet = "RelevantExportData"
## ../Data_Source/UNComtrade_USBR_HS1201_20072018.csv

## ../Data_Source/FAOSTAT_BrUS_2000_2020_ExportQuantity.csv
## ../Data_Source/FAOSTAT_BRtoChina_ExportQuantity.csv
## ../Data_Source/FAOSTAT_BrUS_2000_2020_ExportQuantity.csv


# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # 
rm(list = ls())
getwd()

library(readxl)
library(dplyr)
library(ggplot2)
library(stringr)
library(cowplot)

# 0 Set Constants  ------------------------
# list all EU member states
list_eu_2013 <- c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czech Republic", "Denmark", "Estonia", 
             "Finland", "France", "Germany", "Greece", "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", 
             "Luxembourg", "Malta", "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia", 
             "Spain", "Sweden", "United Kingdom")

# also list single countries of interest
list_top_partners <- c("China", "United Kingdom", "Sweden") #CHN, GBR, SWE

# years of interest for filtering 
years_of_interest <- c(2010, 2011, 2012, 2013, 2014, 2015)



# 1 Load & Prep Data ------------------------

raw <- read_excel("../Data_Source/UNComtrade_USBR_Exports_20072019_sheet.xlsx", sheet = "RelevantExportData")

df <- raw %>% 
  select(ReporterDesc, PartnerDesc, Period, Fobvalue) %>% 
  arrange(PartnerDesc, ReporterDesc, Period) %>% 
  mutate(ReporterDesc = str_replace_all(ReporterDesc, "USA", "US")) %>% 
  mutate(PartnerDesc = str_replace_all(PartnerDesc, "USA", "US"))
  

## 1.2 EDA  ------------------------
### 1.2.1 viewing top partners  ------------------------

### US ###
df_us <- df %>% 
  filter(ReporterDesc == "US" & PartnerDesc != "World") %>% 
  filter(Period %in% years_of_interest) %>% 
  # add annual percentage for each country
  group_by(Period) %>%
  mutate(annual_sum = sum(Fobvalue),
         AnnualPercent = (Fobvalue / annual_sum) * 100) %>%
  ungroup() %>%
  #select(-annual_sum) %>%   # Remove annual_sum column if not needed
  mutate(AnnualPercent = round(AnnualPercent, 2))

# get top 6 trade partners 
df_us_top <- df_us %>% 
  group_by(Period) %>% 
  arrange(desc(AnnualPercent)) %>%
  slice_head(n = 5) %>% 
  ungroup()

# get totals for each year 
df_us_totals <- df_us %>% 
  group_by(Period)


### Brazil ### 
df_br <- df %>% 
  filter(ReporterDesc == "Brazil" & PartnerDesc != "World") %>% 
  filter(Period %in% years_of_interest) %>% 
  # add annual percentage for each country
  group_by(Period) %>%
  mutate(annual_sum = sum(Fobvalue),
         AnnualPercent = (Fobvalue / annual_sum) * 100) %>%
  ungroup() %>%
  #select(-annual_sum) %>%   # Remove annual_sum column if not needed
  mutate(AnnualPercent = round(AnnualPercent, 2))

df_br_top <- df_br %>% 
  group_by(Period) %>% 
  arrange(desc(AnnualPercent)) %>%
  slice_head(n = 5) %>% 
  ungroup()

# 2 Line Plots ------------------------

df_top <- rbind(df_us_top, df_br_top)

### FACET ###
(gg_export_line <-  ggplot(df_top, aes(x=Period, y=Fobvalue, color = PartnerDesc)) +
  geom_line() + 
  geom_point() +
  geom_vline(xintercept = 2012, color = "red", linetype="dashed", linewidth=0.5)+
  theme_bw()+
  facet_wrap(vars(ReporterDesc))+
  labs(
    title = "Annual Soybean Export Value to Top Trade Partners",
    subtitle = "Data Source: UN Comtrade",
    x = "",
    y = "Export Value, FOB (USD)",
  )+
  theme(
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    axis.text = element_text(size = 9),
    axis.title = element_text(size = 10),
    strip.text.x = element_text(size = 12, colour = "black"),
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )
)

# save 
ggsave(
  gg_export_line,
  filename = "../Figures/exports_usbr.png",
  width = 10,
  height = 3.5
)

#######
# 2 Line Plots ------------------------
# Replaces all of the old Section 2. Each panel shows China, the EU (combined),
# and the top 2 other partners.

# add "Czechia" in case Comtrade uses that name instead of "Czech Republic"
eu_names <- c(list_eu_2013, "Czechia")

# collapse EU members into one "EU" partner
df_plot <- bind_rows(df_us, df_br) %>%
  mutate(Partner = if_else(PartnerDesc %in% eu_names, "EU", PartnerDesc)) %>%
  group_by(ReporterDesc, Partner, Period) %>%
  summarise(Fobvalue = sum(Fobvalue, na.rm = TRUE), .groups = "drop")

# top 2 non-China, non-EU partners per reporter, by total value over all years
# top_others <- df_plot %>%
#   filter(!Partner %in% c("China", "EU")) %>%
#   group_by(ReporterDesc, Partner) %>%
#   summarise(total = sum(Fobvalue), .groups = "drop") %>%
#   group_by(ReporterDesc) %>%
#   slice_max(total, n = 2, with_ties = FALSE) %>%
#   ungroup()

print(top_others)  # check which countries were picked

df_top <- df_plot %>%
  filter(Partner %in% c("China", "EU")) #|
           #paste(ReporterDesc, Partner) %in%
           #paste(top_others$ReporterDesc, top_others$Partner))

# fixed colors for China and EU; the others are assigned in order
#other_names <- sort(unique(top_others$Partner))
partner_cols <- c(
  China = "thistle4",
  EU = "thistle"#,
  # setNames(c("forestgreen", "purple3", "grey40", "goldenrod3")[seq_along(other_names)],
  #          other_names)
)

### FACET ###
(gg_export_line <- ggplot(df_top, aes(x = Period, y = Fobvalue, color = Partner)) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 3) +
    geom_vline(xintercept = 2012, color = "red", linetype = "dashed", linewidth = 0.8) +
    scale_color_manual(values = partner_cols, breaks = names(partner_cols)) +
    theme_bw() +
    facet_wrap(vars(ReporterDesc)) +
    labs(x = "", y = "Export Value, FOB (USD)") +
    theme(
      legend.title = element_blank(),
      legend.text = element_text(size = 15),
      axis.text = element_text(size = 13),
      axis.title = element_text(size = 15),
      strip.text.x = element_text(size = 17, colour = "black")
    )
)

# save
ggsave(
  "../Figures/exports_usbr.png",
  plot = gg_export_line,
  width = 12,
  height = 4.5
)

#######


# 3: Difference Stats -----------

## 3.1: Difference in Export Value --------

### 3.1.1 BR --> World ---------

# e_v_brw means export_value_BrazilToWorld
e_v_brw <- df %>%
  filter(ReporterDesc == "Brazil" & PartnerDesc == "World") 


# Calc Differences from 2013 to 5-year average

# get 2013
e_v_brw_2013 <- e_v_brw %>% 
  filter(Period == 2013) %>% 
  select(Fobvalue) %>% 
  as.numeric()

# get 2012 
e_v_brw_2012 <- e_v_brw %>% 
  filter(Period == 2012) %>% 
  select(Fobvalue) %>% 
  as.numeric()

# 5-Year Average
e_v_brw_5yravg_20032012 <- e_v_brw %>% 
  filter(Period < 2013 & Period >= 2008) %>% 
  summarise(avg_prev5yr = mean(Fobvalue)) %>%
  as.numeric()

# n = value, p = %
diff5_n_v_brw <- e_v_brw_2013 - e_v_brw_5yravg_20032012
diff5_p_v_brw <- (diff5_n_v_brw/e_v_brw_5yravg_20032012) *100

# previous year average
diff1_p_v_brw <-  (e_v_brw_2013 - e_v_brw_2012) / e_v_brw_2012

### 3.1.2 BR --> China ---------
e_v_brc <- df_br %>%
  filter(ReporterDesc == "Brazil" & PartnerDesc == "China") #%>% 
#select(ReporterDesc, Period, annual_sum) 

# Calc Differences from 2013 to 5-year average

# get 2013
e_v_brc_2013 <- e_v_brc %>% 
  filter(Period == 2013) %>% 
  select(Fobvalue) %>% 
  as.numeric()

e_v_brc_2012 <- e_v_brc %>% 
  filter(Period == 2012) %>% 
  select(Fobvalue) %>% 
  as.numeric()

# 5-Year Average
e_v_brc_5yravg_20032012 <- e_v_brc %>% 
  filter(Period < 2013 & Period >= 2008)  %>% 
  summarise(avg_prev5yr = mean(Fobvalue)) %>%
  as.numeric()

diff5_n_v_brc <- e_v_brc_2013 - e_v_brc_5yravg_20032012
diff5_p_v_brc <- (diff5_n_v_brc/e_v_brc_5yravg_20032012) *100

diff1_p_v_brc <- (e_v_brc_2013 - e_v_brc_2012) / e_v_brc_2012
### 3.1.3 US --> World ---------

# e_v_usw means export_value_USToWorld
e_v_usw <- df %>%
  filter(ReporterDesc == "US" & PartnerDesc == "World") #%>% 
#select(ReporterDesc, Period, annual_sum) 

# Calc Differences from 2013 to 5-year average

# get 2012 & 2013
e_v_usw_2012 <- e_v_usw %>% 
  filter(Period == 2012) %>% 
  select(Fobvalue) %>% 
  as.numeric()

e_v_usw_2013 <- e_v_usw %>% 
  filter(Period == 2013) %>% 
  select(Fobvalue) %>% 
  as.numeric()

diff1_n_v_usw <- e_v_usw_2013-e_v_usw_2012
diff1_p_v_usw <- diff1_n_v_usw/e_v_usw_2012

# 5-Year Average
e_v_usw_5yravg_20032012 <- e_v_usw %>% 
  filter(Period < 2013 & Period >= 2008) %>% 
  summarise(avg_prev5yr = mean(Fobvalue)) %>%
  as.numeric()

# n = value, p = %
diff5_n_v_usw <- e_v_usw_2013 - e_v_usw_5yravg_20032012
diff5_p_v_usw <- (diff5_n_v_usw/e_v_usw_5yravg_20032012) *100

### 3.1.2 US --> China ---------
e_v_usc <- df_us %>%
  filter(ReporterDesc == "US" & PartnerDesc == "China") #%>% 
#select(ReporterDesc, Period, annual_sum) 

# Calc Differences from 2013 to 5-year average

# get 2013
e_v_usc_2013 <- e_v_usc %>% 
  filter(Period == 2013) %>% 
  select(Fobvalue) %>% 
  as.numeric()

e_v_usc_2012 <- e_v_usc %>% 
  filter(Period == 2012) %>% 
  select(Fobvalue) %>% 
  as.numeric()

# 5-Year Average
e_v_usc_5yravg_20032012 <- e_v_usc %>% 
  filter(Period < 2013 & Period >= 2008)  %>% 
  summarise(avg_prev5yr = mean(Fobvalue)) %>%
  as.numeric()

diff5_n_v_usc <- e_v_usc_2013 - e_v_usc_5yravg_20032012
diff5_p_v_usc <- (diff5_n_v_usc/e_v_usc_5yravg_20032012) *100

diff1_p_v_usc <- (e_v_usc_2013 - e_v_usc_2012) / e_v_usc_2012
diff1_n_v_usc <- (e_v_usc_2013 - e_v_usc_2012) / e_v_usc_2012

## 3.2 Difference in Export Quantity ----------

### 3.2.1 BR --> World ---------
# Import CSV
exports_usbr <-read.csv("../Data_Source/FAOSTAT_BrUS_2000_2020_ExportQuantity.csv")
exports_usbr<- exports_usbr %>% 
  select(Area, Year, Element, Value) %>% 
  filter(Year >= 2003 & Year <= 2017)

# Calc Differences from 2013 to 5-year average
e_q_brw_2013 <- exports_usbr %>% 
  filter(Year == 2013 & Area == "Brazil") %>% 
  select(Value) %>% 
  as.numeric()

e_q_brw_2012 <- exports_usbr %>% 
  filter(Year == 2012 & Area == "Brazil") %>% 
  select(Value) %>% 
  as.numeric()

# 5-Year Average
e_q_brw_5yravg_20032012 <- exports_usbr %>% 
  filter(Year < 2013 & Year >= 2008 & Area == "Brazil") %>% 
  summarise(avg_prev5yr = mean(Value)) %>%
  as.numeric()

diff5_n_q_brw <- e_q_brw_2013 - e_q_brw_5yravg_20032012
diff5_p_q_brw <- (diff5_n_q_brw/e_q_brw_5yravg_20032012) *100

# vs. Previous Year
diff1_p_q_brw <- (e_q_brw_2013 - e_q_brw_2012) / e_q_brw_2012
diff5_p_q_brw <- (diff5_n_q_brw/e_q_brw_5yravg_20032012) *100


# find change from 2012-2013 in percent then do the same for others 

### 3.2.2 BR --> China ---------
# Import CSV
exports_br_to_china <-read.csv("../Data_Source/FAOSTAT_BRtoChina_ExportQuantity.csv")
exports_br_to_china<- exports_br_to_china %>% 
  select(Reporter.Countries, Partner.Countries, Year, Element, Value) %>% 
  filter(Year >= 2003 & Year <= 2017) %>% 
  filter(Partner.Countries== "China, mainland")

# Calc Differences from 2013 to 5-year average

e_q_brc_2013 <- exports_br_to_china %>% 
  filter(Year == 2013) %>% 
  select(Value) %>% 
  as.numeric()

e_q_brc_2012 <- exports_br_to_china %>% 
  filter(Year == 2012) %>% 
  select(Value) %>% 
  as.numeric()

# 5-Year Average
e_q_brc_5yravg_20032012 <- exports_usbr %>% 
  filter(Year < 2013 & Year >= 2008 & Area == "Brazil") %>% 
  summarise(avg_prev5yr = mean(Value)) %>%
  as.numeric()

diff5_n_q_brc <- e_q_brc_2013 - e_q_brc_5yravg_20032012
diff5_p_q_brc <- (diff5_n_q_brc/e_q_brc_5yravg_20032012) *100

diff1_p_q_brc <- (e_q_brc_2013 - e_q_brc_2012) / e_q_brc_2012

### 3.2.3 US --> World ---------
# Import CSV
#exports_usbr <-read.csv("../Data_Source/FAOSTAT_BrUS_2000_2020_ExportQuantity.csv")
exports_usbr <-read.csv("../Data_Source/FAOSTAT_BrUS_2000_2020_ExportQuantity.csv")
exports_usbr<- exports_usbr %>% 
  select(Area, Year, Element, Value) %>% 
  filter(Year >= 2003 & Year <= 2017)

e_q_usw_2012 <- exports_usbr %>% 
  filter(Year == 2012 & Area == "United States of America") %>% 
  select(Value) %>% 
  as.numeric()

e_q_usw_2013 <- exports_usbr %>% 
  filter(Year == 2013 & Area == "United States of America") %>% 
  select(Value) %>% 
  as.numeric()

diff1_p_q_usw <- (e_q_usw_2013-e_q_usw_2012)/e_q_usw_2012
diff1_n_q_usw <- e_q_usw_2013-e_q_usw_2012

# 5-Year Average
e_q_usw_5yravg_20032012 <- exports_usbr %>% 
  filter(Year < 2013 & Year >= 2008 & Area == "United States of America") %>% 
  summarise(avg_prev5yr = mean(Value)) %>%
  as.numeric()

diff5_n_q_usw <- e_q_usw_2013 - e_q_usw_5yravg_20032012
diff5_p_q_usw <- (diff5_n_q_usw/e_q_usw_5yravg_20032012) *100


### 3.2.2 US --> China ---------
# Import CSV
exports_us_to_china <-read.csv("../Data_Source/UNComtrade_USBR_HS1201_20072018.csv")
exports_us_to_china<- exports_us_to_china %>% 
  select(ReporterDesc, PartnerDesc, Period, CmdDesc, Qty) %>% 
  filter(Period >= 2003 & Period <= 2017) %>% 
  filter(PartnerDesc == "China") %>% 
  filter(ReporterDesc == "USA")

e_q_usc_2012 <- exports_us_to_china %>% 
  filter(Period == 2012) %>% 
  select(Qty) %>% 
  as.numeric()

e_q_usc_2013 <- exports_us_to_china %>% 
  filter(Period == 2013) %>% 
  select(Qty) %>% 
  as.numeric()

diff1_p_q_usc <- (e_q_usc_2013-e_q_usc_2012)/e_q_usc_2012
diff1_n_q_usc <- (e_q_usc_2013-e_q_usc_2012)

# 5-Year Average
e_q_usc_5yravg_20082012 <- exports_us_to_china %>% 
  filter(Period < 2013 & Period >= 2008 & ReporterDesc == "US") %>% 
  summarise(avg_prev5yr = mean(Qty)) %>%
  as.numeric()

diff5_n_q_usc <- e_q_usc_2013 - e_q_usc_5yravg_20082012
diff5_p_q_usc <- (diff5_n_q_usc/e_q_usc_5yravg_20082012) *100

# 4: Final Line Plot ---- 

## 4.1: Get BR/US Trade with RoW ------

### 4.1.1: Calc. Trade -----
## A) BR / US Country changes and B) Br / US World Changes

### WORLD ###
df_usbr_world <- df %>% 
  filter(PartnerDesc == "World") %>% 
  filter(Period %in% years_of_interest) %>% 
  # add annual percentage for each country
  group_by(Period) %>%
  mutate(annual_sum = sum(Fobvalue),
         AnnualPercent = (Fobvalue / annual_sum) * 100) %>%
  ungroup() %>%
  #select(-annual_sum) %>%   # Remove annual_sum column if not needed
  mutate(AnnualPercent = round(AnnualPercent, 2))

# calculate differences
df_usbr_world <- df_usbr_world %>% 
  group_by(ReporterDesc, PartnerDesc) %>% 
  mutate(
    # Difference = 2022 - 2021 per country
    ValueDiff = Fobvalue - lag(Fobvalue),
    # Pct Difference = ((2022-2021)/2021)*100 per country
    ValueDiffPct = ((Fobvalue - lag(Fobvalue))/lag(Fobvalue))*100)


### 4.1.2: Plot -----
# set up legend manually
col_US = "darkgoldenrod"
col_BR = "dodgerblue4"

# Plot
gg_export_line_usbrworld <-  ggplot(df_usbr_world, aes(x=Period, y=Fobvalue, color = ReporterDesc)) +
  geom_line() + 
  geom_point() +
  geom_vline(xintercept = 2012, color = "red", linetype="dashed", linewidth=0.5)+
  theme_bw()+
  scale_color_manual(
    name = "Country",
    values = c(
      US = col_US,
      Brazil = col_BR),
    breaks = c("US", "Brazil"))+
  #facet_wrap(vars(ReporterDesc))+
  labs(
    title = "Annual Total Soybean Export Value to All Trading Partners",
    subtitle = "Data Source: UN Comtrade",
    x = "",
    y = "Total Export Value, FOB (USD)",
  )+
  theme(
    legend.title = element_blank(),
    legend.text = element_text(size = 14),
    legend.position = c(.90, .20),
    axis.text = element_text(size = 9),
    axis.title = element_text(size = 10),
    strip.text.x = element_text(size = 12, colour = "black"),
    #plot.title = element_text(size = 14),
    #plot.subtitle = element_text(size = 11)
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )

gg_export_line_usbrworld

#######
### 4.1.2: Plot -----
# set up legend manually
col_US = "darkgoldenrod"
col_BR = "dodgerblue4"

# Plot
gg_export_line_usbrworld <-  ggplot(df_usbr_world, aes(x=Period, y=Fobvalue, color = ReporterDesc)) +
  geom_line(linewidth = 1.2) + 
  geom_point(size = 3) +
  geom_vline(xintercept = 2012, color = "red", linetype="dashed", linewidth=0.8)+
  theme_bw()+
  scale_color_manual(
    name = "Country",
    values = c(
      US = col_US,
      Brazil = col_BR),
    breaks = c("US", "Brazil"))+
  #facet_wrap(vars(ReporterDesc))+
  labs(
    title = "Annual Total Soybean Export Value to All Trading Partners",
    subtitle = "Data Source: UN Comtrade",
    x = "",
    y = "Total Export Value, FOB (USD)",
  )+
  theme(
    legend.title = element_blank(),
    legend.text = element_text(size = 15),
    legend.position = c(.90, .20),
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    strip.text.x = element_text(size = 17, colour = "black"),
    #plot.title = element_text(size = 14),
    #plot.subtitle = element_text(size = 11)
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )

gg_export_line_usbrworld
#######

## 4.2: Combine Plots -----

# Combine them vertically using plot_grid
combined_plot <- plot_grid(
  gg_export_line,
  gg_export_line_usbrworld,
  ncol = 1,
  labels = c("a", "b") # Optional: adds subplot labels
)

# Display the combined plot
print(combined_plot)

## 4.3: Save Final Combined Plot ------
# save 
ggsave(
  combined_plot,
  filename = "../Figures/_figs4_exports_usbr_patch2.png",
  width = 9,
  height = 6
)



# XX: Misc Code --------

# XX.1: Get Export Value for Fig 1 --------

# library(readxl)
# library(dplyr)
# library(stringr)
# library(tidyr)
# 
# # EU countries
# list_eu_2013 <- c(
#   "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus",
#   "Czech Republic", "Denmark", "Estonia", "Finland",
#   "France", "Germany", "Greece", "Hungary", "Ireland",
#   "Italy", "Latvia", "Lithuania", "Luxembourg", "Malta",
#   "Netherlands", "Poland", "Portugal", "Romania",
#   "Slovakia", "Slovenia", "Spain", "Sweden", "United Kingdom"
# )
# 
# # 1. Load data
# raw <- read_excel(
#   "../Data_Source/UNComtrade_USBR_Exports_20072019_sheet.xlsx",
#   sheet = "RelevantExportData"
# )
# 
# # 2. Filter and prepare data
# df <- raw %>%
#   select(ReporterDesc, PartnerDesc, Period, Fobvalue) %>%
#   mutate(
#     ReporterDesc = str_replace_all(ReporterDesc, "USA", "US"),
#     PartnerDesc = str_replace_all(PartnerDesc, "USA", "US")
#   ) %>%
#   filter(
#     Period == 2013,
#     ReporterDesc %in% c("US", "Brazil"),
#     PartnerDesc %in% c(list_eu_2013, "China")
#   ) %>%
#   mutate(
#     Destination = if_else(PartnerDesc %in% list_eu_2013, "EU", "China")
#   )
# 
# # 3. Aggregate exports by origin and destination
# df_1yr <- df %>%
#   group_by(ReporterDesc, Destination) %>%
#   summarise(
#     Export_Quantity = sum(Fobvalue, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   rename(Origin = ReporterDesc) %>%
#   arrange(Origin, Destination)
# 
# # View results
# print(df_1yr)
# 
# df_change <- df %>%
#   filter(
#     Period %in% c(2012, 2013),
#     ReporterDesc %in% c("US", "Brazil"),
#     PartnerDesc %in% c(list_eu_2013, "China")
#   ) %>%
#   mutate(
#     Destination = if_else(PartnerDesc %in% list_eu_2013, "EU", "China")
#   ) %>%
#   group_by(ReporterDesc, Destination, Period) %>%
#   summarise(
#     Export_Value = sum(Fobvalue, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   pivot_wider(
#     names_from = Period,
#     values_from = Export_Value,
#     names_prefix = "Value_"
#   ) %>%
#   mutate(
#     Percent_Change = if_else(
#       Value_2012 > 0,
#       (Value_2013 - Value_2012) / Value_2012 * 100,
#       NA_real_
#     )
#   ) %>%
#   select(
#     Origin = ReporterDesc,
#     Destination,
#     Percent_Change
#   ) %>%
#   arrange(Origin, Destination)
# 
# print(df_change)
