# Name: 4_2a_DataCleaningMapB.R
# Purpose: Clean MapBiomas in a separate script because of file size. It is easier to do this an then export to be imported in other scripts. 
# Created On: 12/18/26
# Last Edited: 12/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Libraries & Set Paths and Constants ------------------------------------

## Libraries ##########
library(dplyr)
library(ggplot2)
library(stringr)
library(stringi) # removing accents

## Paths ##########
folder_derived <- "../Data_Derived/"
folder_source <- "../Data_Source/MapBiomas/"

# 3) Add MapBiomas Land Conversion Values to this ----------
## NOTE: maybe use Conversion intervals >1?

## GOAL: get to 'df_cerr' by:
# 1) loading & filtering to specific above geocodes and 
# 2) filtering to from/to levels with soybeans and RVCs

### aka the land change values from relevant vegetation classes (RVCs) to soybean per year per municipality. 
### need this to be able to filter by municipality categories A and E

## 3.1) Load in MapBiomas Transition ------

# 1) Load in MapBiomas Transition ------
# Load collection 8 data in tabular form 
csv_br_trans_m <- read.csv(file.path(folder_source, "SOURCE_transonly_col8_mapbiomas_municip.csv"), encoding = "UTF-8")
names(csv_br_trans_m)


## 1.1) Tidy -----

df <- csv_br_trans_m

# remove all accents
df$state <- stri_trans_general(str = df$state,  id = "Latin-ASCII")
df$biome <- stri_trans_general(str = df$biome,  id = "Latin-ASCII")
names(df)

# select levels and years to reduce df size 
df <- dplyr::select(df, c("state","municipality", "geocode", "biome", 
                          "from_level_3", "to_level_3",
                          "from_level_4", "to_level_4",
                          #"X1985.1986", "X1986.1987", "X1987.1988", "X1988.1989", "X1989.1990", 
                          #"X1990.1991", "X1991.1992", "X1992.1993", "X1993.1994", "X1994.1995", "X1995.1996", "X1996.1997", "X1997.1998", "X1998.1999",    
                          "X1999.2000", "X2000.2001", "X2001.2002", "X2002.2003", "X2003.2004",    "X2004.2005",    "X2005.2006",   
                          "X2006.2007",    "X2007.2008",    "X2008.2009",    "X2009.2010",   "X2010.2011", "X2011.2012",    "X2012.2013",   
                          "X2013.2014",    "X2014.2015",    "X2015.2016",  "X2016.2017",    "X2017.2018",   
                          "X2018.2019",    "X2019.2020",    "X2020.2021"))

# remove all but the last four digits of all the columns 
names(df) <- str_sub(names(df), - 4, - 1)
names(df)

# rename columns 
# BEWARE HERE, this is manual for now, if you change the 'select' above then you need to change this as well 
colnames(df)[colnames(df) %in% c("tate", "lity", "code", "iome", "el_3", "el_3",  "el_4", "el_4")] <- c("state", "municipality", "geocode", "biome", 
                                                                                                        "from_level_3", "to_level_3",
                                                                                                        "from_level_4", "to_level_4")
names(df)

## 1.2) Make 'long' -----
# gather to make into a long dataset; change the number if you changed 'select' above
ncol(df)
df <- gather(df,"year","ha",9:ncol(df))  

# NOTE: this is from 'MSU\TC_SIMPLEG_USBR_Zenodo_v1.1\TC_SIMPLEG_USBR_Zenodo\Data_Derived'
# Generated using 'C:\Users\Nick Manning\OneDrive - Michigan State University\Desktop\'MSU\TC_SIMPLEG_USBR_Zenodo_v1.1\TC_SIMPLEG_USBR_Zenodo\Code\3c_MapBiomas.R'
# load(file = file.path(folder_derived, "mapb_col8_clean_long.Rdata"))
df_mapb_der <- df

# NOTE: THIS INCLUDES ALL 

## 3.2) Filter this down to relevant from/to classes ------
# set relevant vegetation class (RVCs) categories
rvc_from_lvl3 <- c("Forest Formation", "Savanna Formation", "Wetland",
                   "Grassland", "Pasture", "Forest Plantation",
                   "Mosaic of Agriculture and Pasture",
                   "Magrove", "Flooded Forest",
                   "Shrub Restinga", "Other Non Forest Natural Formation", "Wooded Restinga",
                   "Perennial Crops")
# even fewer RVCs
classes_few <- c(
  #"Temporary Crops", 
  "Forest Formation", "Mosaic of Agriculture and Pasture",
  "Pasture", "Savanna Formation", "Grassland")

# filter Mapbiomas data to only focus on transitions to "Soybeans" & From-To's that do not stay the same
df_rvc1 <- df %>%
  filter(to_level_4 == "Soy Beans") %>%
  filter(to_level_4 != from_level_4) %>% 
  filter(from_level_3 %in% rvc_from_lvl3)


                            
## 3.3) Filter this down to relevant biomes/muni's -------
load(file.path(folder_derived, "muni_codes_cerr.Rdata"))
#muni_codes_cerr <- read.csv(paste0(folder_derived, "ls_muni_codes_cerr_all.csv"))
#muni_codes_cerr <- muni_codes_cerr %>% 
 # rename(geocode = x)

# filter to only municipalities in Cerrado
df_rvc <- df_rvc1 %>%
  filter(geocode %in% muni_codes_cerr) %>%
  filter(biome == "Cerrado") %>%
  rename(muni_id = geocode)

# group_by 
df_rvc_agg <- df_rvc %>%
  aggregate(ha ~ year + muni_id, sum) %>%
  mutate(
    biome = "CERRADO",
    from_level_3 = "Sum of RVCs",
    to_level_4 = "Soy Beans",
    year = as.numeric(year),
    years = paste0(year-1,"-",year)
  )

## 3.4) Get 3-Year Rolling Sum Land Conversion ----------
# CHECK if each has municipality has all the years
df_rvc_agg %>%
  group_by(
    muni_id, biome,
    from_level_3, to_level_4
  ) %>%
  summarize(
    n_years = n_distinct(year),
    expected = max(year) - min(year) + 1,
    .groups = "drop"
  ) %>%
  filter(n_years != expected)

# add missing years so that we can get the 3-year rolling sum for transition values
# NOTE: we use 0 ha instead of NA here because with MapBiomas algorithm we expect there to be data present for each year. If not, then 0, not NA.
# NOTE (cont.): Plus, 0's in missing years won't really mess with rolling sums
df_rvc_agg_full <- df_rvc_agg %>%
  group_by(
    muni_id, biome,
    from_level_3, to_level_4
  ) %>%
  complete(year = min(year):max(year),
           fill = list(ha = 0)) %>%
  ungroup()

# get the 2-year and 3-year rolling sum
df_2yr_3yr <- df_rvc_agg_full %>%
  arrange(year.by_group = TRUE) %>%
  group_by(
    muni_id, biome,
    from_level_3, to_level_4
  ) %>%
  # coalesce gets first non-missing value, so, here, it double-checks there are no NA values before summing
  mutate(
    
    # rolling sum
    ha_2yr_sum =
      coalesce(ha, 0) +
      coalesce(lag(ha, 1), 0),
    
    ha_3yr_sum =
      coalesce(ha, 0) +
      coalesce(lag(ha, 1), 0) +
      coalesce(lag(ha, 2), 0),

    
    # rolling mean
    ha_2yr_mean =
      (coalesce(ha, 0) +
         coalesce(lag(ha, 1), 0)) / 2,
    
    ha_3yr_mean =
      (coalesce(ha, 0) +
         coalesce(lag(ha, 1), 0) +
         coalesce(lag(ha, 2), 0)) / 3,
    
    
  ) %>%
  ungroup()

# double-check manually 
# df_2yr_3yr %>%
#   filter(
#     muni_id == 5200050,
#   ) %>%
#   select(year, ha, ha_3yr)

# select only those columns necessary for joining
df_2yr_3yr <- df_2yr_3yr %>% select(year, muni_id, ha_2yr_sum, ha_3yr_sum, ha_2yr_mean, ha_3yr_mean)

# select down to only two columns: 'muni_id' & 'ha' to make joining seamless
df_mapb_trans <- df_rvc_agg_full %>% 
  left_join(df_2yr_3yr, by = c('year', 'muni_id')) %>% 
  filter(year >= 2007 & year <= 2017) %>% #
  select('year', 'muni_id', 'ha', 'ha_2yr_sum', 'ha_3yr_sum', 'ha_2yr_mean', 'ha_3yr_mean') %>% 
  rename(
    ha_trans_mapb = ha,
    ha_2yr_trans_sum = ha_2yr_sum,
    ha_3yr_trans_sum = ha_3yr_sum,
    ha_2yr_trans_mean = ha_2yr_mean,
    ha_3yr_trans_mean = ha_3yr_mean
  )

## 3.5) Merge df from DiD with df of RVCs to filter land change per category pre-post  ------
names(df_mapb_trans)

# 4) Save RDS for joining --------
saveRDS(
  df_mapb_trans,
  file = file.path(folder_derived, "df_mapb8_trans_2yr3yr.rds")
)

# END ###########

# # double-check df_alltime has all years 
# df_alltime %>%
#   group_by(
#     muni_id, destination) %>% 
#   summarize(
#     n_years = n_distinct(year),
#     expected = max(year) - min(year) + 1,
#     .groups = "drop"
#   ) %>%
#   filter(n_years != expected)
# 
# # make 'df_alltime' wide with domestic, intl, total as their own columns
# df_alltime_mapb <- left_join(df_alltime, df_mapb, by = c('year', 'muni_id'))
# 
# # merge on df_alltime INTO df_cerr on 'year' and 'muni_id'
# ## result should be one row = one muni_id per one year per one "To-Soybean" Transition
# glimpse(df_alltime_mapb)
# head(df_alltime_mapb)