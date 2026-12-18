# Name: xx_4_2a_DataCleaningMapB.R
# Purpose: Clean MapBiomas in a separate script because of file size. It is easier to do this an then export to be imported in other scripts. 
# Created On: 12/18/26
# Last Edited: 12/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Libraries & Set Paths and Constants ------------------------------------

## Libraries ##########

folder_derived <- "../Data_Derived/"
# 3) Add MapBiomas Land Conversion Values to this ----------
## NOTE: maybe use Conversion intervals >1?

## GOAL: get to 'df_cerr' by:
# 1) loading & filtering to specific above geocodes and 
# 2) filtering to from/to levels with soybeans and RVCs

### aka the land change values from relevant vegetation classes (RVCs) to soybean per year per municipality. 
### need this to be able to filter by municipality categories A and E

## 3.1) Load in MapBiomas Transition ------

# NOTE: this is from 'MSU\TC_SIMPLEG_USBR_Zenodo_v1.1\TC_SIMPLEG_USBR_Zenodo\Data_Derived'
# Generated using 'C:\Users\Nick Manning\OneDrive - Michigan State University\Desktop\'MSU\TC_SIMPLEG_USBR_Zenodo_v1.1\TC_SIMPLEG_USBR_Zenodo\Code\3c_MapBiomas.R'
load(file = file.path(folder_derived, "mapb_col8_clean_long.Rdata"))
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
load("../Data_Derived/muni_codes_cerr.Rdata")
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
df_3yr <- df_rvc_agg_full %>%
  arrange(year.by_group = TRUE) %>%
  group_by(
    muni_id, biome,
    from_level_3, to_level_4
  ) %>%
  # coalesce gets first non-missing value, so, here, it double-checks there are no NA values before summing
  mutate(
    ha_3yr =
      coalesce(ha, 0) +
      coalesce(lag(ha, 1), 0) +
      coalesce(lag(ha, 2), 0),
    ha_2yr =
      coalesce(ha, 0) +
      coalesce(lag(ha, 1), 0)
  ) %>%
  ungroup()

# double-check manually 
# df_3yr %>%
#   filter(
#     muni_id == 5200050,
#   ) %>%
#   select(year, ha, ha_3yr)

# select only those columns necessary for joining
df_2yr_3yr <- df_3yr %>% select(year, muni_id, ha_3yr, ha_2yr)

# select down to only two columns: 'muni_id' & 'ha' to make joining seamless
df_mapb <- df_rvc_agg_full %>% 
  left_join(df_2yr_3yr, by = c('year', 'muni_id')) %>% 
  filter(year >= 2007 & year <= 2017) %>% #
  select('year', 'muni_id', 'ha', 'ha_2yr', 'ha_3yr') %>% 
  rename(
    ha_trans_mapb = ha,
    ha_2yr_trans_mapb = ha_2yr,
    ha_3yr_trans_mapb = ha_3yr
  )
## 3.5) Merge df from DiD with df of RVCs to filter land change per category pre-post  ------
names(df_mapb)

# 4) Save RDS for joining --------
saveRDS(
  df_mapb,
  file = "../Data_Derived/df_mapb8_trans_2yr3yr.rds"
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