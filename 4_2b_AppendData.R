# Name: 4_2b_AppendData.R
# Purpose: Loads and cleans each df to append to the treatment assigned df 
# Created On: 12/18/26
# Last Edited: 12/26
# Author: Nick Manning

# # # # # # # # # # # # # # # # # # # # # # # # 

rm(list = ls())

# 0) Load Libraries & Set Paths and Constants ------------------------------------

## Libraries ##########
library(readr)

## Paths 
folder_source <- "../Data_Source/"
folder_derived <- "../Data_Derived/"
# 1) Load Assigned data -----
df_did <- readRDS(file.path(folder_derived, "df_did_AB_35PP_SDITL20_ITPG80L20_BIG6G80.rds"))

# double-check df_did has all years 
# should return "0" if no missing values 
df_did %>%
  group_by(
    muni_id, destination) %>% 
  summarize(
    n_years = n_distinct(year),
    expected = max(year) - min(year) + 1,
    .groups = "drop"
  ) %>%
  filter(n_years != expected)

# 2) Append Soy Area Harvested ------
# Import & clean from TRASE 
## NOTE: they use area planted, not harvested

# load data
csv_source_soyarea <- read.csv(file.path(folder_source, "TRASE_spatial-metrics-brazil-soy-soy_area_municipality.csv"))

# clean to match other 'df'
df_soyarea_p_trase <- csv_source_soyarea %>%   
  # rename to match 'soy_df_split'
  rename(
    muni_id = region_trase_id,
    soy_area = soy_area_hectares) %>% 
  # Convert TRASE municipality IDs to numeric IBGE codes
  mutate(
    muni_id = as.numeric(sub("^BR-", "", muni_id))
  ) %>% 
  # filter to muni's in analysis
  #filter(muni_id %in% muni_codes_cerr) %>% 
  select(year, muni_id, soy_area)

# CHECK if each has municipality has all the years
df_soyarea_p_trase %>%
  group_by(muni_id) %>%
  summarize(
    n_years = n_distinct(year),
    expected = max(year) - min(year) + 1,
    .groups = "drop"
  ) %>%
  filter(n_years != expected)

# add missing years so that we can get the 3-year rolling sum for transition values
# NOTE: we use NA here becuase if there is no year data then IBGE did not have it, doesn't guarantee 0 ha
df_soyarea_p_trase <- df_soyarea_p_trase %>%
  group_by(muni_id) %>%
  complete(year = min(year):max(year),
           fill = list(soy_area = NA)) %>%
  ungroup()

### NOTE: Calculate rolling sum/mean here ------
# get the rolling sums and rolling means 
df_soyarea_p_trase <- df_soyarea_p_trase %>%
  group_by(muni_id) %>%
  arrange(year, .by_group = TRUE) %>%
  # coalesce gets first non-missing value, so, here, it double-checks there are no NA values before summing
  mutate(
    
    # cumulative sum
    soy_area_2yr_sum =
      coalesce(soy_area, 0) +
      coalesce(lag(soy_area, 1), 0) ,
    soy_area_3yr_sum =
      coalesce(soy_area, 0) +
      coalesce(lag(soy_area, 1), 0) +
      coalesce(lag(soy_area, 2), 0),
    
    # rolling mean
    soy_area_2yr_mean =
      (coalesce(soy_area, 0) +
         coalesce(lag(soy_area, 1), 0)) / 2,
    
    soy_area_3yr_mean =
      (coalesce(soy_area, 0) +
         coalesce(lag(soy_area, 1), 0) +
         coalesce(lag(soy_area, 2), 0)) / 3,
    
  ) %>%
  ungroup() 

# check 
glimpse(df_soyarea_p_trase)

# select only necessary columns for merge 
df_soyarea_p_trase <- df_soyarea_p_trase %>% 
  select(year, muni_id, soy_area, soy_area_2yr_sum, soy_area_3yr_sum, soy_area_2yr_mean, soy_area_3yr_mean)

# merge with df
df_did_area <- left_join(df_did, df_soyarea_p_trase, by = c('year', 'muni_id'))

# 2) Append MapBiomas Land Transition Data (necessary?) -------
# Merge df from DiD with df of RVCs to filter land change per category pre-post 
#df_mapb <- read.csv() or readRDS()
df_mapb_trans <- readRDS(file.path(folder_derived, "df_mapb8_trans_2yr3yr.rds"))

# make 'df_alltime' wide with domestic, intl, total as their own columns
df_did_area_trans <- left_join(df_did_area, df_mapb_trans, by = c('year', 'muni_id'))

# merge on df_alltime INTO df_cerr on 'year' and 'muni_id'
## result should be one row = one muni_id per one year per one "To-Soybean" Transition
glimpse(df_did_area_trans)

# 3) Append Cattle Density ----
# get list of municipalities we count as Cerrado
muni_codes_cerr <- read_csv(
  paste0(folder_derived, 
         "ls_muni_codes_cerr_all.csv"))

muni_codes_cerr <- muni_codes_cerr$x

# Read raw file with no column names
# SOURCE NOTE: From IBGE, table 3939 

csv_source_cattle <- read_csv(
  paste0(folder_source, "IBGE/cattle_table3939_20072017.csv"),
  col_names = FALSE,
  show_col_types = FALSE
)

# Extract year names from row 4
t_years <- csv_source_cattle[4, ] %>% unlist() %>% as.character()

# Data start on row 6
df_cattle_long <- csv_source_cattle %>%
  slice(-(1:5)) %>%
  select(1:13) %>%  # municipality code, name, 2007-2017
  setNames(c("muni_id", "municipality", t_years[3:13])) %>%
  
  # make long
  pivot_longer(
    cols = `2007`:`2017`,
    names_to = "year",
    values_to = "cattle"
  ) %>%
  # keep only muni_id values that start with 0-9
  filter(str_detect(muni_id, "^[0-9]")) %>% 
  # set values from IBGE
  mutate(
    muni_id = as.double(muni_id),
    year = as.integer(year),
    cattle = na_if(cattle, "..."),
    cattle = na_if(cattle, ".."),
    cattle = na_if(cattle, "X"),
    cattle = ifelse(cattle == "-", 0, cattle),
    cattle = as.numeric(cattle)
  ) %>%
  select(
    muni_id,
    year,
    cattle
  ) %>%
  arrange(muni_id, year)

# Check result
glimpse(df_cattle_long)
head(df_cattle_long) 

# append 
df_did_area_trans_cattle <- df_did_area_trans %>% 
  left_join(df_cattle_long, by = c("muni_id", "year"))   

# 4) Append Pasture Area -------

# load pasture data 
csv_source_mapb <- read_csv(
  paste0(folder_source, "MapBiomas/SOURCE_coveronly_col11_mapbiomas_municip.csv"),
  col_names = T,
  show_col_types = FALSE
)
# get only pasture with municipality and columns of years (e.g. y1985)
df_mapb_pasture <- csv_source_mapb %>% 
  filter(geocode %in% muni_codes_cerr) %>%
  filter(class_level_2 == "3.1. Pasture") %>% 
  select(geocode, biome, matches("^y\\d{4}$"))

# rename and make long 
df_mapb_pasture <- df_mapb_pasture %>%
  rename(muni_id = geocode) %>%
  rename_with(~ sub("^y", "", .x), matches("^y\\d{4}$")) %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "ha_pasture"
  ) %>%
  mutate(year = as.integer(year)) %>% 
  filter(between(year, 2007, 2017))

## DECISION: for municipalities with more than 1 biome listed, keep only the portions within the Cerrado -----
# Alternative here would be to sum everything together 
df_mapb_pasture <- df_mapb_pasture %>%
  group_by(muni_id) %>%
  filter(
    n_distinct(biome) == 1 | biome == "Cerrado"
  ) %>%
  ungroup() %>% 
  select(-biome)

# Check which years are missing entirely
setdiff(2007:2017, sort(unique(df_mapb_pasture$year)))

# Join data
df_did_area_trans_cattle_pasture <- df_did_area_trans_cattle %>% left_join(df_mapb_pasture, by = c("muni_id", "year"))

# 5) Save Appended Data -------
df_did_data <- df_did_area_trans_cattle_pasture

# save full RDS
saveRDS(
  df_did_data,
  file.path(folder_derived, "df_did_appendeddata.rds")
)

# save example CSV of structure 
write.csv(
  head(df_did_data, 5),
  file.path(folder_derived, "ex_df_did_appendeddata.csv"),
  row.names = FALSE
)
  
# END ################