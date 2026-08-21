#Ana Miller-ter Kuile
#August 1, 2024
#prep climate variables of importance

#this script subsets the many climate variables into a subset of biologically
#relevant ones for a variety of species
#https://www.worldclim.org/data/bioclim.html

# Load packages -----------------------------------------------------------

package.list <- c("here", "tidyverse", 
                  'readxl', 'corrplot')

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

# Load data ---------------------------------------------------------------

climate <- read.csv(here('DataInput', 
                         'climate',
                         'Climate_IMBCR_Grid_data_1984-2022.csv'))

# Variables ---------------------------------------------------------------

#from:
#https://www.worldclim.org/data/bioclim.html

# DONE BIO1 = Annual Mean Temperature
# DONE BIO2 = Mean Diurnal Range (Mean of monthly (max temp - min temp))
# DONE BIO3 = Isothermality (BIO2/BIO7) (×100)
# DONE BIO4 = Temperature Seasonality (standard deviation ×100)
# DONE BIO5 = Max Temperature of Warmest Month
# DONE BIO6 = Min Temperature of Coldest Month
# DONE BIO7 = Temperature Annual Range (BIO5-BIO6)
# DONE BIO8 = Mean Temperature of Wettest Quarter
# DONE BIO9 = Mean Temperature of Driest Quarter
# DONE BIO10 = Mean Temperature of Warmest Quarter
# DONE BIO11 = Mean Temperature of Coldest Quarter
# DONE BIO12 = Annual Precipitation
# DONE BIO13 = Precipitation of Wettest Month
# DONE BIO14 = Precipitation of Driest Month
# DONE BIO15 = Precipitation Seasonality (Coefficient of Variation)
# DONE BIO16 = Precipitation of Wettest Quarter
# DONE BIO17 = Precipitation of Driest Quarter
# DONE BIO18 = Precipitation of Warmest Quarter
# DONE BIO19 = Precipitation of Coldest Quarter

# Get ones already computed in ClimateNA ----------------------------------

# BIO1 = Annual Mean Temperature
# BIO12 = Annual Precipitation

climate2 <- climate %>%
  dplyr::select(Grid_ID, PriorityLandscape, 
                Grid_Lat_NAD83, Grid_Long_NAD83,
                Elev_LF2020, YR, MAT, MAP)

# Individual variables in tidy "long" format ------------------------------

# Monthly data ------------------------------------------------------------

#MONTHLY DATA
max_temp <- climate %>%
  dplyr::select(Grid_ID, YR,
                Tmax01:Tmax12) %>%
  pivot_longer(Tmax01:Tmax12,
               names_to = "month",
               values_to = "tmax") %>%
  mutate(month = str_sub(month, 5, nchar(month))) %>%
  mutate(month = as.numeric(month))

min_temp <- climate %>%
  dplyr::select(Grid_ID, YR,
                Tmin01:Tmin12) %>%
  pivot_longer(Tmin01:Tmin12,
               names_to = "month",
               values_to = "tmin") %>%
  mutate(month = str_sub(month, 5, nchar(month))) %>%
  mutate(month = as.numeric(month))

mean_temp <- climate %>%
  dplyr::select(Grid_ID, YR,
                Tave01:Tave12) %>%
  pivot_longer(Tave01:Tave12,
               names_to = "month",
               values_to = "tave") %>%
  mutate(month = str_sub(month, 5, nchar(month))) %>%
  mutate(month = as.numeric(month))

ppt <- climate %>%
  dplyr::select(Grid_ID, YR,
                PPT01:PPT12) %>%
  pivot_longer(PPT01:PPT12,
               names_to = "month",
               values_to = "ppt") %>%
  mutate(month = str_sub(month, 4, nchar(month))) %>%
  mutate(month = as.numeric(month))

# Monthly derived values --------------------------------------------------

# BIO2 = Mean Diurnal Range (Mean of monthly (max temp - min temp))
bio2 <- max_temp %>%
  left_join(min_temp, by = c("Grid_ID", "YR", 'month')) %>%
  rowwise() %>%
  mutate(diff = tmax-tmin) %>%
  ungroup() %>%
  group_by(Grid_ID, YR) %>%
  summarise(Mean_Diurnal_Range = mean(diff)) %>%
  ungroup()

# BIO4 = Temperature Seasonality (standard deviation(monthlyTave) ×100)
bio4 <- mean_temp %>%
  group_by(Grid_ID, YR) %>%
  summarise(Temperature_Seasonality = sd(tave) * 100)

# BIO5 = Max Temperature of Warmest Month
bio5 <- max_temp %>%
  group_by(Grid_ID, YR) %>%
  filter(tmax == max(tmax)) %>%
  dplyr::select(-month) %>%
  distinct(Grid_ID, YR, tmax) %>%
  rename(Tmax_WarmestM = tmax)

# BIO6 = Min Temperature of Coldest Month
bio6 <- min_temp %>%
  group_by(Grid_ID, YR) %>%
  filter(tmin == min(tmin)) %>%
  dplyr::select(-month) %>%
  distinct(Grid_ID, YR, tmin) %>%
  rename(Tmin_ColdestM = tmin)

# BIO7 = Temperature Annual Range (BIO5-BIO6)
bio7 <- bio5 %>%
  left_join(bio6, by = c("Grid_ID", "YR")) %>%
  rowwise() %>%
  mutate(T_Annual_Range = Tmax_WarmestM - Tmin_ColdestM) %>%
  dplyr::select(-Tmax_WarmestM, -Tmin_ColdestM)

# BIO3 = Isothermality (BIO2/BIO7) (×100)
bio3 <- bio2 %>%
  left_join(bio7, by = c("Grid_ID", "YR")) %>%
  rowwise() %>%
  mutate(Isothermality = (Mean_Diurnal_Range/T_Annual_Range)*100) %>%
  dplyr::select(-Mean_Diurnal_Range , -T_Annual_Range)

# BIO13 = Precipitation of Wettest Month
bio13 <- ppt %>%
  group_by(Grid_ID, YR) %>%
  filter(ppt == max(ppt)) %>%
  dplyr::select(-month) %>%
  distinct(Grid_ID, YR, ppt) %>%
  rename(PPT_WettestM = ppt)

# BIO14 = Precipitation of Driest Month
bio14 <- ppt %>%
  group_by(Grid_ID, YR) %>%
  filter(ppt == min(ppt)) %>%
  dplyr::select(-month) %>%
  distinct(Grid_ID, YR, ppt) %>%
  rename(PPT_DriestM = ppt)

# BIO15 = Precipitation Seasonality (Coefficient of Variation)
#BIO15 = (SD(PPT_monthly)/(1 + (BIO12/12))*100
bio15 <- ppt %>%
  group_by(Grid_ID, YR) %>%
  summarise(SD_PPT = sd(ppt)) %>%
  ungroup() %>%
  left_join(climate2, by = c("Grid_ID", "YR")) %>%
  rowwise() %>%
  mutate(PPT_seasonality = (SD_PPT/(1+MAP/12))*100) %>%
  dplyr::select(Grid_ID, YR, PPT_seasonality)

# Quarterly values --------------------------------------------------------

quarter <- mean_temp %>%
  left_join(ppt, by = c('Grid_ID', "YR", 'month')) %>%
  group_by(Grid_ID) %>%
  arrange(Grid_ID, YR, month) %>%
  mutate(ppt_1 = lead(ppt, n = 1),
         ppt_2 = lead(ppt, n = 2),
         tave_1 = lead(tave, n =1),
         tave_2 = lead(tave, n = 2)) %>%
  rowwise() %>%
  mutate(quarter_sum_tave = sum(c(tave, tave_1, tave_2), na.rm = T),
         quarter_sum_ppt = sum(c(ppt, ppt_1, ppt_2),na.rm = T),
         quarter_mean_tave = mean(c(tave, tave_1, tave_2))) %>%
  ungroup()

# Derive quarterly variables ----------------------------------------------

#mean of quarter with largest/smallest (max/min) sum ppt
#taking the first instance in a tie
# BIO8 = Mean Temperature of Wettest Quarter
bio8 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_ppt == max(quarter_sum_ppt)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_mean_tave) %>%
  rename(Tave_WettestQ = quarter_mean_tave)

# BIO9 = Mean Temperature of Driest Quarter
bio9 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_ppt == min(quarter_sum_ppt)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_mean_tave) %>%
  rename(Tave_DriestQ = quarter_mean_tave)

#mean of quarter with largest/smallest(max/min) sum temp
# BIO10 = Mean Temperature of Warmest Quarter
bio10 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_tave == max(quarter_sum_tave)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_mean_tave) %>%
  rename(Tave_WarmestQ = quarter_mean_tave)

# BIO11 = Mean Temperature of Coldest Quarter
bio11 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_tave == min(quarter_sum_tave)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_mean_tave) %>%
  rename(Tave_ColdestQ = quarter_mean_tave)


#precipitation

#sum of quarter with largest/smallest sum ppt
# BIO16 = Precipitation of Wettest Quarter
bio16 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_ppt == max(quarter_sum_ppt)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_sum_ppt) %>%
  rename(PPT_WetestQ = quarter_sum_ppt)

# BIO17 = Precipitation of Driest Quarter
bio17 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_ppt == min(quarter_sum_ppt)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_sum_ppt) %>%
  rename(PPT_DriestQ = quarter_sum_ppt)

#sum of quarter with largest sum/smallest sum temp
# BIO18 = Precipitation of Warmest Quarter
bio18 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_tave == max(quarter_sum_tave)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_sum_ppt) %>%
  rename(PPT_WarmestQ = quarter_sum_ppt)

# BIO19 = Precipitation of Coldest Quarter
bio19 <- quarter %>%
  group_by(Grid_ID, YR) %>%
  filter(quarter_sum_tave == min(quarter_sum_tave)) %>%
  filter(row_number() == 1) %>%
  dplyr::select(Grid_ID, YR, quarter_sum_ppt) %>%
  rename(PPT_ColdestQ = quarter_sum_ppt)


# Combine -----------------------------------------------------------------

climate3 <- purrr::reduce(list(climate2, bio2, bio3,
                     bio4, bio5, bio6,
                     bio7, bio8, bio9,
                     bio10, bio11, bio13, 
                     bio14, bio15, bio16, 
                     bio17, bio18, bio19),
                dplyr::left_join, by = c("Grid_ID", "YR")) %>%
  # put in order from the source I drew them from
  dplyr::select(Grid_ID, PriorityLandscape,
                Grid_Lat_NAD83,Grid_Long_NAD83,
                Elev_LF2020, YR,                     
                MAT, Mean_Diurnal_Range,     
                Isothermality, Temperature_Seasonality,
                Tmax_WarmestM, Tmin_ColdestM,
                T_Annual_Range, Tave_WettestQ,
                Tave_DriestQ, Tave_WarmestQ,
                Tave_ColdestQ, MAP,
                PPT_WettestM, PPT_DriestM,
                PPT_seasonality, PPT_WetestQ,
                PPT_DriestQ, PPT_WarmestQ,           
                PPT_ColdestQ)


# Export ------------------------------------------------------------------

write.csv(climate3, here('DataInput','cov.clean',
                         'BioClim_climate.csv'))
# Check correlation -------------------------------------------------------

cor <- climate3 %>%
  dplyr::select(MAT, Mean_Diurnal_Range,     
                Isothermality, Temperature_Seasonality,
                Tmax_WarmestM, Tmin_ColdestM,
                T_Annual_Range, Tave_WettestQ,
                Tave_DriestQ, Tave_WarmestQ,
                Tave_ColdestQ, MAP,
                PPT_WettestM, PPT_DriestM,
                PPT_seasonality, PPT_WetestQ,
                PPT_DriestQ, PPT_WarmestQ,           
                PPT_ColdestQ)

cor_mat <- cor(cor, use ='complete.obs')

corrplot(cor_mat, 
         method = "number", 
         type = "lower", 
         diag = F,
         addCoefasPercent = T)
