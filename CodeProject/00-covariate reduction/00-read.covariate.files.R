#Ana Miller-ter Kuile
#August 1, 2024
#read and combine covariate files

#this script reads in the landscape covariate files from each of the 
#folders. It then creates dataframes for each, keeping track of 
#priority landscape areas for each

#the end result is a main dataframe of all covariates
#for all points (in tidy format)

# Load packages -----------------------------------------------------------

package.list <- c("here", "tidyverse", 
                  'readxl')

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

# Load data ---------------------------------------------------------------

# Climate data ------------------------------------------------------------

#compiled the climate data
#that are generally biologically relevant to a lot of species:
#https://www.worldclim.org/data/bioclim.html

climate <- read.csv(here('DataInput','cov.clean',
                         'BioClim_climate.csv'))

#COMPLETE

# FACTS -------------------------------------------------------------------

## Canopy, Ladder, and Surface Fuels categories ("Cper", "Lper", "Sper")

#get facts data into one DF
facts_files <- list.files(path = here('DataInput','FACTS'),
                         pattern = ".csv$",
                         recursive = T,
                         all.files = T,
                         full.names = T)

facts_list <- lapply(facts_files, function(x) read.csv(x))

names(facts_list) <- tools::file_path_sans_ext(basename(facts_files))

facts_df <- bind_rows(facts_list, .id = 'ID')

facts_df2 <- facts_df %>%
  pivot_longer(Sper0009:Cper1322,
               names_to = "variable",
               values_to = 'value') %>%
  mutate(YR = str_sub(variable, (nchar(variable)-1), nchar(variable)),
         variable = str_sub(variable, 1, 4)) %>%
  mutate(YR = paste0("20", YR),
         YR = as.numeric(YR)) %>%
  pivot_wider(names_from = 'variable',
              values_from = 'value') %>%
  dplyr::select(Grid_ID, YR, BCR, MgmtEntity, MgmtRegion,
                MgmtUnit, MgmtDistrict, County, State, inPL,
                Sper, Lper, Cper)

#COMPLETE

# Fire --------------------------------------------------------------------

fire_pt_files <- list.files(path = here('DataInput','fire'),
                          pattern = "Pts.*\\.csv$",
                          #recursive = T,
                          #all.files = T,
                          full.names = T)

fire_pt_list <- lapply(fire_pt_files, function(x) read.csv(x))

names(fire_pt_list) <- tools::file_path_sans_ext(basename(fire_pt_files))

fire_pt_df <- bind_rows(fire_pt_list, .id = 'ID') %>%
  rename(YR = survey_yr)

fire_grid_files <- list.files(path = here('DataInput','fire'),
                            pattern = "Grid*.*\\.csv$",
                            #recursive = T,
                            #all.files = T,
                            full.names = T)

fire_grid_list <- lapply(fire_grid_files, function(x) read.csv(x))

names(fire_grid_list) <- tools::file_path_sans_ext(basename(fire_grid_files))

fire_grid_df <- bind_rows(fire_grid_list, .id = 'ID')

fire_1000 <- fire_grid_df %>%
  filter(str_detect(ID, "w1000")) %>%
  rename(YR = survey_yr,
         ysf_rx_1000 = ysf_rx,
         ysf_wild_1000= ysf_wild,
         n_rx_1000 = n_rx,
         n_wild_1000 = n_wild,
         sev_rx_1000 = sev_rx,
         sev_wild_1000 = sev_wild,
         pd_rx_1000 = pd_rx,
         pd_wild_1000 = pd_wild,
         size_rx_1000= size_rx,
         size_wild_1000= size_wild) %>%
  dplyr::select(-ID, -buff_width)

fire_9000 <- fire_grid_df %>%
  filter(str_detect(ID, "w9000")) %>%
  rename(YR = survey_yr, 
         ysf_rx_9000 = ysf_rx,
         ysf_wild_9000= ysf_wild,
         n_rx_9000 = n_rx,
         n_wild_9000 = n_wild,
         sev_rx_9000 = sev_rx,
         sev_wild_9000 = sev_wild,
         pd_rx_9000 = pd_rx,
         pd_wild_9000 = pd_wild,
         size_rx_9000= size_rx,
         size_wild_9000= size_wild) %>%
  dplyr::select(-ID, -buff_width)

# Grid level anthro/habitat -----------------------------------------------

anth_hab <- read.csv(here('DataInput','cov.clean',
                          'Grid_Level_Covariates_additional.csv')) 
anthro <- anth_hab %>%
  dplyr::select(Grid_ID, YR, NoiseExceed_mean,
                RoadDistMeters_mean)

hab_1000 <- anth_hab %>%
  dplyr::select(Grid_ID, YR, CH_1000_mean,
                L_1000_mean, CanCov_1000_mean,
                VegDep_1000_mean, CanBulkDen_1000_mean,
                FED_1000_mean)

hab_9000 <- anth_hab %>%
  dplyr::select(Grid_ID, YR,  CH_9000_mean,
                L_9000_mean, CanCov_9000_mean,
                VegDep_9000_mean, CanBulkDen_9000_mean,
                FED_9000_mean)
              
# Combine grid data -------------------------------------------------------

#climate, fire, facts
grid_covariates <- purrr::reduce(list(climate, fire_1000,
                                         fire_9000, facts_df2, 
                                      anthro, hab_9000, hab_1000),
                                    dplyr::left_join, by = c("Grid_ID", "YR")) 


# Get grid and landscape metadata for point data --------------------------

grid_IDs <- grid_covariates %>%
  dplyr::select(Grid_ID, PriorityLandscape) %>%
  distinct(Grid_ID, PriorityLandscape)

# Outputs -----------------------------------------------------------------

write.csv(grid_covariates, here('DataInput','cov.clean',
                                'Grid_Level_Covariates.csv'),
          row.names = F)
