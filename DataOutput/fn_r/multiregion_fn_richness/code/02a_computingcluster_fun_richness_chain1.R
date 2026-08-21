# Load packages -----------------------------------------------------------

# Load packages, here and tidyverse for coding ease, 
package.list <- c("dplyr", 'tidyr') 

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

# Load data ---------------------------------------------------------------
#input data for model to pull out metadata on IDs for birds,
#grids, and years
model_data <- readRDS('/inputs/R3_4FRI_EnchantedCircle_Prescott_modeldata.rds')


bird_list <- read.csv('/inputs/R3_bird_list.csv')

bird_list <- bird_list %>%
  dplyr::select(-X)

#samples from all three chains for z occupancy
#sample, species, grid, year, chain, z
z1 <- readRDS('/outputs/full/R3_4FRI_EnchantedCircle_Prescott_zsamples1.rds')

# z2 <- readRDS('/scratch/atm234/multiregion_birds/Region3/outputs/full/R3_4FRI_EnchantedCircle_Prescott_zsamples2.rds')
# 
# z3 <- readRDS('/scratch/atm234/multiregion_birds/Region3/outputs/full/R3_4FRI_EnchantedCircle_Prescott_zsamples3.rds')

#need to put on monsoon!!
fn_groups <- read.csv('/inputs/R3_conifer_functional_groups.csv')

# Pull out IDs for everything to blend with posteriors --------------------

ys <- model_data$y

ynames <- dimnames(ys)

#"Species", "Grid", "Year"
species <- as.data.frame(ynames[[1]]) %>%
  rename(birdcode = `ynames[[1]]`) %>%
  mutate(Species = 1:n()) %>%
  mutate(Species = as.character(Species))

grid <- as.data.frame(ynames[[2]]) %>%
  rename(gridID = `ynames[[2]]`) %>%
  mutate(Grid = 1:n()) %>%
  mutate(Grid = as.character(Grid))

year <- as.data.frame(ynames[[3]]) %>%
  rename(yrID = `ynames[[3]]`) %>%
  mutate(Year = 1:n()) %>%
  mutate(Year = as.character(Year))

# Combine all datasets ----------------------------------------------------

#blend metadata
zdf <- z1 %>%
  #bind_rows(z2) %>%
  #bind_rows(z3) %>%
  left_join(species, by = "Species") %>%
  left_join(grid, by = "Grid") %>%
  left_join(year, by = "Year") %>%
  left_join(bird_list, by = "birdcode") %>%
  left_join(fn_groups, by = "species") 


# Functions ---------------------------------------------------------------

#need: 
#1. richness (number of functional groups) by 
## Site Year Sample
#2. count by site year sample of species within each functional group 
## (zero filled)

fun_richness_fun <- function(df, functional_group){
  richness <- df %>%
    dplyr::filter(value > 0) %>%
    distinct(Sample, Grid, Year, {{functional_group}}) %>%
    group_by(Sample, Grid, Year) %>%
    tally() %>%
    ungroup() 
  
  return(richness)
}

# Get conifer summaries ---------------------------------------------------

zdf_less <- zdf %>%
  filter(!is.na(dispersal_group))

conifer_richness <- fun_richness_fun(df = zdf_less,
                                     dispersal_group)

saveRDS(conifer_richness, file='/outputs/R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_chain1.rds')
