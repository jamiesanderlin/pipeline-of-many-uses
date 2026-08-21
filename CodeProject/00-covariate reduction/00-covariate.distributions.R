

# Load packages -----------------------------------------------------------


package.list <- c("here", "tidyverse",
                  'corrplot', 'ggridges')

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

theme_set(theme_bw())
# Load data ---------------------------------------------------------------

grid_data <- read.csv(here('DataInput','cov.clean',
                           'Grid_Level_Covariates.csv'))


# Which landscapes have less temporal data? -------------------------------

grid_data2 <- grid_data %>%
  filter(!PriorityLandscape %in% c("Colorado Front Range", "FourFRI"))


# Grid variables ----------------------------------------------------------

# Set variable groups -----------------------------------------------------

names <- colnames(grid_data)

climate_grid_names <- names[8:26]

fire_grid_names <- names[27:46]

facts_grid_names <- names[55:57]

# Prep dataframe of grid data ---------------------------------------------


#idea: get the facet ~ landscape
#make color = category of the covariate
#x = covariate, y = distribution

grid_landscapes <- grid_data %>%
  dplyr::select(Grid_ID, PriorityLandscape,
                YR, MAT:size_wild_9000,
                Sper:Cper) %>%
  mutate(across(MAT:Cper, scale)) %>%
  pivot_longer(MAT:Cper,
               names_to = "variable",
               values_to = "value") %>%
  mutate(category = case_when(variable %in% climate_grid_names ~ "Climate",
                              variable %in% fire_grid_names ~ "Fire",
                              variable %in% facts_grid_names ~ "Management"))


# ggplot(grid_landscapes, aes(x = value, y = variable, fill = category)) +
#   geom_violin() +
#   facet_wrap(category~PriorityLandscape, scales = "free_y") +
#   scale_x_sqrt()

#YIKES really hard to see

climate_grid_fig <- grid_landscapes %>%
  filter(category == "Climate") %>%
  ggplot(aes(x = value, y = variable)) +
  geom_violin() +
  facet_wrap(~PriorityLandscape) 
  
fire_grid_fig <- grid_landscapes %>%
  filter(category == "Fire") %>%
  ggplot(aes(x = value, y = variable)) +
  geom_violin() +
  facet_wrap(~PriorityLandscape) 

mgmt_grid_fig <- grid_landscapes %>%
  filter(category == "Management") %>%
  ggplot(aes(x = value, y = variable)) +
  geom_violin() +
  facet_wrap(~PriorityLandscape) +
  scale_x_log10()


