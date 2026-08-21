#Exploring correlation among covariates
#Ana Miller-ter Kuile
#August 6, 2024

#exploring correlation among covariates

# Load packages -----------------------------------------------------------

package.list <- c("here", "tidyverse",
                  'corrplot')

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

# Load data ---------------------------------------------------------------

grid_data <- read.csv(here('DataInput','cov.clean',
                           'Grid_Level_Covariates.csv'))

# Look at correlation -----------------------------------------------------

# Grid-level --------------------------------------------------------------

cor_grid <- grid_data %>%
  dplyr::select(MAT:size_wild_9000, Sper:FED_1000_mean)

grid_cor_mat <- cor(cor_grid, use ='complete.obs')

#Climate seems to only be correlated with itself, so can remove those 
#variables and try again

cor_grid2 <- grid_data %>%
  dplyr::select(ysf_rx_1000:size_wild_9000, Sper:FED_1000_mean)

grid_cor_mat2 <- cor(cor_grid2, use ='complete.obs')

cor_clim <- grid_data %>%
  dplyr::select(MAT:Temperature_Seasonality,
                T_Annual_Range, MAP,
                PPT_seasonality,
                Tave_WettestQ:Tave_ColdestQ,
                PPT_WetestQ:PPT_ColdestQ,
                Tmax_WarmestM, Tmin_ColdestM,
                PPT_WettestM:PPT_DriestM)

cor_mat_clim <- cor(cor_clim, use ='complete.obs')

#monthly and quarterly
cor_clim_qy <- grid_data %>%
  dplyr::select(MAT:Temperature_Seasonality,
                T_Annual_Range, MAP,
                PPT_seasonality,
                Tave_WettestQ:Tave_ColdestQ,
                PPT_WetestQ:PPT_ColdestQ)

cor_mat_climqy <- cor(cor_clim_qy, use ='complete.obs')


# Remove 9km from grid level ----------------------------------------------


#Separate by wild and Rx, since these are 
#never correlated
#wildfire
cor_grid_wf <- cor_grid2 %>%
  dplyr::select(ysf_wild_1000,n_wild_1000,
                sev_wild_1000, pd_wild_1000,
                size_wild_1000)

grid_cor_wf <- cor(cor_grid_wf, use ='complete.obs')


#rx fire
cor_grid_rx <- cor_grid2 %>%
  dplyr::select(ysf_rx_1000,
                sev_rx_1000, pd_rx_1000,
                size_rx_1000, Sper:Cper)

grid_cor_rx <- cor(cor_grid_rx, use ='complete.obs')


# All habitat at 1000 -----------------------------------------------------

cor_grid1000 <- cor_grid2 %>%
  dplyr::select(ysf_rx_1000, n_rx_1000,
                sev_rx_1000, ysf_wild_1000,
                n_wild_1000, sev_wild_1000,
                Sper:RoadDistMeters_mean,
                CH_1000_mean:FED_1000_mean)
  
grid_cor_1000 <- cor(cor_grid1000, use ='complete.obs')

corrplot(grid_cor_1000,
         type = 'lower',
         diag = F)


# Observations from this --------------------------------------------------

#as above - climate only correlated with itself still
#SPEr,CPEr only still correlated with themselves
#wild and rx fire only ever correlated with themselves
#need to explore anthro and habitat separately because hard to tell
anthro_hab_df <- cor_grid2  %>%
  dplyr::select(NoiseExceed_mean,
                RoadDistMeters_mean,
                CH_1000_mean: FED_1000_mean)
     
anthro_hab_1000 <- cor(anthro_hab_df, use ='complete.obs')

corrplot(anthro_hab_1000,
         type = 'lower',
         method = "number",
         diag = F)


