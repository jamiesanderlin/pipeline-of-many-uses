# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 04/04/2025
# Update: 09/29/2025

# Code purpose: wrangle anthropogenic data 

#################################### Intro #####################################

# Name: anthro.wrangle
# Description:  function to wrangle anthropogenic data for JAGS model inputs, including
#              3 standardized covariates at grids 

#Background: 3 covariates were selected from group discussion. They are 
#             noise exceedance, road distance, artificial light at night

################################# Arguments ####################################
# cleaneddat:
#       dataframe containing cleaned and summarized spatial data

# grid.loc:
#       dataframe containing grid ID information

# years:
#       list with dimension n.years containing years of study

################################## Output ######################################

# antrhodata list saved to global environment. Contains 3 antrho covariates 
# only outputs years of bird observation data and locations of priority landscapes

################################################################################

anthro.wrangle <- function(cleaneddat,grid.loc,years){
  
  #merge cleaned data with grid locations by Grid ID to use the same grid number (GridNumber)
  #in bird data and all other covariates
  fulldat <- inner_join(cleaneddat,grid.loc, by="Grid_ID")
  
  #select only relevant fields)
  fulldat <- fulldat %>%
    select(Grid_ID,GridNumber,YR,NoiseExceed_mean,RoadDistMeters_mean,L_1000_mean)

  #filter by only years in bird data
  fulldat.filtered <- fulldat %>% filter(YR %in% years)
  
  #make sure it is ordered by grid ID
  fulldat.filtered <- fulldat.filtered %>% arrange(GridNumber)
  
  #_________________________________________________________________
  #noise and distance do not change over years (vector size: site)
  #_________________________________________________________________
  noise.rds <- fulldat.filtered %>%
    select(Grid_ID,GridNumber,NoiseExceed_mean,RoadDistMeters_mean)
  
  #remove duplicate rows
  noise.rds.nd <- noise.rds %>%
    distinct(.keep_all = TRUE)
  
  #now account for missing points
  noise.rds.df <- left_join(grid.loc,noise.rds.nd, by='GridNumber')
  
  noise <- noise.rds.df$NoiseExceed_mean
  roaddist <- noise.rds.df$RoadDistMeters_mean
  
  #_________________________________________________________________
  #only light changes over years (matrix size: site x years)
  #_________________________________________________________________
  #need to reformat
  light <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  
  records <- dim(fulldat.filtered)[1]
  
  for(i in 1:records){
    light[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$L_1000_mean[i]
  }
  
  #_________________________________________________________________
  #standardize data
  
  noise.std <- scale(noise)
  roaddist.std <- scale(roaddist)
  light.std <- scale(light)

  #check for NA and if there are some, insert with 0 (imputation with mean)
  noise.std[is.na(noise.std)] <- 0
  roaddist.std[is.na(roaddist.std)] <- 0
  light.std[is.na(light.std)] <- 0

  anthrodata <- list('noise' = noise.std,
                        'road'= roaddist.std,
                        'light' = light.std,
                     'noise.notstd' = noise,
                     'road.notstd' = roaddist,
                     'light.notstd' = light)
                      
  list2env(anthrodata ,.GlobalEnv)
}