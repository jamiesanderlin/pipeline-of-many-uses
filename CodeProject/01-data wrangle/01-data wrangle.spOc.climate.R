# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 04/04/2025
# Update: 09/29/2025

# Code purpose: wrangle climate data 

#################################### Intro #####################################

# Name: climate.wrangle
# Description:  function to wrangle climate data for JAGS model inputs, including
#              8 standardized covariates at grids, elevation, and latitude

#Background: 8 covariates were selected from group discussion. They are MAT,
#            isothermality, temperature seasonality, MAP, PPT seasonality,
#            T average wettest quarter, T average driest quarter, PPT wartmest
#            quarter

################################# Arguments ####################################
# cleaneddat:
#       dataframe containing cleaned and summarized spatial data

# grid.loc:
#       dataframe containing grid ID information

# years:
#       list with dimension n.years containing years of study

################################## Output ######################################

# climatedata list saved to global environment. Contains 8 climate covariates, 
#elevation, and latitude. only outputs years of bird observation data for now

################################################################################

climate.wrangle <- function(cleaneddat,grid.loc,years){
  
  #merge cleaned data with grid locations by Grid ID to use the same grid number (OID_)
  #in bird data and all other covariates
  fulldat <- inner_join(cleaneddat,grid.loc, by="Grid_ID")
  
  #select only relevant fields)
  fulldat <- fulldat %>%
    select(Grid_ID,GridNumber,Elev_LF2020,YR,MAT,Isothermality, Temperature_Seasonality, MAP,
           PPT_seasonality, Tave_WettestQ, Tave_DriestQ, PPT_WarmestQ)

  #filter by only years in bird data
  fulldat.filtered <- fulldat %>% filter(YR %in% years)
  
  #make sure it is ordered by grid ID
  fulldat.filtered <- fulldat.filtered %>% arrange(GridNumber)
  
  #_________________________________________________________________
  #the only covariate that does not change by year is elevation (vector size: site)
  #_________________________________________________________________
  elev.df <- fulldat.filtered %>%
    select(Grid_ID,GridNumber,Elev_LF2020)
  
  #remove duplicate rows
  elev.nd <- elev.df %>%
    distinct(.keep_all = TRUE)
  
  #now account for missing points
  elev.full.df <- left_join(grid.loc,elev.nd, by='GridNumber')
  
  elev <- elev.full.df$Elev_LF2020
  
  lat <- grid.loc$Grid_N_NAD83
  
  #_________________________________________________________________
  #everything else (matrix size: site x years)
  #_________________________________________________________________
  #need to reformat
  MAT <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  Isothermality <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  Temperature_Seasonality <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  MAP <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  PPT_seasonality <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  Tave_WettestQ <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  Tave_DriestQ <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  PPT_WarmestQ <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))

  records <- dim(fulldat.filtered)[1]
  
  for(i in 1:records){
    MAT[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$MAT[i]
    Isothermality[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$Isothermality[i]
    Temperature_Seasonality[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$Temperature_Seasonality[i]
    MAP[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$MAP[i]
    PPT_seasonality[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$PPT_seasonality[i]
    Tave_WettestQ[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$Tave_WettestQ[i]
    Tave_DriestQ[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$Tave_DriestQ[i]
    PPT_WarmestQ[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$PPT_WarmestQ[i]
  }
  
  #_________________________________________________________________
  #standardize data
  
  elev.std <- scale(elev)
  latitude.std <- scale(lat)
  MAT.std <- scale(MAT)
  Isothermality.std <- scale(Isothermality)
  Temperature_Seasonality.std <- scale(Temperature_Seasonality)
  MAP.std <- scale(MAP)
  PPT_seasonality.std <- scale(PPT_seasonality)
  Tave_WettestQ.std <- scale(Tave_WettestQ)
  Tave_DriestQ.std <- scale(Tave_DriestQ)
  PPT_WarmestQ.std <- scale(PPT_WarmestQ)
  
  #check for NA and if there are some, insert with 0 (imputation with mean)
  elev.std[is.na(elev.std)] <- 0
  latitude.std[is.na(latitude.std)] <- 0
  MAT.std[is.na(MAT.std)] <- 0
  Isothermality.std[is.na(Isothermality.std)] <- 0
  Temperature_Seasonality.std[is.na(Temperature_Seasonality.std)] <- 0
  MAP.std[is.na(MAP.std)] <- 0
  PPT_seasonality.std[is.na(PPT_seasonality.std)] <- 0
  Tave_WettestQ.std[is.na(Tave_WettestQ.std)] <- 0
  Tave_DriestQ.std[is.na(Tave_DriestQ.std)] <- 0
  PPT_WarmestQ.std[is.na(PPT_WarmestQ.std)] <- 0

  climatedata <- list('elevation' = elev.std,
                      'latitude' = latitude.std,
                        'MAT'= MAT.std,
                        'iso' = Isothermality.std,
                        'Tseason'= Temperature_Seasonality.std,
                        'MAP' = MAP.std,
                        'PPTSeason' = PPT_seasonality.std,
                        'TaveWeQ'= Tave_WettestQ.std,
                        'TaveDQ' = Tave_DriestQ.std,
                        'PPTWaQ' = PPT_WarmestQ.std,
                      'elevation.notstd' = elev,
                      'latitude.notstd' = lat,
                      'MAT.notstd'= MAT,
                      'iso.notstd' = Isothermality,
                      'Tseason.notstd'= Temperature_Seasonality,
                      'MAP.notstd' = MAP,
                      'PPTSeason.notstd' = PPT_seasonality,
                      'TaveWeQ.notstd'= Tave_WettestQ,
                      'TaveDQ.notstd' = Tave_DriestQ,
                      'PPTWaQ.notstd' = PPT_WarmestQ)
                      
  list2env(climatedata ,.GlobalEnv)
}