# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 04/09/2025
# update: 09/29/2025

# Code purpose: wrangle veg data 

#################################### Intro #####################################

# Name: anthro.wrangle
# Description:  function to wrangle vegetation data for JAGS model inputs, including
#              4 standardized covariates at grids 

#Background: 4 covariates were selected from group discussion. They are 
#             canopy cover, vegetation departure, canopy bulk density, forest edge density

################################# Arguments ####################################
# cleaneddat:
#       dataframe containing cleaned and summarized spatial data

# grid.loc:
#       dataframe containing grid ID information

# years:
#       list with dimension n.years containing years of study

################################## Output ######################################

# vegdata list saved to global environment. Contains 4 veg covariates 

################################################################################

veg.wrangle <- function(cleaneddat,grid.loc,years){
  
  #merge cleaned data with grid locations by Grid ID to use the same grid number (GridNumber)
  #in bird data and all other covariates
  fulldat <- inner_join(cleaneddat,grid.loc, by="Grid_ID")
  
  #select only relevant fields for canopy cover, vegetation departure, 
  #canopy bulk density, forest edge density
  fulldat <- fulldat %>%
    select(Grid_ID,GridNumber,YR,CanCov_1000_mean,VegDep_1000_mean,CanBulkDen_1000_mean,FED_1000_mean)

  #filter by only years in bird data
  fulldat.filtered <- fulldat %>% filter(YR %in% years)
  
  #make sure it is ordered by grid ID
  fulldat.filtered <- fulldat.filtered %>% arrange(GridNumber)
  
  #_________________________________________________________________
  #all covariates change over years (matrix size: site x years)
  #_________________________________________________________________
  #need to reformat
  cancov <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  vegdep <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  canbulkden <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  foredgeden <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  
  records <- dim(fulldat.filtered)[1]
  
  for(i in 1:records){
    cancov[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$CanCov_1000_mean[i]
    vegdep[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$VegDep_1000_mean[i]
    canbulkden[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$CanBulkDen_1000_mean[i]
    foredgeden[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$FED_1000_mean[i]
  }
  
  #assume veg data are similar at sites for previous years, so do the following:
  #use 2022 data for 2023 data
  cancov[,'2023'] <- cancov[,'2022']
  vegdep[,'2023'] <- vegdep[,'2022']
  canbulkden[,'2023'] <- canbulkden[,'2022']
  foredgeden[,'2023'] <- foredgeden[,'2022']
  
  #need to backfill because remotely sensed info is only available during certain years.
  for (i in 1:length(years)){
    if (years[i]<2012){
      cancov[,i] <- cancov[,'2012']
      vegdep[,i] <- vegdep[,'2012']
      canbulkden[,i] <- canbulkden[,'2012']
      foredgeden[,i] <- foredgeden[,'2012']
    }
    
    if (years[i]==2013){
      cancov[,i] <- cancov[,'2012']
      vegdep[,i] <- vegdep[,'2012']
      canbulkden[,i] <- canbulkden[,'2012']
      foredgeden[,i] <- foredgeden[,'2012']
    }
    
    if (years[i]>2014 & years[i]<2019){
      cancov[,i] <- cancov[,'2014']
      vegdep[,i] <- vegdep[,'2014']
      canbulkden[,i] <- canbulkden[,'2014']
      foredgeden[,i] <- foredgeden[,'2014']
    }
    
    if (years[i]==2019){
      vegdep[,i] <- vegdep[,'2018']
      canbulkden[,i] <- canbulkden[,'2018']
      foredgeden[,i] <- foredgeden[,'2018']
    }
    
    if (years[i]==2021){
      cancov[,i] <- cancov[,'2020']
      vegdep[,i] <- vegdep[,'2020']
      canbulkden[,i] <- canbulkden[,'2020']
      foredgeden[,i] <- foredgeden[,'2020']
    }
  }
  
  #_________________________________________________________________
  #standardize data
  
  cancov.std <- scale(cancov)
  vegdep.std <- scale(vegdep)
  canbulkden.std <- scale(canbulkden)
  foredgeden.std <- scale(foredgeden)

  #fill in a few NAs
  cancov.std[is.na(cancov.std)] <- 0
  vegdep.std[is.na(vegdep.std)] <- 0
  canbulkden.std[is.na(canbulkden.std)] <- 0
  foredgeden.std[is.na(foredgeden.std)] <- 0

  vegdata <- list('cancov' = cancov.std,
                  'vegdep'= vegdep.std,
                  'canbulkden' = canbulkden.std,
                  'foredgeden' = foredgeden.std,
                  'cancov.notstd' = cancov,
                  'vegdep.notstd'= vegdep,
                  'canbulkden.notstd' = canbulkden,
                  'foredgeden.notstd' = foredgeden)
                      
  list2env(vegdata ,.GlobalEnv)
}