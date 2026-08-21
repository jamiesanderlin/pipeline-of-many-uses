# Data wrangle
# RMRS 
# Author: Jamie Sanderlin, Jessie Golding
# Date: 1/15/2025
# Update: 9/29/2025

# Code purpose: wrangle IMBCR bird data 

#################################### Intro #####################################

# Name: bird.wrangle
# Description:  function to wrangle bird data for JAGS model inputs, including
#               the observation Y matrix, all detection covariates at points,
#               and other model inputs

################################# Arguments ####################################
# birddat:
#       dataframe containing IMBCR observations across transects, years, point,
#       time period, bird species code

#grid.loc:
#       dataframe containing grid ID information

#imbcr.points:
#       dataframe containing point ID information from IMBCR data set. These
#       do not necessarily match all grid ID information

#crosswalk.grid:
#       dataframe containing point ID information with grid ID information to
#       assign the correct grid ID based on IMBCR point ID

#crosswalk.loc.reduced.unique:
#       dataframe containing unique point ID information with grid ID information to
#       assign the correct grid ID based on IMBCR point ID. both crosswalks are needed

################################## Output ######################################

# birddata list saved to global environment. Contains Y matrix, n.grid, n.pnts,
#n.obs,n.spp,n.years,gridID, detection covariates (day of year, start time, 
#observer ID matrix,sampled.pnts)

################################################################################
bird.wrangle <- function(birddat,grid.loc,imbcr.points,crosswalk.grid,crosswalk.loc.reduced.unique){
  
  transects <- grid.loc$Grid_ID
  n.grid <- length(transects)
  gridID <- grid.loc$GridNumber
  
  #calculate number of unique points in data
  birdpoints <- unique(imbcr.points$PriLand_Pt_ID)
  birdpoints <- sort(birdpoints)
  n.pnts <-length(birdpoints)
  
  #get unique years of sampling
  years.sampled <- unique(birddat$cyear)
  years.sampled <- sort(years.sampled)
  min.year <- min(years.sampled)
  max.year <- max(years.sampled)
  #NOTE: uncomment this section to only analyze bird data up to 2022 (due to spatial covariates only until 2022)
  #if(max.year>2022){max.year=2022}
  
  #need to account for skipped sample years and allow for posterior prediction of
  #any years between min and max sampled years
  years <- seq(min.year,max.year,1)
  n.years <- length(years)
  
  #create species list from observed data
  species <- birddat %>%
    group_by(birdcode) %>%
    arrange(birdcode) %>%
    mutate(count = n()) %>%
    select(birdcode, count) %>%
    distinct()
  
  n.spp <- dim(species)[1]
  
  #empty presence/absence matrix to fill in
  #for spOccupancy just looking at observations at the grid-level with points as replicates
  max.pnts <- 16
  pnt.names <- seq(1,max.pnts,1)
  pnt.obs <- array(data = NA, dim = c(n.spp,n.grid,n.years,max.pnts), dimnames = list(species$birdcode,transects,years,pnt.names))
  
  #create point data (only relevant fields)
  birddat <- birddat %>%
    select(transectnum,point,timeperiod,obs,cyear,cmonth,cday,birdcode,pointvisitstarttime,mgmtunit,mgmtdistrict,stratum)
  
  #create unique pntID
  birddat$pntID = NA
  
  for(i in 1:dim(birddat)[1]){
    if(birddat$point[i]<10){
      birddat$pntID[i] = paste(birddat$transectnum[i],"-0",as.character(birddat$point[i]),sep="")}
    else{
      birddat$pntID[i] = paste(birddat$transectnum[i],"-",as.character(birddat$point[i]),sep="")}
  }
  
  #####################
  # populate matrices #
  #####################
  
  #find unique point count stations by birdcode from observed data for each grid
  birdpnt <- birddat %>%
    group_by(birdcode,transectnum,point,cyear,cmonth,cday,obs,pointvisitstarttime,pntID) %>%
    mutate(count = n()) %>%
    select(birdcode, transectnum,point,cyear,cmonth,cday,obs,pointvisitstarttime,pntID) %>%
    distinct()
  
  records = dim(birdpnt)[1]
  
  birdpnt$PriLand_Pt_ID <- NA
  birdpnt$Grid_ID <- NA
  
  #__need to crosswalk to have the correct point IDs to match with spatial info__
  for (i in 1:dim(birdpnt)[1]){
    for (j in 1:dim(crosswalk.loc.reduced.unique)[1]){
      if(birdpnt$pntID[i]==crosswalk.loc.reduced.unique$IMBCR_Pt_ID[j]){
        birdpnt$PriLand_Pt_ID[i]=crosswalk.loc.reduced.unique$PriLand_Pt_ID[j]
        birdpnt$Grid_ID[i]=crosswalk.loc.reduced.unique$Grid_ID[j]
      }
    }
  }

  #catch points with no spatial information
  for(i in 1:records){
    tryCatch(
      if(is.na(pnt.obs[birdpnt$birdcode[i],birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i]),as.character(birdpnt$point[i])])==TRUE){
        pnt.obs[birdpnt$birdcode[i],birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i]),as.character(birdpnt$point[i])] <- 1
      }
      ,
    error = function(e)
      print(birdpnt$Grid_ID[i])
    )
  }
  
  pnt.obs[is.na(pnt.obs)] <- 0
  Y <- pnt.obs
  
  #######################
  # day of year matrix #
  #######################
  #get day of year (populate matrix below)
  DOY <- array(data = NA, dim = c(n.grid,n.years), dimnames = list(transects,years))
  
  birdpnt$DOY = NA
  birdpnt$datestring = NA
  #create date string
  for(i in 1:records){
    if(birdpnt$cday[i]<10){
      daystring = paste("0",as.character(birdpnt$cday[i]),sep="")}
    if(birdpnt$cday[i]>9){
      daystring = as.character(birdpnt$cday[i])}
    
    if(birdpnt$cmonth[i]<10){
      monthstring = paste("-0",as.character(birdpnt$cmonth[i]),"-",sep="")}
    if(birdpnt$cmonth[i]>9){
      monthstring = paste("-",as.character(birdpnt$cmonth[i]),"-",sep="")}
    
    birdpnt$datestring[i] = paste(daystring,monthstring,as.character(birdpnt$cyear[i]),sep="")
    DOYtemp = as.POSIXlt(birdpnt$datestring[i],format="%d-%m-%Y")
    birdpnt$DOY[i] = DOYtemp$yday
  }
  
  for(i in 1:records){
    tryCatch(
      if(is.na(DOY[birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i])])==TRUE)
      {DOY[birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i])] <- birdpnt$DOY[i]}
      , error = function(e)
        print(birdpnt$Grid_ID[i]))
  }
  
  #need this to apply in predictive models for grids not sampled and adjust y matrix
  sampled.grids <- DOY
  sampled.grids[sampled.grids>0] <- 1
  sampled.grids[is.na(sampled.grids)] <- 0
  
  #standardize all numerical (not percent) covariates
  DOY.std = scale(DOY)
  
  #need to deal with 0's in covariate data
  DOY.std[is.na(DOY.std)] <- 0
  
  #####################
  # start time matrix #
  #####################
  #get time of day that count started (populate matrix below)
  tday <- array(data = NA, dim = c(n.grid,n.years), dimnames = list(transects,years)) 
  
  for(i in 1:records){
    tryCatch(
      if(is.na(tday[birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i])])==TRUE)
      {tday[birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i])] <- birdpnt$pointvisitstarttime[i]}
      , error = function(e)
        print(birdpnt$Grid_ID[i]))
  }
  
  #standardize all numerical (not percent) covariates
  tday.std = scale(tday)
  
  #need to deal with 0's in covariate data
  tday.std[is.na(tday.std)] <- 0
  
  ######################
  # observer ID matrix #
  ######################
  
  #get unique observers (populate matrix below)
  observers <- array(data = NA, dim = c(n.grid,n.years), dimnames = list(transects,years))
  
  for(i in 1:records){
    tryCatch(
      if(is.na(observers[birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i])])==TRUE)
      {observers[birdpnt$Grid_ID[i],as.character(birdpnt$cyear[i])] <- birdpnt$obs[i]}
      , error = function(e)
        print(birdpnt$Grid_ID[i]))
  }
  
  #get unique observers
  obsID = unique(birdpnt$obs)
  
  #assign numbers to obsID
  obsIDnum = seq(1,length(obsID))
  
  obsinfo = data.frame(obsIDnum,obsID)
  
  observers2 <- array(data = NA, dim = c(n.grid,n.years), dimnames = list(transects,years))
  
  #assign ID number to observer matrix
  for (i in 1:n.grid){
    for (j in 1:n.years){
      for (k in 1:length(obsID)){
        if (is.na(observers[i,j])==FALSE){
          if (observers[i,j]==obsinfo$obsID[k]){
            observers2[i,j] = obsinfo$obsIDnum[k]
          }
        }
      }
    }
  }
  
  observers.new <- observers2
  
  #JAGS does not accept 0 in covariates, so just use observer 1 for times not sampled but adjust
  #for not sampled using the sampled.grids piece
  observers.new[is.na(observers.new)] <- 1
  
  n.obs <- length(obsID)
  
  #####################
  # modified y matrix #
  #####################
  #adjust Y matrix with NAs for years that grids were not sampled
  
  for(i in 1:n.grid){
    for(j in 1:n.years){
      if(sampled.grids[i,j]==0){
        Y[,i,j,]=NA
      }
    }
  }
  
  birddata <- list("Y"= Y, "n.grids"=n.grid,"n.obs"= n.obs, "n.spp" = n.spp, 
                   "n.years"= n.years, "gridID"=gridID,'DOY'= DOY.std,'tday'=tday.std, 
                   'obs'= observers.new, 'sampled.grids' = sampled.grids,'years'= years,
                   'DOY.notstd'= DOY, 'tday.notstd'= tday)
  list2env(birddata ,.GlobalEnv)
}
