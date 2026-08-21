# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 04/21/2025
# update: 09/29/2025

# Code purpose: wrangle fire data 

#################################### Intro #####################################

# Name: fire.wrangle
# Description:  function to wrangle fire data for JAGS model inputs, including
#              4 standardized covariates at grids (1000 scale) and and updated
#              treatment indicator variable that includes both prescribed fire
#              and mechanical treatments

#Background: 4 covariates were selected from group discussion. They are wildfire
#            severity, residuals of years since wildfire fire and wildfire severity,
#            Rx fire severity, and Rx fire size

################################# Arguments ####################################
# cleaneddat:
#       dataframe containing cleaned and summarized spatial data

# grid.loc:
#       dataframe containing grid ID information

# years:
#       list with dimension n.years containing years of study

#trt:
#       list with dimension number of grids containing binary indicators of treatment during study

#trthist:
#       list with dimension number of grids containing binary indicators of treatment before study

#aftertrt:
#       matrix dimensions number of grids by number of study years with binary indicators for after treatment

################################## Output ######################################

# firedata list saved to global environment. Contains 13 fire covariates 
# only outputs years of bird observation data for now

################################################################################

fire.wrangle <- function(cleaneddat,grid.loc,years,trt,trthist,aftertrt){
  #merge cleaned data with grid locations by Grid ID to use the same grid number (OID_)
  #in bird data and all other covariates
  fulldat <- inner_join(cleaneddat,grid.loc, by="Grid_ID")
  
  #select only relevant fields)
  fulldat <- fulldat %>%
    select(Grid_ID,GridNumber,YR,sev_wild_1000, size_wild_1000,ysf_wild_1000, sev_rx_1000, size_rx_1000)

  #filter by only years in bird data
  fulldat.filtered <- fulldat %>% filter(YR %in% years)

  #make sure it is ordered by grid ID
  fulldat.filtered <- fulldat.filtered %>% arrange(GridNumber)
  
  #_________________________________________________________________
  #4 fire covariates (matrix size: site x years)
  #_________________________________________________________________
  #need to reformat
  wildfiresev <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  wildfiresize <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  ysfwild <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  rxsev <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  rxsize <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  
  records <- dim(fulldat.filtered)[1]
  
  for(i in 1:records){
    wildfiresev[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$sev_wild_1000[i]
    wildfiresize[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$size_wild_1000[i]
    ysfwild[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$ysf_wild_1000[i]
    rxsev[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$sev_rx_1000[i]
    rxsize[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$size_rx_1000[i]
  }
  
  #Missing information
  #retain originals for residual calculation with ysfwild
  wildfiresev.original <- wildfiresev
  
  #Use information from 2010 for 2009 and year 2021 for 2022 and 2023
  #wildfiresev,wildfiresize,rxsev,rxsize
  wildfiresev[,'2023'] <- wildfiresev[,'2021']
  wildfiresev[,'2022'] <- wildfiresev[,'2021']
  wildfiresev[,'2009'] <- wildfiresev[,'2010']
  
  wildfiresize[,'2023'] <- wildfiresize[,'2021']
  wildfiresize[,'2022'] <- wildfiresize[,'2021']
  wildfiresize[,'2009'] <- wildfiresize[,'2010']
  
  rxsev[,'2023'] <- rxsev[,'2021']
  rxsev[,'2022'] <- rxsev[,'2021']
  rxsev[,'2009'] <- rxsev[,'2010']
  
  rxsize[,'2023'] <- rxsize[,'2021']
  rxsize[,'2022'] <- rxsize[,'2021']
  rxsize[,'2009'] <- rxsize[,'2010']
  
  #_________________________________________________________________
  #wildfire indicator during study (vector size: site)
  #_________________________________________________________________
  #use wildfire size
  wfsums <- rowSums(wildfiresize,na.rm=TRUE)
  wfsums[wfsums>0] <- 1
  
  #_________________________________________________________________
  #wildfire history indicator before study (vector size: site)
  #_________________________________________________________________
  #note first year of wildfire data is actually 2010
  #use wildfire size
  min.year <- min(years)
  tally=0
  for (i in 1:length(years)){
    if(years[i]<min.year+1){tally=1+tally}
  }
  
  if(tally==1 & min.year==2009){
    wf.hist <- wildfiresize[,2]
  } else{
    wf.hist <- rowSums(wildfiresize[,1:tally],na.rm=TRUE)}
  
  wf.hist[wf.hist>0] <- 1

  #_________________________________________________________________
  #after fire indicator during study (vector size: site x year)
  #_________________________________________________________________
  #use wildfire size
  afterwf <- wildfiresize
  afterwf[is.na(afterwf)] <- 0
  afterwf[afterwf>0] <- 1
  
  #_________________________________________________________________
  #covariates for indicator in treatment do not change by year (vector size: site)
  #_________________________________________________________________
  #just use prescribed fire matrix row sums to adjust trt covariate
  rxsevsums <- rowSums(rxsev,na.rm=TRUE)
  trt.sums <- rxsevsums + trt
  trt.sums[trt.sums>0] <- 1
  #keep track of trt from prescribed fire
  trt.sums.pf <- rxsevsums
  trt.sums.pf[trt.sums.pf>0] <- 1
  trt.sums.pf[is.na(trt.sums.pf)] <- 0
  
  #_________________________________________________________________
  #covariates for indicator in treatment history do not change by year (vector size: site)
  #_________________________________________________________________
  #use rxsize instead of severity because that accounts for low to no severity within perimeters
  #first year of fire data is actually 2010
  if(tally==1 & min.year==2009){
    rx.hist <- rxsize[,2]
    } else{
    rx.hist <- rowSums(rxsize[,1:tally],na.rm=TRUE)}

  #now add rx fire to treatment history
  trthist <- rx.hist +trthist
  trthist[trthist>0] <- 1
  
  #keep track of trt from prescribed fire
  trthist.pf <- rx.hist
  trthist.pf[trthist.pf>0] <- 1
  trthist.pf[is.na(trthist.pf)] <- 0

  #_________________________________________________________________
  #covariates for indicator in after treatment does vary by year (vector size: site by year)
  #_________________________________________________________________
  #note that after treatment is only relevant for 10 years
  #again, using rx size instead of severity to get indicator of treatment
  rxsize.mod <- rxsize
  rxsize.mod[is.na(rxsize.mod)] <- 0
  aftertrt <- aftertrt + rxsize.mod
  aftertrt[aftertrt>0] <- 1
  
  #keep track of trt from prescribed fire
  aftertrt.pf <- rxsize.mod
  aftertrt.pf[aftertrt.pf>0] <- 1

  #NEW: want average wildfire severity, average rxsize, average rxsev instead (just grid, not year)
  wildfiresev.avg <- rowMeans(wildfiresev,na.rm=TRUE)
  rxsev.avg <- rowMeans(rxsev,na.rm=TRUE)
  rxsize.avg <- rowMeans(rxsize,na.rm=TRUE)
  
  #_________________________________________________________________
  #standardize data
  #insert NA with all of zeros so not scaled with 0's
  wildfiresev.avg[wildfiresev.avg==0]<- NA
  wildfiresev.original[wildfiresev.original==0]<- NA
  ysfwild[ysfwild==0]<- NA
  rxsev.avg[rxsev.avg==0]<- NA
  rxsize.avg[rxsize.avg==0]<- NA
  
  wildfiresev.std <- scale(wildfiresev.avg)
  wildfiresev.original.std <- scale(wildfiresev.original)
  ysfwild.std <- scale(ysfwild)
  rxsev.std <- scale(rxsev.avg)
  rxsize.std <- scale(rxsize.avg)
  
  #check for NA and if there are some, insert with 0 (imputation with mean)
  wildfiresev.std[is.na(wildfiresev.std)] <- 0
  wildfiresev.original.std[is.na(wildfiresev.original.std)] <- 0
  ysfwild.std[is.na(ysfwild.std)] <- 0
  rxsev.std[is.na(rxsev.std)] <- 0
  rxsize.std[is.na(rxsize.std)] <- 0
  
  #residuals of years since wildfire fire ~ wildfire severity
  wildfire.data <- data.frame(ysfwild.std,wildfiresev.original.std)
  
  regmodel <- lm(ysfwild.std~wildfiresev.original.std,data=wildfire.data)
  
  resid.ysf.sev <- resid(regmodel)
  
  firedata <- list('avgwildfiresev' = wildfiresev.std,
                      'ResidYswfSev'= resid.ysf.sev,
                      'avgrxsev' = rxsev.std,
                      'avgrxsize' = rxsize.std,
                      'trt' = trt.sums,
                      'trthist' = trthist,
                      'aftertrt' = aftertrt,
                      'wildfire' = wfsums,
                      'wfhist' = wf.hist,
                      'afterwf' = afterwf,
                   'avgwildfiresev.notstd' = wildfiresev.avg,
                   'avgrxsev.notstd' = rxsev.avg,
                   'avgrxsize.notstd' = rxsize.avg,
                   'trt.pf' = trt.sums.pf,
                   'trthist.pf' = trthist.pf,
                   'aftertrt.pf' = aftertrt.pf)
  
  list2env(firedata ,.GlobalEnv)
}