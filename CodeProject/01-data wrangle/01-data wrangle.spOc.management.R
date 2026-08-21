# Data wrangle
# RMRS 
# Author: Jamie Sanderlin, Ana Miller-ter Kuile
# Date: 04/21/2025
# Update: 09/29/2025

# Code purpose: wrangle management data 

#################################### Intro #####################################

# Name: management.wrangle
# Description:  function to wrangle management data for JAGS model inputs, including
#              2 covariates at grids (1000 scale) 

#Background: 2 covariates were selected from group discussion. They are the
#            combined Ladder-fuels and canopy layers (Lper + Cper) and the surface
#            fuels (Sper). 4 more indicator variables are needed (one for in priority
#            landscape, one for treatment during the study, one for treatment history before the study,
#            one for after treatment)

################################# Arguments ####################################
# cleaneddat:
#       dataframe containing cleaned and summarized spatial data

# grid.loc:
#       dataframe containing grid ID information

# years:
#       list with dimension n.years containing years of study


################################## Output ######################################

# mgmtdata list saved to global environment. Contains 4 management covariates 
# only outputs years of bird observation data for now

################################################################################

management.wrangle <- function(newdat,grid.loc,years){
  
  #format new data with combined canopy and ladder-fuels layer
  newdat2 <- newdat %>%
    pivot_longer(Sper0009:LCpc1322,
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
                  Sper, Lper, Cper, LCpc)
  
  #merge cleaned data with grid locations by Grid ID to use the same grid number (grid number)
  #in bird data and all other covariates
  fulldat <- inner_join(newdat2,grid.loc, by="Grid_ID")

  #select only relevant fields)
  fulldat <- fulldat %>%
    select(Grid_ID,GridNumber,YR,Sper,LCpc)
  
  #filter by only years in bird data
  fulldat.filtered <- fulldat %>% filter(YR %in% years)
  
  #make sure it is ordered by grid ID
  fulldat.filtered <- fulldat.filtered %>% arrange(GridNumber)
  
  #need to reformat
  sper <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  LCpc <- array(data = NA, dim = c(dim(grid.loc)[1],length(years)), dimnames = list(grid.loc$GridNumber,years))
  
  records <- dim(fulldat.filtered)[1]
  
  for(i in 1:records){
    sper[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$Sper[i]
    LCpc[fulldat.filtered$GridNumber[i],as.character(fulldat.filtered$YR[i])] <- fulldat.filtered$LCpc[i]
  }
  
  #NOTE: for now copy year 2022 to 2023 (since missing last year of management data: it is cumulative)
  sper[,'2023'] <- sper[,'2022']
  LCpc[,'2023'] <- LCpc[,'2022']
  
  #_________________________________________________________________
  #covariates for indicator in priority landscape and treatment do
  #not change by year (vector size: site)
  #_________________________________________________________________
  inPL <- grid.loc$inPL
  
  #any point with treatment at any point over the sampling period gets a '1'
  #(regardless of veg layer)

  #__for after trt indicator__
  #note that after treatment is only relevant for 10 years
  all.trt <- sper + LCpc
  all.trt[all.trt>0] <- 1
  
  #__for trt history indicator__
  min.year <- min(years)
  tally=0
  for (i in 1:length(years)){
    if(years[i]<min.year+1){tally=1+tally}
  
    if(tally==1){
      sper.rowsums.hist <- sper[,1]
      LCpc.rowsums.hist <- LCpc[,1]
      }
    else{
      sper.rowsums.hist <- rowSums(sper[,1:tally],na.rm=TRUE)
      LCpc.rowsums.hist <- rowSums(LCpc[,1:tally],na.rm=TRUE)
    }
  }
  trt.sums.hist <- sper.rowsums.hist + LCpc.rowsums.hist
  trt.sums.hist[trt.sums.hist>0] <- 1
  
  #__for trt indicator (during study at any point)__
  sper.rowsums <- rowSums(sper,na.rm=TRUE)
  LCpc.rowsums <- rowSums(LCpc,na.rm=TRUE)
  trt.sums <- sper.rowsums + LCpc.rowsums
  trt.sums[trt.sums>0] <- 1

  #standardize data
  #insert NA with all of zeros so not scaled with 0's
  sper[sper==0]<- NA
  LCpc[LCpc==0]<- NA
  
  #instead of grid by year for sper and LCPc, just want average values
  sper.rowavg <- rowMeans(sper,na.rm=TRUE)
  LCpc.rowavg <- rowMeans(LCpc,na.rm=TRUE)
  sper.avg.std <- scale(sper.rowavg)
  LCpc.avg.std <- scale(LCpc.rowavg)
  sper.avg.std[is.nan(sper.avg.std)] <- 0
  LCpc.avg.std[is.nan(LCpc.avg.std)] <- 0

  mngmtdata <- list('avgFACTSsurface' = sper.avg.std,
                    'avgFACTSladdercanopy' = LCpc.avg.std,
                    'inPL' = inPL,
                    'trt' = trt.sums,
                    'trthist' = trt.sums.hist,
                    'aftertrt' = all.trt,
                    'avgFACTSsurface.notstd' = sper.rowavg,
                    'avgFACTSladdercanopy.notstd' = LCpc.rowavg,
                    'trt.m' = trt.sums,
                    'trthist.m' = trt.sums.hist,
                    'aftertrt.m' = all.trt)
  
  list2env(mngmtdata ,.GlobalEnv)
}