# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 04/30/2025

# Code purpose: wrangle veg type data 

#################################### Intro #####################################

# Name: vegtype.wrangle
# Description:  function to wrangle vegetation data for JAGS model inputs 

#Background: covariates for veg type were lumped after group discussion

################################# Arguments ####################################
# gridvegtype:
#       dataframe containing cleaned and summarized spatial data

# crosswalkvegtype:
#       dataframe containing classification of each EVT category to the 6 veg type categories

# grid.loc:
#       dataframe containing grid ID information

# initial.run:
#       singular TRUE/FALSE value indicating if this is an initial veg type run that
#       requires input

################################## Output ######################################

# veg type data list saved to global environment. Contains 5 veg covariates 


################################################################################

vegtype.wrangle <- function(gridvegtype,crosswalkvegtype,grid.loc,initial.run){
  
  #create master crosswalk veg type table for use in wrangling if initial run is TRUE
  if(initial.run==TRUE){
    
    #subset data
    vegtypecodes <- crosswalkvegtype %>%
      select(gridcode,EVT_NAME,LFRDB,EVT_FUEL,EVT_FUEL_N,EVT_LF,EVT_PHYS,EVT_GP,EVT_GP_N,SAF_SRM,EVT_ORDER,EVT_CLASS,EVT_SBCLS)
    
    #get unique codes
    crosswalkvegtype.new <- unique(vegtypecodes)
    
    initial.run.new <- FALSE
    
    vegtypedata <- list('crosswalkvegtype' = crosswalkvegtype.new,
                        'initial.run'= initial.run.new)
    
  } else{
    
    #condense multiple priority landscapes into the same data frame
    #but priority landscapes have different number of columns
    #__create same number of veg types using gridcodes
    vegnames <- crosswalkvegtype$gridcode
    #__need to add X to match name in data files
    vegnames.mod <- paste("X",vegnames,sep="")
    
    ncols <- 15 + length(vegnames.mod)

    colnames <- c('Grid_ID','Grid_E_NAD83','Grid_N_NAD83','UTM_Zone',
                 'Grid_Lat_NAD83','Grid_Long_NAD83','BCR','MgmtEntity',
                 'MgmtRegion','MgmtUnit','MgmtDistrict','County','State',
                 'PriorityLandscape','inPL',vegnames.mod)
    
    allgrids <- c()
    
    for(k in 1:length(gridvegtype)){
      nrows <- dim(gridvegtype[[k]])[1]
    
      temp.df <- array(data = NA, dim = c(nrows,ncols), dimnames = list(gridvegtype[[k]]$Grid_ID,colnames))
    
      temp.df[,1:15] <- matrix(unlist(gridvegtype[[k]][1:15]),ncol=15)
    
      for(i in 1:(dim(gridvegtype[[k]])[2])){
        for(j in 16:ncols){
          if (colnames(gridvegtype[[k]][i])==colnames(temp.df)[j]){
            temp.df[,j]<- matrix(as.numeric(unlist(gridvegtype[[k]][i])),ncol=1)
          }
        }
      }
    
      allgrids <- rbind(allgrids,temp.df)
    }
    
    #merge cleaned data with grid locations by Grid ID to use the same grid number (GridNumber)
    #in bird data and all other covariates
    fulldat <- inner_join(data.frame(allgrids),grid.loc, by="Grid_ID")
    
    #select only relevant fields for vegtypes
    fulldat <- fulldat %>%
      select(Grid_ID,GridNumber,all_of(vegnames.mod))
    
    #make sure it is ordered by grid ID
    fulldat <- fulldat %>% arrange(GridNumber)
    
    fulldat$sprucefir <- NA
    fulldat$mixedconifer <- NA
    fulldat$ponderosapine <- NA
    fulldat$pinyonjuniper <- NA
    fulldat$madreanoak <- NA
    
    fulldat[is.na(fulldat)] <- 0
    
    #lump categories together now based on group discussion
    for(i in 1:dim(fulldat[,3:114])[1]){
      fulldat$sprucefir[i] <- as.numeric(crosswalkvegtype$sprucefir) %*% as.numeric(t(fulldat[i,3:114]))
      fulldat$mixedconifer[i] <- as.numeric(crosswalkvegtype$mixedconifer) %*% as.numeric(t(fulldat[i,3:114]))
      fulldat$ponderosapine[i] <- as.numeric(crosswalkvegtype$ponderosapine) %*% as.numeric(t(fulldat[i,3:114]))
      fulldat$pinyonjuniper[i] <- as.numeric(crosswalkvegtype$pinyonjuniper) %*% as.numeric(t(fulldat[i,3:114]))
      fulldat$madreanoak[i] <- as.numeric(crosswalkvegtype$madreanoak) %*% as.numeric(t(fulldat[i,3:114]))
    }
    
    vegtypes <- fulldat %>%
      select(Grid_ID,GridNumber,sprucefir,mixedconifer,ponderosapine,pinyonjuniper,madreanoak)
    
    #_________________________________
    #standardize data
    sprucefir.std <- scale(vegtypes$sprucefir)
    mixedconifer.std <- scale(vegtypes$mixedconifer)
    ponderosapine.std <- scale(vegtypes$ponderosapine)
    pinyonjuniper.std <- scale(vegtypes$pinyonjuniper)
    madreanoak.std <- scale(vegtypes$madreanoak)
    
    initial.run.new <- FALSE

    vegtypedata <- list('crosswalkvegtype' = crosswalkvegtype,
                        'initial.run'= initial.run.new,
                        'sprucefir'= sprucefir.std,
                        'mixedconifer'= mixedconifer.std,
                        'ponderosapine'= ponderosapine.std,
                        'pinyonjuniper'= pinyonjuniper.std,
                        'madreanoak'= madreanoak.std,
                        'sprucefir.notstd'= vegtypes$sprucefir,
                        'mixedconifer.notstd'= vegtypes$mixedconifer,
                        'ponderosapine.notstd'= vegtypes$ponderosapine,
                        'pinyonjuniper.notstd'= vegtypes$pinyonjuniper,
                        'madreanoak.notstd'= vegtypes$madreanoak)
    
  }
  
  list2env(vegtypedata ,.GlobalEnv)
}