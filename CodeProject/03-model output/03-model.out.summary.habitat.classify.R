# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 09/30/2025

# Code purpose: habitat classification for each grid

#################################### Intro #####################################

# Name: habitat.classify
# Description:  function to plot covariates

################################# Arguments ####################################
# input1:
#       description

# input2:
#       description


################################## Output ######################################

# outputs classification to use in data viz

#output 1:
#       description

#output 2:
#       description
################################################################################

habitat.classify <- function(wrangled.data.notstd){
 
  #extract wrangled data of occupancy covariates for classification
  sprucefir <-  wrangled.data.notstd$occ.covs["sprucefir.notstd"]
  mixedconifer <-  wrangled.data.notstd$occ.covs["mixedconifer.notstd"]
  ponderosapine <-  wrangled.data.notstd$occ.covs["ponderosapine.notstd"]
  pinyonjuniper <-  wrangled.data.notstd$occ.covs["pinyonjuniper.notstd"]
  madreanoak <-  wrangled.data.notstd$occ.covs["madreanoak.notstd"]
  
  veg <- data.frame(sprucefir,mixedconifer,ponderosapine,pinyonjuniper,madreanoak)
  
  veg$total <- rowSums(veg)
  veg$prop.sf <- veg$sprucefir.notstd/veg$total
  veg$prop.mc <- veg$mixedconifer.notstd/veg$total
  veg$prop.pp <- veg$ponderosapine.notstd/veg$total
  veg$prop.pj <- veg$pinyonjuniper.notstd/veg$total
  veg$prop.mo <- veg$madreanoak.notstd/veg$total
  
  veg[is.na(veg)] <- 0
  veg$dom.veg <- NA
  veg$ntypes <- NA
  
  #determine dominant veg type (maximum proportion)
  for(i in 1:dim(veg)[1]){
    vegtypes <- c(veg$prop.sf[i],veg$prop.mc[i],veg$prop.pp[i],veg$prop.pj[i],veg$prop.mo[i])
    vegnames <- c("spruce fir","mixed conifer","ponderosa pine","pinyon juniper","madrean oak")
    
    veg$ntypes[i] <- length(vegtypes[vegtypes>0])
    
    dveg <- max(vegtypes)
    for(j in 1:5){
      if(dveg==vegtypes[j])
        veg$dom.veg[i] <- vegnames[j]
    }
  }
  
  veg$dom.veg[veg$total==0] <- NA
  
  veg.subset <- veg %>%
    select(dom.veg,ntypes)
  
  vegtypedata <- list('veg.types' = veg.subset)
  
  list2env(vegtypedata ,.GlobalEnv)
}