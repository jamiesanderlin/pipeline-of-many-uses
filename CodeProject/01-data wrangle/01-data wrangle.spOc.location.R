# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 1/16/2025

# Code purpose: wrangle location data 

#################################### Intro #####################################

# Name: location.wrangle
# Description: function to wrangle location data for spOccupancy model inputs

################################# Arguments ####################################
# landname:
#       list of priority landscape names

# regionname:
#       list of priority landscape region names

################################## Output ######################################

#gridloc:
#       dataframe containing grid ID information

#pointloc:
#       dataframe containing point ID information

#crosswalk.grid:
#       dataframe containing point ID information with grid ID information to
#       assign the correct grid ID based on IMBCR point ID

################################################################################

location.wrangle <- function(landname,regionname){
  
  #import spatial location information to use in each wrangling step below
  spatialnameGrids <- lapply(landname, function(landname) paste(landname,"_IMBCR_Grids.csv",sep=""))
  spatialnamePoints <- lapply(landname, function(landname) paste(landname,"_IMBCR_Pts.csv",sep=""))
  spatialnameCrosswalk <- lapply(landname, function(landname) paste(landname,"_IMBCR_Master_Grids_Pts_Years.csv",sep=""))
  
  #merge grid and point locations into one dataframe for all priority landscapes included in analysis
  grid.loc.temp <- lapply(spatialnameGrids,
                          function(spatialnameGrids) read.csv(here::here("DataInput","locations",spatialnameGrids),header=TRUE))
  point.loc.temp <- lapply(spatialnamePoints,
                           function(spatialnamePoints) read.csv(here::here("DataInput","locations",spatialnamePoints),header=TRUE))
  crosswalk.loc.temp <- lapply(spatialnameCrosswalk,
                               function(spatialnameCrosswalk) read.csv(here::here("DataInput","locations","crosswalk.tables",spatialnameCrosswalk),header=TRUE))
  
  grid.loc <- rbind(grid.loc.temp[[1]],grid.loc.temp[[2]],grid.loc.temp[[3]])
  point.loc <- rbind(point.loc.temp[[1]],point.loc.temp[[2]],point.loc.temp[[3]])
  crosswalk.loc <- rbind(crosswalk.loc.temp[[1]],crosswalk.loc.temp[[2]],crosswalk.loc.temp[[3]])
  
  #note: the Grid IDs within the point.loc dataframe do not necessarily correspond
  #to the Grid IDs in grid.loc so the crosswalk.loc dataframe is needed
  
  #but first extract transect names in point file to merge the two files
  pnt.split <- strsplit(point.loc$PriLand_Pt_ID,"-")
  transect.name <- lapply(pnt.split,function(x) paste(x[1],x[2],x[3],sep="-"))
  point.loc$Grid_ID <- as.character(transect.name)

  #reduce crosswalk.loc dataframe to not have year information, then only unique values
  crosswalk.loc.reduced <- crosswalk.loc %>%
    select(PriLand_Pt_ID,Pt_E_NAD83,Pt_N_NAD83,UTM_Zone,Grid_ID,Grid_E_NAD83,Grid_N_NAD83,
           Stratum,TransectNum,Point,IMBCR_Pt_ID,BCR,MgmtEntity,MgmtRegion,MgmtUnit,MgmtDistrict,
           County,State,PriorityLandscape)
  
  crosswalk.loc.reduced.unique <- crosswalk.loc.reduced %>% distinct()
  
  #which records have multiple records
  test <- crosswalk.loc.reduced.unique %>%
    group_by(PriLand_Pt_ID) %>%
    summarise(count=n())
  
  #subset IDs with more than one record
  repeats <- subset(test,test$count>1)
  
  #create crosswalk table for checking different names of point ID in IMBCR bird data to assign correct Grid ID  and point ID in the bird wrangling step
  crosswalk.grid <- inner_join(repeats,crosswalk.loc.reduced.unique, by="PriLand_Pt_ID")
  
  #combine pnt IDS with grid IDs
  #first, fix Grid IDs with subset of points in the crosswalk.grid dataframe
  for (i in 1:dim(point.loc)[1]){
    for (j in 1:dim(crosswalk.grid)[1]){
      if(point.loc$PriLand_Pt_ID[i]==crosswalk.grid$PriLand_Pt_ID[j]){
        point.loc$Grid_ID[i]=crosswalk.grid$Grid_ID[j]
      }
    }
  }
  
  #double check that pnt IDs/gridIDs are correct
  for (i in 1:dim(point.loc)[1]){
    for (j in 1:dim(crosswalk.loc.reduced.unique)[1]){
      if(point.loc$PriLand_Pt_ID[i]==crosswalk.loc.reduced.unique$PriLand_Pt_ID[j]){
        point.loc$Grid_ID[i]=crosswalk.loc.reduced.unique$Grid_ID[j]
      }
    }
  }
  
  imbcr.points <- left_join(point.loc,grid.loc, by="Grid_ID")
  
  #grids and points are already numbered from 1 to max within these data frames
  #with OID_ for grids and points, 
  #but only relevant for within a priority landscape, so need to add a new column
  #with a unique identifier from 1 to max across all landscapes for grids and points
  GridNumber <- seq(1,dim(grid.loc)[1])
  PointNumber <- seq(1,dim(imbcr.points)[1])
  
  grid.loc$GridNumber <- GridNumber
  imbcr.points$PointNumber <- PointNumber

  #######################
  locdata <- list('grid.loc' = grid.loc,
                        'imbcr.points'= imbcr.points,
                        'crosswalk.grid' = crosswalk.grid,
                        'crosswalk.loc.reduced.unique'= crosswalk.loc.reduced.unique)
                      
  list2env(locdata ,.GlobalEnv)
}