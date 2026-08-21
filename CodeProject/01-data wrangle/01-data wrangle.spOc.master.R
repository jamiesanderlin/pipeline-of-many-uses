#authors: Jamie Sanderlin, Jessie Golding, Ana Miller-ter Kuile
#date: 04/21/2025

#purpose: this script wrangles IMBCR bird and spatial covariate data for spOccupancy multi-species occupancy models
#         at the grid scale

#note: IMBCR data cleaning is external to these scripts.
#note: spatial covariate correlation analysis and extraction is external to these scripts.

###################
# load functions  #
###################
source(here::here("CodeProject","01-data wrangle","01-data wrangle.load.packages.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.location.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.bird.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.anthro.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.climate.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.management.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.fire.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.veg.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.vegtype.R"))

##################################
# define landscape for wrangling #
##################################

landscape <- c('KootenaiComplex','NezPerceClearwaterLowerSalmon','ColoradoFrontRange','4FRI','EnchantedCircle',
             'Prescott','PineValley','SierraAndElkoFronts','SWIdaho','Wasatch')

regions <- c('R1','R1','R2','R3','R3','R3','R4','R4','R4','R4')

#Priority landscapes from Region 3
landname <- landscape[4:6]
regionname <- regions[4:6]

location.wrangle(landname,regionname)

######################
# bird data wrangle  #
######################
#output for JAGS data format: Y matrix, n.grid, n.pnts,n.obs,n.spp,n.years,gridID
#detection covariates: day of year matrix, start time matrix, observer ID matrix,sampled.pnts

#import bird data
birdname <- paste(regionname,"_",landname,"_bird_fulldata.csv",sep="")

#merge bird data from landscapes into one dataframe for all priority landscapes included in analysis
birddat.temp <- lapply(birdname, function(birdname)
  read.csv(here::here("DataInput","bird",birdname),header=TRUE))

birddat <- rbind(birddat.temp[[1]],birddat.temp[[2]],birddat.temp[[3]])

bird.wrangle(birddat,grid.loc,imbcr.points,crosswalk.grid,crosswalk.loc.reduced.unique)

##########################
# covariate data wrangle #
##########################
#covariates are here for the grid scale 
grid.cov <- read.csv(here::here("DataInput","cov.clean","Grid_level_covariates.csv"),header=TRUE)
grid.cov2 <- read.csv(here::here("DataInput","cov.clean","Grid_level_covariates_additional.csv"),header=TRUE)

#__________________________________
# anthropogenic variables (grid scale)
#__________________________________
#output 2 standardized anthro variables, grid by year (noise exceedance, artificial light at night)
#output 1 standardized anthro variable by grid (road distance)

anthro.wrangle(grid.cov2,grid.loc,years)

#__________________________________
# climate variables (grid scale)
#__________________________________
#output 8 standardized climate variables, grid by year
#output standardized elevation and latitude by grid

climate.wrangle(grid.cov,grid.loc,years)

#__________________________________
# FACTS variables (grid scale)
#__________________________________
#output 2 standardized management variables, grid only (grid by year was previous version)
#output 4 indicator variables by grid (in priority landscape, treatment, 
#       treatment history, after treatment)

#import recent data with merged lper/cper
spatialnamemngmt <- paste(landname,"_IMBCR_FACTSdata_1kmRadiusGridScale.csv",sep="")

#merge management data from landscapes into one dataframe for all priority landscapes included in analysis
mngmt.temp <- lapply(spatialnamemngmt, function(spatialnamemngmt)
  read.csv(here::here("DataInput","FACTS",spatialnamemngmt),header=TRUE))

mngmt.new <- rbind(mngmt.temp[[1]],mngmt.temp[[2]],mngmt.temp[[3]])

management.wrangle(mngmt.new,grid.loc,years)

#__________________________________
# fire variables (grid scale)
#__________________________________
#output 4 standardized fire variables, grid by year
#output 3 indicator variables with wildfire during study, wildfire before study, and years after wildfire
#output updated treatment indicators with prescribed fire

fire.wrangle(grid.cov,grid.loc,years,trt,trthist,aftertrt)

#__________________________________
# veg variables (grid scale)
#__________________________________
#output 4 veg variables (canopy cover, vegetation departure, canopy bulk density, forest edge density)

veg.wrangle(grid.cov2,grid.loc,years)

#__________________________________
# veg type variables (grid scale)
#__________________________________

landtempcross <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_vegtype.crosswalk.csv",sep="")

#import veg type tables
spatialnamevegtype <- paste("data_LF2022_EVT_230_",landname,"_PW_Intersect_1kmCircle_multipart_polys.csv",sep="")

#merge veg type data from landscapes into one dataframe for all priority landscapes included in analysis
gridvegtype <- lapply(spatialnamevegtype, function(spatialnamevegtype)
  read.csv(here::here("DataInput","vegtype",spatialnamevegtype),header=TRUE))

#check to see if this file exists, if not, then it is the first time it is run
#and need to produce lumping categories manually
#after produced, can proceed with wrangled data

if(file.exists(here::here("DataInput","vegtype",landtempcross))==FALSE){
  initial.run <- TRUE

  #import veg type code crosswalk tables
  spatialnamevegtypec <- paste("crosswalk_",landname,"_data_LF2022_EVT_230_1kmCircle_polys.csv",sep="")

  #merge veg type crosswalk data from landscapes into one dataframe for all priority landscapes included in analysis
  crosswalk.vegtype.temp <- lapply(spatialnamevegtypec, function(spatialnamevegtypec)
    read.csv(here::here("DataInput","vegtype",spatialnamevegtypec),header=TRUE))

  crosswalkvegtype <- rbind(crosswalk.vegtype.temp[[1]],crosswalk.vegtype.temp[[2]],crosswalk.vegtype.temp[[3]])

  vegtype.wrangle(gridvegtype,crosswalkvegtype,grid.loc,initial.run)

  #__output crosswalk codes to decide on lumping categories
  write.csv(crosswalkvegtype,here::here("DataInput","vegtype",landtempcross))

  #__input new crosswalk code key after decisions
  crosswalkvegtype.new <- read.csv(here::here("DataInput","vegtype",landtempcross))
  }

if(file.exists(here::here("DataInput","vegtype",landtempcross))==TRUE){
  #run again using updated codes
  crosswalkvegtype.new <- read.csv(here::here("DataInput","vegtype",landtempcross))
  vegtype.wrangle(gridvegtype,crosswalkvegtype.new,grid.loc,initial.run=FALSE)
  }

#__________________________________
# additional items needed for spOccupancy model
#__________________________________
#change years to matrix (all sites same for each year)
year.matrix <- do.call(rbind, replicate(n.grids,years,simplify = FALSE))

#add site effect
site <- grid.loc$GridNumber

######################################
# package data for spOccupancy model #
######################################

#grid occupancy covariates (32): 
#   anthro (3) -> dimensions grid by year (noise exceedance, artificial light at night)
#                 dimension grid (road distance)
#   climate (10) -> dimensions grid by year (MAT, isothermality, temp seasonality, MAP,
#                     PPT seasonality, T avg wettest quarter,T avg driest quarter, 
#                     PPT warmest quarter)
#                   dimension grid (elevation, latitude)
#   management (6) -> dimensions grid by year (after treatment)
#                     dimension grid (in priority landscape, treatment, treatment history,average Lper/Cper,average Sper)
#   fire (7) -> dimensions grid by year (resid yswf and wildfire severity, after wildfire)
#               dimensions grid (wildfire, wildfire history, average wildfire severity, 
#                           average Rx fire severity, average Rx size)
#   veg (4) -> dimensions grid by year (canopy cover, vegetation departure, canopy bulk density, forest edge density)
#   veg type (5) -> dimensions grid (sprucefir, mixedconifer, ponderosapine, pinyonjuniper, madreanoak)
#   other (2) -> dimensions grid by year (year matrix)
#                dimension grid (site) is random effect

occ.covs <- list(noise = noise,
                 light = light,
                 road = road,
                 MAT = MAT,
                 iso = iso,
                 Tseason = Tseason,
                 MAP = MAP,
                 PPTSeason = PPTSeason,
                 TaveWeQ = TaveWeQ,
                 TaveDQ = TaveDQ,
                 PPTWaQ = PPTWaQ,
                 elev = elevation,
                 lat = latitude,
                 avgFACTSladdercanopy = avgFACTSladdercanopy,
                 avgFACTSsurface = avgFACTSsurface,
                 cancov = cancov,
                 vegdep = vegdep,
                 canbulkden = canbulkden,
                 foredgeden = foredgeden,
                 inPL = inPL,
                 trt = trt,
                 trthist = trthist,
                 aftertrt = aftertrt,
                 avgwildfiresev = avgwildfiresev,
                 ResidYswfSev = ResidYswfSev,
                 avgrxsev = avgrxsev,
                 avgrxsize = avgrxsize,
                 afterwf = afterwf,
                 wildfire = wildfire,
                 wfhist = wfhist,
                 sprucefir = sprucefir, 
                 mixedconifer = mixedconifer, 
                 ponderosapine = ponderosapine, 
                 pinyonjuniper = pinyonjuniper, 
                 madreanoak = madreanoak,
                 year = year.matrix,
                 site = site)                          

#detection covariates (3): DOY, tday, obs (random effect)

det.covs <- list(DOY = DOY,
                 tday = tday,
                 obs = obs)

plandscape.data <- list(y = Y,
                        occ.covs = occ.covs,
                        det.covs = det.covs)

#save data object for models
#account for multiple landscapes within one region
#NOTE: this needs to change if using multiple landscapes over multiple regions
#NOTE: also change regionname below as well

landtemp <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],sep="")
outputname <- paste(regionname[[1]],"_",landtemp,"_modeldata.rds",sep="")
saveRDS(plandscape.data, file=here::here("DataOutput",outputname))

#############################################
# output not standardized data for data viz #
#############################################

occ.covs.notstd <- list(noise.notstd = noise.notstd,
                 light.notstd = light.notstd,
                 road.notstd = road.notstd,
                 MAT.notstd = MAT.notstd,
                 iso.notstd = iso.notstd,
                 Tseason.notstd = Tseason.notstd,
                 MAP.notstd = MAP.notstd,
                 PPTSeason.notstd = PPTSeason.notstd,
                 TaveWeQ.notstd = TaveWeQ.notstd,
                 TaveDQ.notstd = TaveDQ.notstd,
                 PPTWaQ.notstd = PPTWaQ.notstd,
                 elev.notstd = elevation.notstd,
                 lat.notstd = latitude.notstd,
                 avgFACTSladdercanopy.notstd = avgFACTSladdercanopy.notstd,
                 avgFACTSsurface.notstd = avgFACTSsurface.notstd,
                 cancov.notstd = cancov.notstd,
                 vegdep.notstd = vegdep.notstd,
                 canbulkden.notstd = canbulkden.notstd,
                 foredgeden.notstd = foredgeden.notstd,
                 inPL = inPL,
                 trt = trt,
                 trt.m = trt.m,
                 trt.pf = trt.pf,
                 trthist = trthist,
                 trthist.m = trthist.m,
                 trthist.pf = trthist.pf,
                 aftertrt = aftertrt,
                 aftertrt.m = aftertrt.m,
                 aftertrt.pf = aftertrt.pf,
                 avgwildfiresev.notstd = avgwildfiresev.notstd,
                 ResidYswfSev = ResidYswfSev,
                 avgrxsev.notstd = avgrxsev.notstd,
                 avgrxsize.notstd = avgrxsize.notstd,
                 afterwf = afterwf,
                 wildfire = wildfire,
                 wfhist = wfhist,
                 sprucefir.notstd = sprucefir.notstd, 
                 mixedconifer.notstd = mixedconifer.notstd, 
                 ponderosapine.notstd = ponderosapine.notstd, 
                 pinyonjuniper.notstd = pinyonjuniper.notstd, 
                 madreanoak.notstd = madreanoak.notstd,
                 year = year.matrix,
                 site = site)                          

#detection covariates (3): DOY, tday, obs (random effect)

det.covs.notstd <- list(DOY.notstd = DOY.notstd,
                 tday.notstd = tday.notstd,
                 obs = obs)

plandscape.data.notstd <- list(y = Y,
                        occ.covs.notstd = occ.covs.notstd,
                        det.covs.notstd = det.covs.notstd)

#account for multiple landscapes within one region
#NOTE: this needs to change if using multiple landscapes over multiple regions
#NOTE: also change regionname below as well

landtemp <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],sep="")
outputname2 <- paste(regionname[[1]],"_",landtemp,"_modeldata.notstd.rds",sep="")
saveRDS(plandscape.data.notstd, file=here::here("DataOutput",outputname2))

#clean up unnecessary items
rm(package.check,birddat,deadanddown,DOY,elevation,FACTSladdercanopy,
   FACTSsurface,grid.cov,grid.loc,imbcrvegdat,iso,MAP,MAT,mngmt.new,obs,
   pnt.cov,point.loc,PPTWaQ,rxsev,rxsize,sampled.pnts,shrubcover,
   TaveDQ,TaveWeQ,tday,Tseason,wildfiresev,gridID,landname,n.grids,n.obs,
   n.points,n.spp,n.years,regionname,regions,ResidYswfSev,spatialnameGrids,
   spatialnamemngmt,spatialnamePoints,Y,years,PPTSeason,birdname,covs1,covs2,covs3,
   landscape,outputname)


