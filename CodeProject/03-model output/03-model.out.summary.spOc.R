#author: Jamie Sanderlin
#date: 9/18/2025, modified for manuscript 8/21/2026 

#purpose: this script uses spOoccupancy model output from the multi-regional bird project multi-species occupancy models
#         and formats summaries for downstream analyses and manuscript

###################
# load functions  #
###################
source(here::here("CodeProject","03-model output","03-modelsummary.load.packages.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.cov.manuscript.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.load.packages.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.location.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.habitat.classify.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.manuscript.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.alpha.manuscript.R"))



source(here::here("CodeProject","03-model output","03-model.out.summary.plot.beta.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.beta.buckets.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.beta.allbuckets.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.SR.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.beta.allbuckets.priorityspp.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.beta.priorityspp.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.plot.psi.priorityspp.R"))


#############################################
# load MCMC output file from modeling step  #
#############################################

# define landscape 

landscape <- c('KootenaiComplex','NezPerceClearwaterLowerSalmon','ColoradoFrontRange','4FRI','EnchantedCircle',
               'Prescott','PineValley','SierraAndElkoFronts','SWIdaho','Wasatch')

regions <- c('R1','R1','R2','R3','R3','R3','R4','R4','R4','R4')

#account for multiple landscapes within one region
#NOTE: this needs to change if using multiple landscapes over multiple regions
#NOTE: also change regionname below as well

#Priority landscapes from Region 3
landname <- landscape[4:6]
regionname <- regions[4:6]

landtemp <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],sep="")

#load beta summary
betaoutputname <- paste(regionname[[1]],"_",landtemp,"_betasummary.rds",sep="")
beta <- readRDS(file=here::here("DataOutput",betaoutputname))

#load alpha summary
alphaoutputname <- paste(regionname[[1]],"_",landtemp,"_alphasummary.rds",sep="")
alpha <- readRDS(file=here::here("DataOutput",alphaoutputname))

#load SR summary
SRoutputname <- paste(regionname[[1]],"_",landtemp,"_richnesssum.rds",sep="")
SR <- readRDS(file=here::here("DataOutput",SRoutputname))

#load psi summary
psioutputname <- paste(regionname[[1]],"_",landtemp,"_psisummary.rds",sep="")
psi <- readRDS(file=here::here("DataOutput",psioutputname))

# load data from data wrangling step to get grid-level information and 
# all of the covariates

landscapefilename <- paste(regionname[[1]],"_",landtemp,"_modeldata.rds",sep="")

wrangled.data <- readRDS(file=here::here("DataOutput",landscapefilename))

#also load not standardized data to visualize covariates on original scales + attribution
#of prescribed fire, mechanical treatment or both to treatment categories

landscapefilename2 <- paste(regionname[[1]],"_",landtemp,"_modeldata.notstd.rds",sep="")
wrangled.data.notstd <- readRDS(file=here::here("DataOutput",landscapefilename2))

#################################################################################
#get priority landscape names for grids
#NOTE: add grid.loc to output of wrangled.data 
location.wrangle(landname,regionname)
grid.loc$gridnumber <- grid.loc$GridNumber

####################################################
# covariate only plots (Supplemental figures 3-7)  #
####################################################

#get dominant veg types and number of veg types to use in data viz
habitat.classify(wrangled.data.notstd)

#create treatment dataframe for data viz
trt.df <- data.frame(wrangled.data.notstd$occ.covs["trt"],
                     wrangled.data.notstd$occ.covs["trt.m"],
                     wrangled.data.notstd$occ.covs["trt.pf"],
                     wrangled.data.notstd$occ.covs["trthist"],
                     wrangled.data.notstd$occ.covs["trthist.m"],
                     wrangled.data.notstd$occ.covs["trthist.pf"])

trt.df$trt.both <- 0
trt.df$trt.both[trt.df$trt.m==1 & trt.df$trt.pf==1] <- 1

trt.df$trt.m.only <- 0
trt.df$trt.m.only[trt.df$trt.m==1 & trt.df$trt.pf==0] <- 1

trt.df$trt.pf.only <- 0
trt.df$trt.pf.only[trt.df$trt.m==0 & trt.df$trt.pf==1] <- 1

trt.df$trthist.both <- 0
trt.df$trthist.both[trt.df$trthist.m==1 & trt.df$trthist.pf==1] <- 1

trt.df$trthist.m.only <- 0
trt.df$trthist.m.only[trt.df$trthist.m==1 & trt.df$trthist.pf==0] <- 1

trt.df$trthist.pf.only <- 0
trt.df$trthist.pf.only[trt.df$trthist.m==0 & trt.df$trthist.pf==1] <- 1

#proportions of treatment history with prescribed fire, mechanical treatments or both
n.grids <- dim(trt.df)[1]
n.trthist <- sum(trt.df$trthist)
n.trthistboth <- sum(trt.df$trthist.both)
n.trthistmonly <- sum(trt.df$trthist.m.only)
n.trthistpfonly <- sum(trt.df$trthist.pf.only)
prop.trthist <- n.trthist/n.grids
prop.trthist.both <- n.trthistboth/n.trthist
prop.trthist.monly <- n.trthistmonly/n.trthist
prop.trthist.pfonly <- n.trthistpfonly/n.trthist

prop.trthist.all <- c(prop.trthist.both*100,prop.trthist.monly*100,prop.trthist.pfonly*100)
trthist.type <- c('Both mechanical and prescribed fire','Mechanical only','Prescribed fire only')
trthist.prop.df <- data.frame(trthist.type,prop.trthist.all)

#proportions of treatment during the study with prescribed fire, mechanical treatments or both
n.trt <- sum(trt.df$trt)
n.trtboth <- sum(trt.df$trt.both)
n.trtmonly <- sum(trt.df$trt.m.only)
n.trtpfonly <- sum(trt.df$trt.pf.only)
prop.trt <- n.trt/n.grids
prop.trt.both <- n.trtboth/n.trt
prop.trt.monly <- n.trtmonly/n.trt
prop.trt.pfonly <- n.trtpfonly/n.trt

prop.trt.all <- c(prop.trt.both*100,prop.trt.monly*100,prop.trt.pfonly*100)
trt.type <- c('Both mechanical and prescribed fire','Mechanical only','Prescribed fire only')
trt.prop.df <- data.frame(trt.type,prop.trt.all)

#indicate which covariates and names to use in plotting here
#just site
site.cov <- data.frame(wrangled.data.notstd$occ.covs["elev.notstd"],
                       wrangled.data.notstd$occ.covs["lat.notstd"],
                       wrangled.data.notstd$occ.covs["inPL"],
                       wrangled.data.notstd$occ.covs["avgwildfiresev.notstd"],
                       wrangled.data.notstd$occ.covs["avgrxsev.notstd"],
                       wrangled.data.notstd$occ.covs["wildfire"],
                       wrangled.data.notstd$occ.covs["wfhist"],
                       wrangled.data.notstd$occ.covs["site"])

site.cov[is.na(site.cov)] <- NA

sitecovnames <- c("latitude","elevation","in priority landscape",
                  "average wildfire severity","average prescribed fire severity","average prescribed fire size")

plot.cov(wrangled.data,grid.loc,site.cov,sitecovnames,trthist.prop.df,trt.prop.df,veg.types,landname)

####################################################################
# individual species responses with alphas (detection) SI Figure 2 #
####################################################################

detnames <- c("DOY","tday")
detfullnames <- c("day of year","time of day")

plot.alpha(alpha,detnames,detfullnames,landname)

######################
# manuscript figures #
######################

#Figures 4,5,6,7,8,Box Figure 1, and SI Figure 8
plot.manuscript(beta,landname,psi,wrangled.data,wrangled.data.notstd,grid.loc,SR)

















##########################
# Species richness plots #
##########################
#indicate which covariates and names to use in plotting here
#just site
site.cov <- data.frame(wrangled.data.notstd$occ.covs["noise.notstd"],
                       wrangled.data.notstd$occ.covs["road.notstd"],
                       wrangled.data.notstd$occ.covs["elev.notstd"],
                       wrangled.data.notstd$occ.covs["lat.notstd"],
                       wrangled.data.notstd$occ.covs["avgFACTSsurface.notstd"],
                       wrangled.data.notstd$occ.covs["inPL"],
                       wrangled.data.notstd$occ.covs["avgwildfiresev.notstd"],
                       wrangled.data.notstd$occ.covs["avgrxsev.notstd"],
                       wrangled.data.notstd$occ.covs["wildfire"],
                       wrangled.data.notstd$occ.covs["wfhist"],
                       wrangled.data.notstd$occ.covs["site"])

site.cov[is.na(site.cov)] <- NA

sitecovnames <- c("noise","distance to road","average surface fuels",
                  "average wildfire severity","average prescribed fire severity")

#site by year
siteyear.cov <- data.frame(wrangled.data.notstd$occ.covs["MAT.notstd"],
                           wrangled.data.notstd$occ.covs["iso.notstd"],
                           wrangled.data.notstd$occ.covs["Tseason.notstd"],
                           wrangled.data.notstd$occ.covs["MAP.notstd"],
                           wrangled.data.notstd$occ.covs["PPTSeason.notstd"],
                           wrangled.data.notstd$occ.covs["TaveWeQ.notstd"],
                           wrangled.data.notstd$occ.covs["TaveDQ.notstd"],
                           wrangled.data.notstd$occ.covs["PPTWaQ.notstd"],
                           wrangled.data.notstd$occ.covs["cancov.notstd"],
                           wrangled.data.notstd$occ.covs["vegdep.notstd"],
                           wrangled.data.notstd$occ.covs["canbulkden.notstd"],
                           wrangled.data.notstd$occ.covs["foredgeden.notstd"],
                           wrangled.data.notstd$occ.covs["ResidYswfSev"],
                           wrangled.data.notstd$occ.covs["aftertrt"],
                           wrangled.data.notstd$occ.covs["afterwf"],
                           wrangled.data.notstd$occ.covs["year"])

siteyearcovnames <- c("mean annual temperature","isothermality","seasonal temperature","mean annual precipitation",
                      "seasonal precipitation","average temperature wettest quarter","average temperature driest quarter",
                      "precipitation warmest quarter","years since wildfire and severity residuals")

siteyearcovnames2 <- c("canopy cover","vegetation departure","canopy bulk density","forest edge density")

plot.SR(wrangled.data,grid.loc,site.cov,sitecovnames,siteyear.cov,siteyearcovnames,siteyearcovnames2,veg.types,landname,SR,trt.df)

########################################################
# individual species responses with betas (first pass) #
########################################################

vegnames <- c("cancov","canbulkden","vegdep","foredgeden")
vegfullnames <- c("canopy cover","canopy bulk density","vegetation departure","forest edge density")

plot.beta(beta,vegnames,vegfullnames,landname,"veg_structure")

vegtypenames <- c("sprucefir","mixedconifer","ponderosapine","pinyonjuniper","madreanoak")
vegtypefullnames <- c("spruce-fir","mixed conifer","ponderosa pine","pinyon juniper","madrean oak")

plot.beta(beta,vegtypenames,vegtypefullnames,landname,"veg_type")

anthronames <- c("noise","light","road")
anthrofullnames <- c("noise","light","distance to road")

plot.beta(beta,anthronames,anthrofullnames,landname,"anthro")

climatenames <- c("MAT","iso","Tseason","MAP","PPTSeason","TaveWeQ","TaveDQ","PPTWaQ")
climatefullnames <- c("mean annual temperature","isothermality","seasonal temperature","mean annual precipitation",
                      "seasonal precipitation","average temperature wettest quarter","average temperature driest quarter",
                      "precipitation warmest quarter")

plot.beta(beta,climatenames,climatefullnames,landname,"climate")

mngmtnames <- c("avgFACTSladdercanopy","avgFACTSsurface","inPL","trt","trthist","aftertrt","avgrxsev","avgrxsize","aftertrt:avgFACTSladdercanopy",
                "aftertrt:avgFACTSsurface","aftertrt:avgrxsev","aftertrt:avgrxsize")
mngmtfullnames <- c("average ladder and canopy fuels","average surface fuels","in priority landscape","treatment indicator","treatment history indicator",
                    "after treatment indicator","average prescribed fire severity","average prescribed fire size",
                    "aftertrt:avgFACTSladdercanopy","aftertrt:avgFACTSsurface",
                    "aftertrt:avgrxsev","aftertrt:avgrxsize")

plot.beta(beta,mngmtnames,mngmtfullnames,landname,"mngmt")

firenames <- c("avgwildfiresev","ResidYswfSev","afterwf","wildfire","wfhist","afterwf:avgwildfiresev-")
firefullnames <- c("average wildfire severity","years since wildfire and severity residuals",
                   "after wildfire indicator","wildfire indicator","wildfire history","afterwf:avgwildfiresev-")

plot.beta(beta,firenames,firefullnames,landname,"wildfire")

miscnames <- c("year","elev","lat")
miscfullnames <- c("year","elevation","latitude")

plot.beta(beta,miscnames,miscfullnames,landname,"misc")

########################################################
# individual species responses with betas (final pass) #
########################################################

vegnames2 <- c("cancov","canbulkden","vegdep","foredgeden")
vegfullnames2 <- c("canopy cover","canopy bulk density","vegetation departure","forest edge density")

plot.beta.final(beta,vegnames2,vegfullnames2,landname,"veg_structure")

vegtypenames2 <- c("sprucefir","mixedconifer","ponderosapine","pinyonjuniper","madreanoak")
vegtypefullnames2 <- c("spruce-fir","mixed conifer","ponderosa pine","pinyon juniper","madrean oak")

plot.beta.final(beta,vegtypenames2,vegtypefullnames2,landname,"veg_type")

anthronames2 <- c("noise","light","road")
anthrofullnames2 <- c("noise","light","distance to road")

plot.beta.final(beta,anthronames2,anthrofullnames2,landname,"anthro")

climatenames2 <- c("MAT","iso","Tseason","MAP","PPTSeason","TaveWeQ","TaveDQ","PPTWaQ")
climatefullnames2 <- c("mean annual temperature","isothermality","seasonal temperature","mean annual precipitation",
                      "seasonal precipitation","average temperature wettest quarter","average temperature driest quarter",
                      "precipitation warmest quarter")

plot.beta.final(beta,climatenames2,climatefullnames2,landname,"climate")

mngmtnames2 <- c("avgFACTSladdercanopy","avgFACTSsurface","inPL","trt","trthist","aftertrt","avgrxsev","avgrxsize","aftertrt:avgFACTSladdercanopy",
                "aftertrt:avgFACTSsurface","aftertrt:avgrxsev","aftertrt:avgrxsize")
mngmtfullnames2 <- c("average ladder and canopy fuels","average surface fuels","in priority landscape","treatment indicator","treatment history indicator",
                    "after treatment indicator","average prescribed fire severity","average prescribed fire size",
                    "aftertrtandavgFACTSladdercanopy","aftertrtandavgFACTSsurface",
                    "aftertrtandavgrxsev","aftertrtandavgrxsize")

plot.beta.final(beta,mngmtnames2,mngmtfullnames2,landname,"mngmt")

firenames2 <- c("avgwildfiresev","ResidYswfSev","afterwf","wildfire","wfhist","afterwf:avgwildfiresev")
firefullnames2 <- c("average wildfire severity","years since wildfire and severity residuals",
                   "after wildfire indicator","wildfire indicator","wildfire history","afterwfandavgwildfiresev")

plot.beta.final(beta,firenames2,firefullnames2,landname,"wildfire")

miscnames2 <- c("year","elev","lat")
miscfullnames2 <- c("year","elevation","latitude")

plot.beta.final(beta,miscnames2,miscfullnames2,landname,"misc")

########################################################
# individual species responses with betas (buckets) #
########################################################
vegnames3 <- c("cancov","canbulkden","vegdep","foredgeden",
               "sprucefir","mixedconifer","ponderosapine","pinyonjuniper","madreanoak")
vegop <- c(1,1,1,1,0,0,0,0,0)
vegfullnames3 <- c("canopy cover","canopy bulk density","vegetation departure","forest edge density",
                   "spruce-fir","mixed conifer","ponderosa pine","pinyon juniper","madrean oak")

plot.beta.bucket(beta,vegnames3,vegfullnames3,landname,"veg_structure")

anthronames3 <- c("noise","light","road")
anthrofullnames3 <- c("noise","light","distance to road")
anthroop <- c(1,1,1)

plot.beta.bucket(beta,anthronames3,anthrofullnames3,landname,"anthro")

climatenames3 <- c("MAT","iso","Tseason","MAP","PPTSeason","TaveWeQ","TaveDQ","PPTWaQ")
climatefullnames3 <- c("mean annual temperature","isothermality","seasonal temperature","mean annual precipitation",
                       "seasonal precipitation","average temperature wettest quarter","average temperature driest quarter",
                       "precipitation warmest quarter")
climateop <- rep(0,length(climatenames3))

plot.beta.bucket(beta,climatenames3,climatefullnames3,landname,"climate")

mngmtnames3 <- c("avgFACTSladdercanopy","avgFACTSsurface","inPL","trt","trthist","aftertrt","avgrxsev","avgrxsize","aftertrt:avgFACTSladdercanopy",
                 "aftertrt:avgFACTSsurface","aftertrt:avgrxsev","aftertrt:avgrxsize")
mngmtfullnames3 <- c("average ladder and canopy fuels","average surface fuels","in priority landscape","treatment indicator","treatment history indicator",
                     "after treatment indicator","average prescribed fire severity","average prescribed fire size",
                     "aftertrtandavgFACTSladdercanopy","aftertrtandavgFACTSsurface",
                     "aftertrtandavgrxsev","aftertrtandavgrxsize")

mngmtop <- c(1,1,0,1,0,1,1,1,1,1,1,1)
plot.beta.bucket(beta,mngmtnames3,mngmtfullnames3,landname,"mngmt")

firenames3 <- c("avgwildfiresev","ResidYswfSev","afterwf","wildfire","wfhist","afterwf:avgwildfiresev")
firefullnames3 <- c("average wildfire severity","years since wildfire and severity residuals",
                    "after wildfire indicator","wildfire indicator","wildfire history","afterwfandavgwildfiresev")

fireop <- c(1,0,0,0,0,1)
plot.beta.bucket(beta,firenames3,firefullnames3,landname,"wildfire")

#################################################
# overall bucket responses with betas (buckets) #
#################################################

covnames <- c(vegnames3,anthronames3,climatenames3,mngmtnames3,firenames3)
covfullnames <- c(vegfullnames3,anthrofullnames3,climatefullnames3,mngmtfullnames3,firefullnames3)

vegbucket <- rep("vegetation structure",length(vegnames3))
anthrobucket <- rep("anthropogenic",length(anthronames3))
climatebucket <- rep("climate",length(climatenames3))
mngmtbucket <- rep("management",length(mngmtnames3))
firebucket <- rep("fire",length(firenames3))

bucketnames <- c(vegbucket,anthrobucket,climatebucket,mngmtbucket,firebucket)
operational <- c(vegop,anthroop,climateop,mngmtop,fireop)

plot.beta.allbucket(beta,covnames,covfullnames,landname,bucketnames,operational)

################################################
# priority species with alphas, betas, and psi #
################################################

#modify a few of the occupancy covariates that are plotted
#because not all have species with positive responses and added the misc categories

anthronames4 <- c("noise","road")
anthrofullnames4 <- c("noise","distance to road")
anthroop2 <- c(1,1)

climatenames4 <- c("MAT","iso","Tseason","MAP","PPTSeason","TaveWeQ","TaveDQ","PPTWaQ","lat","elev","year")
climatefullnames4 <- c("mean annual temperature","isothermality","seasonal temperature","mean annual precipitation",
                       "seasonal precipitation","average temperature wettest quarter","average temperature driest quarter",
                       "precipitation warmest quarter","latitude","elevation","year")
climateop2 <- rep(0,length(climatenames4))

mngmtnames4 <- c("avgFACTSsurface","inPL","trt","trthist","aftertrt","avgrxsev","aftertrt:avgrxsev")
mngmtfullnames4 <- c("average surface fuels","in priority landscape","treatment indicator","treatment history indicator",
                     "after treatment indicator","average prescribed fire severity","aftertrtandavgrxsev")

mngmtop2 <- c(1,0,1,0,1,1,1)

firenames4 <- c("avgwildfiresev","ResidYswfSev","afterwf","wildfire","afterwf:avgwildfiresev")
firefullnames4 <- c("average wildfire severity","years since wildfire and severity residuals",
                    "after wildfire indicator","wildfire indicator","afterwfandavgwildfiresev")

fireop2 <- c(1,0,0,0,1)

covnames <- c(vegnames3,anthronames4,climatenames4,mngmtnames4,firenames4)
covfullnames <- c(vegfullnames3,anthrofullnames4,climatefullnames4,mngmtfullnames4,firefullnames4)

vegbucket <- rep("vegetation structure",length(vegnames3))
anthrobucket <- rep("anthropogenic",length(anthronames4))
climatebucket <- rep("climate",length(climatenames4))
mngmtbucket <- rep("management",length(mngmtnames4))
firebucket <- rep("fire",length(firenames4))

bucketnames <- c(vegbucket,anthrobucket,climatebucket,mngmtbucket,firebucket)
operational <- c(vegop,anthroop2,climateop2,mngmtop2,fireop2)

#output priority species plots by priority landscape
for(i in 1:length(landname)){
  landsc <- paste(landname[i],".priorityspp.list.csv",sep="")
  
  priorityspp <- read.csv(file=here::here("DataOutput","priority.species",landsc))
  
  #plot.beta.allbucket.priority(priorityspp,beta,covnames,covfullnames,bucketnames,operational,landname[i])
  
  #plot.beta.priorityspp(priorityspp,beta,covnames,covfullnames,landname[i],bucketnames)
  
  plot.psi.priorityspp(priorityspp,psi,landname[i],wrangled.data,wrangled.data.notstd,grid.loc)
}


