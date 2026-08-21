#author: Jamie Sanderlin
#date: 1/21/2026 

#purpose: this script uses spOoccupancy model output from the multi-regional bird project multi-species occupancy models
#         and runs analysis with species richness

###################
# load functions  #
###################
source(here::here("CodeProject","04-model output analysis","04-modeloutanalysis.load.packages.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.load.packages.R"))
source(here::here("CodeProject","01-data wrangle","01-data wrangle.spOc.location.R"))
source(here::here("CodeProject","03-model output","03-model.out.summary.habitat.classify.R"))
source(here::here("CodeProject","04-model output analysis","04-model.out.wrangle.R"))

##################################################################
# load MCMC output file from modeling step and all relevant data #
##################################################################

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

#load SR summary
SRoutputname <- paste(regionname[[1]],"_",landtemp,"_richnesssum.rds",sep="")
SR <- readRDS(file=here::here("DataOutput",SRoutputname))

# load data from data wrangling step to get grid-level information and 
# all of the covariates
landscapefilename <- paste(regionname[[1]],"_",landtemp,"_modeldata.rds",sep="")
wrangled.data <- readRDS(file=here::here("DataOutput",landscapefilename))

#also load not standardized data to visualize covariates on original scales 
landscapefilename2 <- paste(regionname[[1]],"_",landtemp,"_modeldata.notstd.rds",sep="")
wrangled.data.notstd <- readRDS(file=here::here("DataOutput",landscapefilename2))

#get priority landscape names for grids
#NOTE: add grid.loc to output of wrangled.data 
location.wrangle(landname,regionname)
grid.loc$gridnumber <- grid.loc$GridNumber

#get dominant veg types and number of veg types 
habitat.classify(wrangled.data.notstd)

##################################
# create dataframes for analysis #
##################################

wrangle.output(wrangled.data,wrangled.data.notstd,veg.types,SR)

#############################################
# Bayesian regression with species richness #
#############################################

#fire covariates
fit_brms_fire <- brm(mean|se(sd, sigma=TRUE)~ 1 + avgwildfiresev + avgrxsev + dom.veg + (1|Grid),
                    data=fire.brms.dat,
                    prior = c(prior(normal(0,1), class = Intercept),
                              prior(normal(0,1), class = sd, group = Grid)),
                    iter=2000, warmup =1000, cores=3, chains =3, seed =14)

saveRDS(fit_brms_fire, file = here::here("DataOutput","SR.analysis","fit_brms_fire_v03.rds"))

#climate covariates
fit_brms_climate <- brm(mean|se(sd, sigma=TRUE)~ 1 + MAT.flat + MAP.flat + MAT2.std + MAP2.std + (1|Grid),
                     data=climate.brms.dat,
                     prior = c(prior(normal(0,1), class = Intercept),
                               prior(normal(0,1), class = sd, group = Grid)),
                     iter=2000, warmup =1000, cores=3, chains =3, seed =14)

saveRDS(fit_brms_climate, file = here::here("DataOutput","SR.analysis","fit_brms_climate.rds"))

#treatment covariates
fit_brms_trt <- brm(mean|se(sd, sigma=TRUE)~ 1 + trthist + trt + dom.veg + trt*dom.veg + aftertrt.flat + aftertrt.flat*dom.veg  + (1|Grid),
                        data=trt.brms.dat,
                        prior = c(prior(normal(0,1), class = Intercept),
                                  prior(normal(0,1), class = sd, group = Grid)),
                        iter=2000, warmup =1000, cores=3, chains =3, seed =14)

saveRDS(fit_brms_trt, file = here::here("DataOutput","SR.analysis","fit_brms_trt.rds"))

#veg structure covariates
fit_brms_veg <- brm(mean|se(sd, sigma=TRUE)~ 1 + cancov.flat + cancov2.std + cancov.flat*dom.veg + cancov2.std*dom.veg + ntypes + ntypes*dom.veg + (1|Grid),
                    data=veg.brms.dat,
                    prior = c(prior(normal(0,1), class = Intercept),
                              prior(normal(0,1), class = sd, group = Grid)),
                    iter=2000, warmup =1000, cores=3, chains =3, seed =14)

saveRDS(fit_brms_veg, file = here::here("DataOutput","SR.analysis","fit_brms_veg_v02.rds"))

#treatment covariates (just 4FRI)
fit_brms_trt_4fri <- brm(mean|se(sd, sigma=TRUE)~ 1 + trthist + trt + dom.veg + trt*dom.veg + aftertrt.flat + aftertrt.flat*dom.veg  + (1|Grid),
                    data=trt.brms.4fri.dat,
                    prior = c(prior(normal(0,1), class = Intercept),
                              prior(normal(0,1), class = sd, group = Grid)),
                    iter=4000, warmup =2000, cores=3, chains =3, seed =14)

saveRDS(fit_brms_trt_4fri, file = here::here("DataOutput","SR.analysis","fit_brms_trt_4fri.rds"))
