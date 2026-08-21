#author: Jamie Sanderlin
#date: 4/10/2025

#purpose: this script uses wrangled IMBCR bird and veg data for multi-species occupancy models
#         for multiple seasons using spOccupancy. 

#note: we used a computer cluster for efficiency. We ran each chain separately and combined
#      results after convergence in the output step so that results were available in a 
#      reasonable time frame.

###################
# load functions  #
###################
source(here::here("CodeProject","02-model","02-model.load.packages.spOc.R"))

#################################
# define landscape for modeling #
#################################

landscape <- c('KootenaiComplex','NezPerceClearwaterLowerSalmon','ColoradoFrontRange','4FRI','EnchantedCircle',
               'Prescott','PineValley','SierraAndElkoFronts','SWIdaho','Wasatch')

regions <- c('R1','R1','R2','R3','R3','R3','R4','R4','R4','R4')

#Priority landscapes from Region 3
landname <- landscape[4:6]
regionname <- regions[4:6]

#######################################
# load data from data wrangling step  #
#######################################
#account for multiple landscapes within one region
#NOTE: this needs to change if using multiple landscapes over multiple regions
#NOTE: also change regionname below as well

landtemp <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],sep="")
landscapefilename <- paste(regionname[[1]],"_",landtemp,"_modeldata.rds",sep="")

wrangled.data <- readRDS(file=here::here("DataOutput",landscapefilename))

##############################################
# provide initial parameter values for model #
##############################################
z.init <- apply(wrangled.data$y,c(1,2,3), function(a) as.numeric(sum(a, na.rm = TRUE) > 0))

inits.list <- list(alpha.comm = 0, 
                   beta.comm = 0, 
                   beta = 0, 
                   alpha = 0,
                   tau.sq.beta.ig = list(a = 0.1, b = 0.1), 
                   tau.sq.alpha.ig = list(a = 0.1, b = 0.1),
                   z = z.init)

prior.list <- list(beta.comm.normal = list(mean = 0, var = 2.72), 
                   alpha.comm.normal = list(mean = 0, var = 2.72), 
                   tau.sq.beta.ig = list(a = 0.1, b = 0.1), 
                   tau.sq.alpha.ig = list(a = 0.1, b = 0.1))

#____________tuning______________________________
tuning.list <- list(phi = 1)

#____________arguments___________________________
#note: update arguments for final model that has convergence
n.chains <- 3 #for efficiency we ran each chain separately, but there are 3 total
n.batch <- 10 #use at least 120 to get 3000 samples
batch.length <- 200
n.burn <- 500 #use at least 2000 for final
n.thin <- 1
n.samples <- n.batch * batch.length

occ.formula = ~ noise + light + road + MAT + iso + Tseason + MAP + PPTSeason +
  TaveWeQ + TaveDQ + PPTWaQ + elev + lat + inPL + trt + wildfire + wfhist + trthist + 
  afterwf + aftertrt + aftertrt*avgFACTSladdercanopy + 
  aftertrt*avgFACTSsurface +  aftertrt*avgrxsev + aftertrt*avgrxsize + 
  afterwf*avgwildfiresev + ResidYswfSev + cancov + vegdep + canbulkden + foredgeden + 
  sprucefir + mixedconifer + ponderosapine + pinyonjuniper + madreanoak + year + (1|site)

det.formula = ~ DOY + tday + (1|obs)

#gc()

out <- tMsPGOcc(occ.formula = occ.formula, 
               det.formula = det.formula, 
               data = wrangled.data, 
               inits = inits.list, 
               n.batch = n.batch,
               batch.length = batch.length,
               accept.rate = 0.43,
               priors = prior.list, 
               n.omp.threads = 1, 
               verbose = TRUE, 
               n.report = 1, 
               n.burn = n.burn, 
               n.thin = n.thin, 
               n.chains = n.chains)

#summary(out, level = 'community')
#summary(out, level = 'species')

#________________________________________________________________
#NOTE: if using all 3 chains in spOccupancy call do the following
#________________________________________________________________

#####################
# check convergence #
#####################

#Rhat <- out$rhat
#outputnamerhat <- paste(regionname[[1]],"_",landtemp,"_Rhat.rds",sep="")
#saveRDS(Rhat, file=here::here("DataOutput",outputnamerhat))

###############
# save output #
###############

#outputname2 <- paste(regionname[[1]],"_",landtemp,"_modeloutput.rds",sep="")
#saveRDS(out, file=here::here("DataOutput",outputname2))

#_______________________________________________________________________
#NOTE: if using 3 chains separately in spOccupancy call do the following
#_______________________________________________________________________

###########################################################################
# save output of mcmc samples to assess convergence in next pipeline step #
###########################################################################

#names <- c("beta.comm.samples", 'alpha.comm.samples',
#           'tau.sq.beta.samples', 'tau.sq.alpha.samples',
#           'beta.samples', 'alpha.samples', 'sigma.sq.p.samples',
#           'alpha.star.samples', 'sigma.sq.psi.samples',
#           'beta.star.samples')

#out2 <- out[names]

#outputnamech1 <- paste(regionname[[1]],"_",landtemp,"_chain1_samples.rds",sep="")
#outputnamech2 <- paste(regionname[[1]],"_",landtemp,"_chain2_samples.rds",sep="")
#outputnamech3 <- paste(regionname[[1]],"_",landtemp,"_chain3_samples.rds",sep="")

#saveRDS(out2,file=here::here("DataOutput",outputnamevch1))
#saveRDS(out2,file=here::here("DataOutput",outputnamevch2))
#saveRDS(out2,file=here::here("DataOutput",outputnamevch3))

# Get z.samples and psi.samples -------------------------------------------

#names2 <- c("z.samples", 'psi.samples')

#out3 <- out[names2]

#outputnamezch1 <- paste(regionname[[1]],"_",landtemp,"_chain1_zpsisamples.rds",sep="")
#outputnamezch2 <- paste(regionname[[1]],"_",landtemp,"_chain2_zpsisamples.rds",sep="")
#outputnamezch3 <- paste(regionname[[1]],"_",landtemp,"_chain3_zpsisamples.rds",sep="")

#saveRDS(out3,file=here::here("DataOutput",outputnamezvch1))
#saveRDS(out3,file=here::here("DataOutput",outputnamezvch2))
#saveRDS(out3,file=here::here("DataOutput",outputnamezvch3))
