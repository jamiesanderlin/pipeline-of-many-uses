# Data wrangle of model output 
# RMRS 
# Author: Jamie Sanderlin
# Date: 01/22/2026

# Code purpose: wrangle data output from Bayesian models to use in Bayesian regression

#################################### Intro #####################################

# Name: wrangle.output
# Description:  function to wrangle output and covariates for Bayesian regression

################################# Arguments ####################################
# wrangled.data:
#       list of y, occ.covs, and det.covs (standardized) from wrangling step

# wrangled.data.notstd:
#       list of y, occ.covs, and det.covs (not standardized) from wrangling step

# veg.types:
#       dataframe with dominant vegetationtype and number of dominant vegetation
#       types for each grid

# SR:
#       dataframe with output of species richness by grid and year, with
#       median, ubci, lbci, mean, and sd

################################## Output ######################################

# outputs a dataframe of covariates for use in regression

#brms.data:
#       dataframe with vegetation, climate, treatment, fire, and treatment with 4FRI

################################################################################

#NOTES

#1. Dataframe output is with standardized covariates
#2. The code is for data to support a regression with species richness output
#3. Not all covariates are included, so this would need to be modified in future

################################################################################

wrangle.output <- function(wrangled.data,wrangled.data.notstd,veg.types,SR){
  
  #extract covariates that are just site
  site.cov <- data.frame(wrangled.data$occ.covs["avgwildfiresev"],
                         wrangled.data$occ.covs["avgrxsev"],
                         wrangled.data$occ.covs["trt"],
                         wrangled.data$occ.covs["trthist"],
                         wrangled.data$occ.covs["site"],
                         wrangled.data$occ.covs["inPL"])
  
  site.cov[is.na(site.cov)] <- NA
  
  #extract covariates that are site by year
  siteyear.cov <- data.frame(wrangled.data$occ.covs["MAT"],
                             wrangled.data$occ.covs["MAP"],
                             wrangled.data$occ.covs["cancov"],
                             wrangled.data$occ.covs["aftertrt"],
                             wrangled.data$occ.covs["year"])
  
  #for covariates with site and year, need to flatten out
  gridnames <- dimnames(wrangled.data$y)[[2]]
  gridnumber <- seq(1,length(gridnames))
  yearnames <- dimnames(wrangled.data$y)[[3]]
  
  MAT.flat <- rep(NA,length(gridnames)*length(yearnames))
  MAP.flat <- rep(NA,length(gridnames)*length(yearnames))
  cancov.flat <- rep(NA,length(gridnames)*length(yearnames))
  MAT.nostd.flat <- rep(NA,length(gridnames)*length(yearnames))
  MAP.nostd.flat <- rep(NA,length(gridnames)*length(yearnames))
  cancov.nostd.flat <- rep(NA,length(gridnames)*length(yearnames))
  aftertrt.flat <- rep(NA,length(gridnames)*length(yearnames))
  years.flat <- rep(NA,length(gridnames)*length(yearnames))
  gridnames.flat <- rep(NA,length(gridnames)*length(yearnames))
  gridnumber.flat <- rep(NA,length(gridnames)*length(yearnames))
  placeholder  <-1 
  
  #get order of sites/years for names
  for (i in 1:length(gridnames)){
    for (j in 1:length(yearnames)){
      MAT.flat[placeholder] <- wrangled.data$occ.covs$MAT[i,j]
      MAP.flat[placeholder] <- wrangled.data$occ.covs$MAP[i,j]
      cancov.flat[placeholder] <- wrangled.data$occ.covs$cancov[i,j]
      MAT.nostd.flat[placeholder] <- wrangled.data.notstd$occ.covs.notstd$MAT.notstd[i,j]
      MAP.nostd.flat[placeholder] <- wrangled.data.notstd$occ.covs.notstd$MAP.notstd[i,j]
      cancov.nostd.flat[placeholder] <- wrangled.data.notstd$occ.covs.notstd$cancov.notstd[i,j]
      aftertrt.flat[placeholder] <- wrangled.data$occ.covs$aftertrt[i,j]
      
      years.flat[placeholder] <- yearnames[j]
      gridnames.flat[placeholder] <- gridnames[i]
      gridnumber.flat[placeholder] <- gridnumber[i]
      
      placeholder <- placeholder +1
    }
  }
  
  fullcov.df <- data.frame(gridnames.flat,gridnumber.flat,years.flat,MAT.flat,MAP.flat,cancov.flat,
                           aftertrt.flat,MAT.nostd.flat,MAP.nostd.flat,cancov.nostd.flat)
  
  fullcov.df$Grid <- fullcov.df$gridnumber.flat
  fullcov.df$Year <- fullcov.df$years.flat
  fullcov.df$Year <- as.numeric(fullcov.df$Year)
  fullcov.df$Grid <- as.numeric(fullcov.df$Grid)
  
  #get grid numbers/years on SR output file
  cov.df <- data.frame(gridnames,gridnumber,site.cov,veg.types)
  cov2.df <- left_join(cov.df,grid.loc, by='gridnumber')
  cov2.df$Grid <- cov2.df$gridnumber
  
  #now merge with SR results
  SR$Grid <- as.numeric(SR$Grid)
  SR$Year <- as.numeric(SR$Year)
  SR.df <- left_join(SR,cov2.df, by='Grid')
  
  #make sure Years are 2009 through 2023 not 1 through 15
  SR.df$Year[SR.df$Year==1] <- 2009
  SR.df$Year[SR.df$Year==2] <- 2010
  SR.df$Year[SR.df$Year==3] <- 2011
  SR.df$Year[SR.df$Year==4] <- 2012
  SR.df$Year[SR.df$Year==5] <- 2013
  SR.df$Year[SR.df$Year==6] <- 2014
  SR.df$Year[SR.df$Year==7] <- 2015
  SR.df$Year[SR.df$Year==8] <- 2016
  SR.df$Year[SR.df$Year==9] <- 2017
  SR.df$Year[SR.df$Year==10] <- 2018
  SR.df$Year[SR.df$Year==11] <- 2019
  SR.df$Year[SR.df$Year==12] <- 2020
  SR.df$Year[SR.df$Year==13] <- 2021
  SR.df$Year[SR.df$Year==14] <- 2022
  SR.df$Year[SR.df$Year==15] <- 2023
  
  SR.year.df <- left_join(SR.df,fullcov.df, by=c('Grid','Year'))
  
  #add quadratic terms
  SR.year.df$MAT2.nostd <- (SR.year.df$MAT.nostd.flat)^2
  SR.year.df$MAP2.nostd <- (SR.year.df$MAP.nostd.flat)^2
  SR.year.df$cancov2.nostd <- (SR.year.df$cancov.nostd.flat)^2
  
  #standardize
  MAT2.std <- scale(SR.year.df$MAT2.nostd)
  MAP2.std <- scale(SR.year.df$MAP2.nostd)
  cancov2.std <- scale(SR.year.df$cancov2.nostd)
  
  #check for NA and if there are some, insert with 0 (imputation with mean)
  MAT2.std[is.na(MAT2.std)] <- 0
  MAP2.std[is.na(MAP2.std)] <- 0
  cancov2.std[is.na(cancov2.std)] <- 0
  
  SR.year.df$MAT2.std <- MAT2.std[,1]
  SR.year.df$MAP2.std <- MAP2.std[,1]
  SR.year.df$cancov2.std <- cancov2.std[,1]
  
  #create different dataframes for analysis
  
  veg.brms.dat <- SR.year.df %>%
    select(Grid,Year,median,uci,lci,mean,sd,dom.veg,PriorityLandscape,cancov.flat,cancov2.std,ntypes)
  
  climate.brms.dat <- SR.year.df %>%
    select(Grid,Year,median,uci,lci,mean,sd,PriorityLandscape,MAT.flat,MAP.flat,MAT2.std,MAP2.std)
  
  trt.brms.dat <- SR.year.df %>%
    select(Grid,Year,median,uci,lci,mean,sd,dom.veg,PriorityLandscape,trthist,trt,aftertrt.flat)
  
  fire.brms.dat <- SR.year.df %>%
    select(Grid,Year,median,uci,lci,mean,sd,dom.veg,PriorityLandscape,avgwildfiresev,avgrxsev,dom.veg)
  
  trt.brms.dat.subset <- SR.year.df %>%
    select(Grid,Year,median,uci,lci,mean,sd,dom.veg,PriorityLandscape,trthist,trt,aftertrt.flat,inPL.x)
  
  trt.brms.dat.4fri <- trt.brms.dat.subset %>%
    filter(PriorityLandscape=='FourFRI' & inPL.x==1)
  
  brms.data <- list('veg.brms.dat' = veg.brms.dat,
                   'climate.brms.dat'= climate.brms.dat,
                   'trt.brms.dat' = trt.brms.dat,
                   'fire.brms.dat' = fire.brms.dat,
                   'trt.brms.4fri.dat' = trt.brms.dat.4fri)
  
  list2env(brms.data ,.GlobalEnv)
  
}