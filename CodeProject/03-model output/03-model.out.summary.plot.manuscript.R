# Data output
# RMRS 
# Author: Jamie Sanderlin
# Date: 3/20/2026

# Code purpose: plot all manuscript plots

#################################### Intro #####################################

# Name: plot.manuscript
# Description:  function to plot manuscript plots

################################# Arguments ####################################
# beta:
#       dataframe with output for all species for all beta (occupancy) covariates
#       contains mean, sd, upper/lower BCI, median, Rhat, n effective size

# landscapename:
#       vector of landscape names used for plotting

# psi:
#       dataframe with output of occupancy probability for species (number),
#       by grid by year, with median, lbci and ubci

# wrangled.data:
#       list of y, occ.covs, and det.covs (standardized) from wrangling step

# wrangled.data.notstd:
#       list of y, occ.covs, and det.covs (not standardized) from wrangling step

# grid.loc:
#       dataframe containing grid location information

# SR:
#       dataframe with output of species richness by grid and year, with
#       median, ubci, lbci, mean, and sd

################################## Output ######################################

# outputs plots of manuscript plots

################################################################################

plot.manuscript <- function(beta,landscapename,psi,wrangled.data,wrangled.data.notstd,grid.loc,SR){
  
  ##################################
  #parameter categories (figure 4) #
  ##################################
  
  vegnames <- c("cancov","canbulkden","vegdep","foredgeden",
                 "sprucefir","mixedconifer","ponderosapine","pinyonjuniper","madreanoak")
  vegop <- c(1,1,1,1,1,1,1,1,1)
  vegfullnames <- c("Canopy cover","Canopy bulk density","Vegetation departure","Forest edge density",
                     "Spruce-fir","Mixed conifer","Ponderosa pine","Pinyon juniper","Madrean oak")

  anthronames <- c("noise","light","road")
  anthrofullnames <- c("Noise exceedance","Artificial light at night","Distance to roads")
  anthroop <- c(1,1,1)

  climatenames <- c("MAT","iso","Tseason","MAP","PPTSeason","TaveWeQ","TaveDQ","PPTWaQ")
  climatefullnames <- c("Mean annual temperature","Isothermality","Temperature seasonality","Mean annual precipitation",
                         "Precipitation seasonality","Average temperature wettest quarter","Average temperature driest quarter",
                         "Precipitation warmest quarter")
  climateop <- rep(0,length(climatenames))

  mngmtnames <- c("avgFACTSladdercanopy","avgFACTSsurface","inPL","trt","trthist","aftertrt","avgrxsev","avgrxsize","aftertrt:avgFACTSladdercanopy",
                   "aftertrt:avgFACTSsurface","aftertrt:avgrxsev","aftertrt:avgrxsize")
  mngmtfullnames <- c("Ladder and canopy fuels","Surface fuels","In priority landscape","Treatment","Treatment history",
                       "After treatment","Prescribed fire severity","Prescribed fire size",
                       "After treatment and ladder and canopy fuels","After treatment and surface fuels",
                       "After treatment X prescribed fire severity","After treatment and prescribed fire size")
  mngmtop <- c(1,1,1,1,1,1,1,1,1,1,1,1)
  
  firenames <- c("avgwildfiresev","ResidYswfSev","afterwf","wildfire","wfhist","afterwf:avgwildfiresev")
  firefullnames <- c("Wildfire severity","Residuals of wildfire severity and time since wildfire",
                      "After wildfire","Wildfire","Wildfire history","After wildfire X wildfire severity")
  fireop <- c(1,0,0,0,0,1)
  
  othernames <- c("year","elev","lat")
  otherfullnames <- c("Year","Elevation","Latitude")
  otherop <- c(0,0,0)

  covnames <- c(vegnames,anthronames,climatenames,mngmtnames,firenames,othernames)
  covfullnames <- c(vegfullnames,anthrofullnames,climatefullnames,mngmtfullnames,firefullnames,otherfullnames)
  
  vegbucket <- rep("Vegetation structure",length(vegnames))
  anthrobucket <- rep("Anthropogenic",length(anthronames))
  climatebucket <- rep("Climate",length(climatenames))
  mngmtbucket <- rep("Management",length(mngmtnames))
  firebucket <- rep("Fire",length(firenames))
  otherbucket <- rep("Other",length(othernames))
  
  bucketnames <- c(vegbucket,anthrobucket,climatebucket,mngmtbucket,firebucket,otherbucket)
  operational <- c(vegop,anthroop,climateop,mngmtop,fireop,otherop)
  
  cov.df <- data.frame(covnames,covfullnames,bucketnames,operational)
  
  allparameter.div <- c()
  alldivnames <- c()
  alldivvalues <- c()
  allbuckets <- c()
  allop <- c()
  
  for(i in 1:length(covnames)){
    beta.parameter <- beta[grep(covnames[i], rownames(beta)),]
    
    beta.parameter$lbci <- beta.parameter$'2.5%'
    beta.parameter$ubci <- beta.parameter$'97.5%'
    beta.parameter$median <- beta.parameter$'50%'
    parameter.pos <- beta.parameter %>%
      filter(lbci > 0.0)
    parameter.neg <- beta.parameter %>%
      filter(ubci < 0.0)
    
    n.parameter.pos <- dim(parameter.pos)[1]
    n.parameter.neg <- dim(parameter.neg)[1]
    n.parameter.sig <- n.parameter.pos + n.parameter.neg
    n.parameter.neg.value <- -1*n.parameter.neg
    n.parameter.zero <- (dim(beta.parameter)[1])-n.parameter.pos-n.parameter.neg
    n.species <- dim(beta.parameter)[1]
    
    div.names <- c('total')
    div.values <- c(n.parameter.sig)
    parameter.div <- c(covfullnames[i])
    bucket.div <- c(bucketnames[i])
    op.div <- c(operational[i])
    
    allparameter.div <- c(allparameter.div,parameter.div)
    alldivnames <- c(alldivnames,div.names)
    alldivvalues <- c(alldivvalues,div.values)
    allbuckets <- c(allbuckets,bucket.div)
    allop <- c(allop,op.div)
    
  }
  
  parameter.beta.plot.div <- data.frame(allparameter.div,alldivnames,alldivvalues,allbuckets,allop)
  
  pal <- wes_palette("Zissou1",6,type='continuous')
  colpal <- c('Vegetation structure'="#3A9AB2",'Anthropogenic'="#9BBDAC",'Climate'="#DCCB4E",'Management'="#E98905",'Fire'="#F11B00", 'Other'='gray')
  
  plotbuckets <- parameter.beta.plot.div %>%
    group_by(allbuckets) %>%
    mutate(allparameter.div = fct_drop(allparameter.div)) %>%
    ungroup()

  my_plot_op = ggplot(data=plotbuckets[plotbuckets$allop=='0'&alldivvalues!=0,],aes(x=reorder(allparameter.div,alldivvalues), y=alldivvalues,fill=allbuckets))+
    geom_col(position = position_dodge(width =0.3),width = 0.3)+
    xlab("Covariate")+
    ylab("Number of species with significant responses")+
    scale_fill_manual(name="Parameter Bucket",guide = guide_legend(reverse =TRUE),values=colpal)+
    facet_grid(factor(allbuckets,
                      levels = c("Other","Vegetation structure", "Anthropogenic","Management","Fire","Climate"))~.,
               labeller = labeller(allbuckets = function(x) str_wrap(x,10)),
               scales = "free_y")+
    coord_flip()+
    ylim(0,63)+
    theme_minimal_vgrid()+
    theme(legend.position = "none",axis.text=element_text(size=12))
  
  filenamenonop <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_SI_fig8_nonoperational.jpeg",sep="")
  
  ggsave(file=here::here("DataOutput","plots",filenamenonop),plot = my_plot_op,dpi=600,width=240,height=200,units='mm')
  
  my_plot_op = ggplot(data=plotbuckets[plotbuckets$allop=='1'&alldivvalues!=0,],aes(x=reorder(allparameter.div,alldivvalues), y=alldivvalues,fill=allbuckets))+
    geom_col(position = position_dodge(width =0.3),width = 0.3)+
    xlab("Covariate")+
    ylab("Number of species with significant responses")+
    scale_fill_manual(name="Parameter Bucket",guide = guide_legend(reverse =TRUE),values=colpal)+
    facet_grid(factor(allbuckets,
                      levels = c("Other","Vegetation structure", "Anthropogenic","Management","Fire","Climate"))~.,
               labeller = labeller(allbuckets = function(x) str_wrap(x,10)),
               scales = "free_y")+
    coord_flip()+
    ylim(0,63)+
    theme_minimal_vgrid()+
    theme(legend.position = "none",axis.text=element_text(size=12))
  
  filenameop <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_fig4_operational.jpeg",sep="")
  
  ggsave(file=here::here("DataOutput","plots",filenameop),plot = my_plot_op,dpi=600,width=240,height=200,units='mm')
  
  #plot version
  my_plot2 = ggplot(data=plotbuckets,aes(x=reorder(allparameter.div,alldivvalues), y=alldivvalues,fill=allbuckets))+
    geom_col(position = position_dodge(width =0.3),width = 0.3)+
    xlab("Covariate")+
    ylab("Number of species with significant responses")+
    scale_fill_manual(name="Parameter Bucket",guide = guide_legend(reverse =TRUE),values=colpal)+
    facet_grid(factor(allbuckets,
                      levels = c("Other","Vegetation structure", "Anthropogenic","Management","Fire","Climate"))~
                 factor(allop, levels =c('1','0')),
               labeller = labeller(allbuckets = function(x) str_wrap(x,10)),
               scales = "free_y")+
    coord_flip()+
    theme_minimal_vgrid()+
    theme(legend.position = "none",axis.text=element_text(size=12))
  
  #################################################
  #beta plots for GRWA and PIJA (figures 5 and 6) #
  #################################################
  
  #first subset beta output with only these species
  code <- c("GRWA","PIJA")
  name <- c("Grace's warbler","pinyon jay")
  priorityspp <- data.frame(code,name)
  
  #create species field
  beta$code <- substr(rownames(beta),nchar(rownames(beta))-3,nchar(rownames(beta)))
  
  #subset
  beta.subset <- beta %>%
    filter(code %in% priorityspp$code) 

  nspp <- dim(priorityspp)[1]  
  
  for(i in 1:nspp){
    #subset species
    beta.spp <- beta.subset[grep(priorityspp$code[i], rownames(beta.subset)),]
    
    #subset only parameters of interest
    patterns <- cov.df$covnames
    pattern_regex <- paste(patterns,collapse = "|")
    beta.spp.parameters <- beta.spp[grepl(pattern_regex, rownames(beta.spp)),]
  
    beta.spp.parameters$lbci <- beta.spp.parameters$'2.5%'
    beta.spp.parameters$ubci <- beta.spp.parameters$'97.5%'
    beta.spp.parameters$response <- NA
    beta.spp.parameters$response[beta.spp.parameters$lbci>0.0] <- 'positive'
    beta.spp.parameters$response[beta.spp.parameters$ubci<0.0] <- 'negative'
    beta.spp.parameters$median <- beta.spp.parameters$'50%'
    
    beta.spp.parameters$parameter <- str_extract(rownames(beta.spp.parameters),"^[^-]+")
    
    #filter only positive and negative responses
    spp.parameter.pos <- beta.spp.parameters %>%
      filter(lbci > 0.0)
    spp.parameter.neg <- beta.spp.parameters %>%
      filter(ubci < 0.0)
    
    #####################################
    # plot individual species responses #
    #####################################
    
    spp.viz <- rbind(spp.parameter.pos,spp.parameter.neg)
    
    cov.df$parameter <- cov.df$covnames
    
    spp.viz.full <- left_join(spp.viz,cov.df, by="parameter")
    
    new_labels <- c("0"= "Non-operational",
                    "1"= "Operational")
    spp.viz.full$operational <- factor(spp.viz.full$operational, levels = rev(c("0","1")))
      
    if(dim(spp.viz)[1]>0){

      titlename <- paste("Covariates with significant responses",sep="")
      pal <- wes_palette("Zissou1",5,type='continuous')
      
      colpal <- c('Vegetation structure'="#3A9AB2",'Anthropogenic'="#9BBDAC",'Climate'="#DCCB4E",'Management'="#E98905",'Fire'="#F11B00", 'Other'='gray')
      
      if(priorityspp$code[i]=='GRWA'){
      my_plot_bgrwa = ggplot(data=spp.viz.full,aes(x=reorder(covfullnames,median), 
                                             y=median, color=forcats::fct(bucketnames),shape=response))+
        geom_pointrange(aes(ymin=lbci,ymax=ubci),color="black")+
        geom_point(aes(color=forcats::fct(bucketnames)),size=3)+
        #labs(title=titlename)+
        xlab("Parameter")+
        ylab(expression(hat(beta)))+
        facet_wrap(operational~.,labeller = labeller(operational = new_labels))+
        geom_hline(yintercept=0,linetype = "dashed")+
        scale_shape_manual(name="Response",values=c(15,19))+
        scale_color_manual(name="Category",values=colpal)+
        #scale_color_manual(name="Category",guide = guide_legend(reverse =TRUE),values=pal)+
        coord_flip()+
        theme_minimal()+
        theme(legend.position = "right",axis.text=element_text(size=12),axis.title=element_text(size=12),
              legend.title=element_text(size=15),legend.text=element_text(size=12),plot.title=element_text(size=15))+
        guides(color=guide_legend(nrow=6,byrow=TRUE),shape='none')
    
      filename <- paste("R3_beta_",priorityspp$code[i],"_priorityspecies.jpeg",sep="")
      ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot_bgrwa,dpi=600,width=250,height=200,units='mm')
      
      }
    
    if(priorityspp$code[i]=='PIJA'){
      my_plot_bpija = ggplot(data=spp.viz.full,aes(x=reorder(covfullnames,median), 
                                                   y=median, color=forcats::fct(bucketnames),shape=response))+
        geom_pointrange(aes(ymin=lbci,ymax=ubci),color="black")+
        geom_point(aes(color=forcats::fct(bucketnames)),size=3)+
        #labs(title=titlename)+
        xlab("Parameter")+
        ylab(expression(hat(beta)))+
        facet_wrap(operational~.,labeller = labeller(operational = new_labels))+
        geom_hline(yintercept=0,linetype = "dashed")+
        scale_shape_manual(name="Response",values=c(15,19))+
        scale_color_manual(name="Category",values=colpal)+
        coord_flip()+
        theme_minimal()+
        theme(legend.position = "right",axis.text=element_text(size=12),axis.title=element_text(size=12),
              legend.title=element_text(size=15),legend.text=element_text(size=12),plot.title=element_text(size=15))+
        guides(color=guide_legend(nrow=6,byrow=TRUE),shape='none')
      
      filename <- paste("R3_beta_",priorityspp$code[i],"_priorityspecies.jpeg",sep="")
      ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot_bpija,dpi=600,width=250,height=200,units='mm')
      
    }
    }
  }

  ###############################
  #psi plots for GRWA and PIJA #
  ###############################
  
  #add species names to psi output
  code <- rownames(wrangled.data$y)
  Species <- seq(1,length(code))
  
  spp.df <- data.frame(Species,code)
  
  psi$Species <- as.integer(psi$Species)
  psi$Grid <- as.integer(psi$Grid)
  psi$Year <- as.integer(psi$Year)
  
  #make sure Years are 2009 through 2023 not 1 through 15
  psi$Year[psi$Year==1] <- 2009
  psi$Year[psi$Year==2] <- 2010
  psi$Year[psi$Year==3] <- 2011
  psi$Year[psi$Year==4] <- 2012
  psi$Year[psi$Year==5] <- 2013
  psi$Year[psi$Year==6] <- 2014
  psi$Year[psi$Year==7] <- 2015
  psi$Year[psi$Year==8] <- 2016
  psi$Year[psi$Year==9] <- 2017
  psi$Year[psi$Year==10] <- 2018
  psi$Year[psi$Year==11] <- 2019
  psi$Year[psi$Year==12] <- 2020
  psi$Year[psi$Year==13] <- 2021
  psi$Year[psi$Year==14] <- 2022
  psi$Year[psi$Year==15] <- 2023
  
  psi.df <- left_join(psi,spp.df,by='Species')
  
  #get metadata for grids
  grid.loc$Grid <- grid.loc$GridNumber
  
  #filter to only relevant columns
  cols <- names(grid.loc) %in% c('OID_','BCR','MgmtEntity','MgmtRegion','MgmtDistrict','County','State','GridNumber','gridnumber')
  grid.meta <- grid.loc[!cols]
  
  #psi output merge with location info
  psi.full.df <- left_join(psi.df,grid.meta,by='Grid')
  
  #subset psi output with only the priority species
  psi.subset <- psi.full.df %>%
    filter(code %in% priorityspp$code) 
  
  nspp <- dim(priorityspp)[1]  
  
  for(i in 1:nspp){
    
    sppviz <- psi.subset %>%
      filter(code == priorityspp$code[i])
    
    ##############################################################
    # plot individual species occupancy trends by low, med, high #
    ##############################################################
    
    sppviz$gridtype = NA
    sppviz <- sppviz %>%
      mutate(gridtype = case_when(
        Year==2009 & median<0.33 ~ "low",
        Year==2009 & median>=0.33 & median <0.66 ~ "moderate",
        Year==2009 & median>0.66 ~ "high"
      ))
    
    sppviz <- sppviz %>%
      group_by(Grid) %>%
      mutate(gridtype = gridtype[Year==2009]) %>%
      ungroup()
    
    sppviz$spatialunit <- "Regional"
    
    ############################################
    # plot individual species occupancy trends #
    ############################################
    #GRWA has Coconino NF, Kaibab NF, and Carson NFs
    #PIJA has Carson NF
    
    if(priorityspp$code[i]=='GRWA'){
      #Coconino NF, Kaibab NF, and Carson NFs
      
      carson <- sppviz[sppviz$MgmtUnit=="Carson National Forest",]
      carson$spatialunit <- 'Carson National Forest'
      
      coc <- sppviz[sppviz$MgmtUnit=="Coconino National Forest",]
      coc$spatialunit <- 'Coconino National Forest'
      
      kaibab <- sppviz[sppviz$MgmtUnit=="Kaibab National Forest",]
      kaibab$spatialunit <- 'Kaibab National Forest'
      
      fullsppviz<- rbind(sppviz,carson,coc,kaibab)
      
      colpalgrwa <- c('Carson National Forest'="#3A9AB2",'Kaibab National Forest'="#DCCB4E",'Coconino National Forest'="#E98905",'Regional'='black')

      my_plot_allgrwa = ggplot(data=fullsppviz,
                             aes(x=factor(Year),y=median,fill=factor(spatialunit)))+
        geom_boxplot()+
        facet_grid(factor(gridtype,levels = c("high","moderate","low"))~.)+
        scale_fill_manual(name="Spatial scale",values=colpalgrwa)+
        ylab("Median occupancy")+
        xlab("Year")+
        theme_bw()+
        theme(legend.position='right')
      
      my_plot_allgrwa2 = ggplot(data=fullsppviz[fullsppviz$gridtype=='high',],
                                aes(x=factor(Year),y=median,color=factor(spatialunit),group=factor(spatialunit)))+
        ggdist::stat_pointinterval(position=position_dodge(width=0.7))+
        scale_color_manual(name="Spatial scale",values=colpalgrwa)+
        ylab("Median occupancy")+
        xlab("Year")+
        ylim(0,1)+
        theme_minimal_hgrid()+
        theme(legend.position='right')
      
      combinedtitle <- ggdraw() + draw_label("Grace's warbler occupancy trends and drivers",fontface='bold')
      finalrow <- plot_grid(my_plot_allgrwa2,my_plot_bgrwa,nrow=2,rel_heights=c(0.09,0.1))
      combinedgrid <- plot_grid(combinedtitle,finalrow,nrow=2,rel_heights=c(0.1,1))
      
      filename <- paste("Fig7_GRWA_occ_trends_drivers_v02.jpeg",sep="")
      ggsave(file=here::here("DataOutput","plots",filename),plot = combinedgrid,dpi=600,width=350,height=300,units='mm')
    }
    
    if(priorityspp$code[i]=='PIJA'){
      #just Carson NF
      
      carson <- sppviz[sppviz$MgmtUnit=="Carson National Forest",]
      carson$spatialunit <- 'Carson National Forest'
      
      fullsppviz<- rbind(sppviz,carson)
      
      colpalpija <- c('Carson National Forest'="#3A9AB2",'Regional'='black')
      
        my_plot_allpija = ggplot(data=fullsppviz,
                             aes(x=factor(Year),y=median,fill=factor(spatialunit)))+
        geom_boxplot()+
        facet_grid(factor(gridtype,levels = c("high","moderate","low"))~.)+
        scale_fill_manual(name="Spatial scale",values=colpalpija)+
        ylab("Median occupancy")+
        xlab("Year")+
        theme_bw()+
        theme(legend.position='right')
        
        my_plot_allpija2 = ggplot(data=fullsppviz[fullsppviz$gridtype=='high',],
                                 aes(x=factor(Year),y=median,color=factor(spatialunit),group=factor(spatialunit)))+
          ggdist::stat_pointinterval(position=position_dodge(width=0.7))+
          scale_color_manual(name="Spatial scale",values=colpalpija)+
          ylab("Median occupancy")+
          xlab("Year")+
          ylim(0,1)+
          theme_minimal_hgrid()+
          theme(legend.position='right')

      combinedtitle <- ggdraw() + draw_label("Pinyon jay occupancy trends and drivers",fontface='bold')
      finalrow <- plot_grid(my_plot_allpija2,my_plot_bpija,nrow=2,rel_heights=c(0.09,0.1))
      combinedgrid <- plot_grid(combinedtitle,finalrow,nrow=2,rel_heights=c(0.1,1))
      
      filename <- paste("Fig5_PIJA_occ_trends_drivers_v02.jpeg",sep="")
      ggsave(file=here::here("DataOutput","plots",filename),plot = combinedgrid,dpi=600,width=250,height=300,units='mm')
    }
  }
  
  ########################
  #SR plots for figure 6 #
  ########################
  
  gridnames <- dimnames(wrangled.data$y)[[2]]
  gridnumber <- seq(1,length(gridnames))
  yearnames <- dimnames(wrangled.data$y)[[3]]
  
  #get dominant veg types and number of veg types to use in data viz
  habitat.classify(wrangled.data.notstd)
  
  site.cov <- data.frame(wrangled.data.notstd$occ.covs["noise.notstd"],
                         wrangled.data.notstd$occ.covs["road.notstd"],
                         wrangled.data.notstd$occ.covs["elev.notstd"],
                         wrangled.data.notstd$occ.covs["lat.notstd"],
                         wrangled.data.notstd$occ.covs["avgFACTSladdercanopy.notstd"],
                         wrangled.data.notstd$occ.covs["avgFACTSsurface.notstd"],
                         wrangled.data.notstd$occ.covs["inPL"],
                         wrangled.data.notstd$occ.covs["avgwildfiresev.notstd"],
                         wrangled.data.notstd$occ.covs["avgrxsev.notstd"],
                         wrangled.data.notstd$occ.covs["avgrxsize.notstd"],
                         wrangled.data.notstd$occ.covs["wildfire"],
                         wrangled.data.notstd$occ.covs["wfhist"],
                         wrangled.data.notstd$occ.covs["site"])
  
  site.cov[is.na(site.cov)] <- NA
  
  cov.SR.df <- data.frame(gridnames,gridnumber,site.cov,veg.types)
  cov2.SR.df <- left_join(cov.SR.df,grid.loc, by='gridnumber')
  cov2.SR.df$Grid <- cov2.SR.df$gridnumber
  
  #now merge with SR results
  SR$Grid <- as.numeric(SR$Grid)
  SR$Year <- as.numeric(SR$Year)
  SR.df <- left_join(SR,cov2.SR.df, by='Grid')
  
  #-------------------------
  # (part a) veg type by ntypes of veg
  #-------------------------
  
  clean.data <- SR.df[!is.na(SR.df$dom.veg),]
  
  new_labels_SR <- c("madrean oak"= "Madrean oak",
                  "mixed conifer"= "Mixed conifer",
                  "pinyon juniper"="Pinyon juniper",
                  "ponderosa pine"="Ponderosa pine",
                  "spruce fir"="Spruce-fir")

  my_plot_SRa = ggplot(data=clean.data,
                   aes(y=median,x=ntypes,group=ntypes))+
    geom_jitter(aes(y=median, x=ntypes),size=1.1,alpha=0.3,shape=21,color='black',fill='gray')+
    geom_boxplot(alpha=0.7,fill="#3A9AB2")+
    facet_wrap(~dom.veg,labeller = labeller(dom.veg = new_labels_SR))+
    ylab('Species richness median')+
    xlab('Number of vegetation types per grid')+
    ylim(0,50)+
    theme_bw()+
    theme(legend.position = 'none',axis.text=element_text(size=16),axis.title=element_text(size=16),
          strip.text=element_text(size=16))

  #-----------------------------------------
  # (part b) veg type and rx severity and wf severity
  #-----------------------------------------

  clean.data2 <- clean.data[clean.data$dom.veg!='spruce fir',]
  
  new_labels_SR2 <- c("madrean oak"= "Madrean oak",
                     "mixed conifer"= "Mixed conifer",
                     "pinyon juniper"="Pinyon juniper",
                     "ponderosa pine"="Ponderosa pine")
  
  clean.data2 <- clean.data2[!is.na(clean.data2$avgrxsev.notstd),]
  clean.data2 <- clean.data2[!is.na(clean.data2$avgwildfiresev.notstd),]
  
  my_plot_SRb = ggplot(data=clean.data2)+
    geom_jitter(aes(y=median, x=avgwildfiresev.notstd,color= "Wildfire"),alpha=0.4,size=1.8,width=0.05)+
    geom_jitter(aes(y=median, x=avgrxsev.notstd,,color="Prescribed fire"),alpha=0.4,size=1.8,shape=17,width=0.05)+
    facet_wrap(~dom.veg)+
    ylim(0,50)+
    ylab('Species richness median')+
    xlab("Fire severity")+
    facet_wrap(~dom.veg,labeller = labeller(dom.veg = new_labels_SR2))+
    scale_color_manual(name="Fire type",
                       breaks=c("Prescribed fire","Wildfire"),
                       values=c("Prescribed fire"="#E98905","Wildfire"="black"))+
    theme_bw()+
    theme(legend.position = 'bottom',axis.text=element_text(size=16),axis.title=element_text(size=16),
          legend.title=element_text(size=16),legend.text=element_text(size=16),strip.text=element_text(size=16))
  
  combinedgrid <- plot_grid(my_plot_SRa,my_plot_SRb,nrow=2,rel_heights=c(0.5,0.5))
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_Fig6_SR_v03",".jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = combinedgrid,dpi=600,width=300,height=450,units='mm')
  
  ################################################
  #SR and functional richness plots for figure 8 #
  ################################################
  
  # Load data ---------------------------------------------------------------
  
  #conifer richness summary data
  con <- readRDS(here('DataOutput','fn_r','multiregion_fn_richness','data',
                      '02_computing_cluster_outputs',
                      'R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_sum.rds')) %>%
    rename(mean_con = mean,
           sd_con = sd,
           median_con = median,
           lci_con = lci,
           uci_con = uci)
  
  covs <- readRDS(here('DataOutput','fn_r','multiregion_fn_richness','data',
                       '00_covariate_data',
                       'R3_4FRI_EnchantedCircle_Prescott_All_Grid_Cov_wKey.RDS'))
  
  covs2 <- read.csv(here('DataOutput','fn_r','multiregion_fn_richness','data',
                         '00_covariate_data','habitat.cov.subset.csv'))
  
  #how many total possible groups?? 
  fn_groups <- read.csv(here('DataOutput','fn_r','multiregion_fn_richness','data',
                             '01_functional_groups',
                             'R3_conifer_functional_groups.csv'))
  
  richness <- readRDS(here('DataOutput','fn_r','multiregion_fn_richness','data',
                           '02_computing_cluster_outputs',
                           'R3_4FRI_EnchantedCircle_Prescott_richnesssum.RDS')) %>%
    rename(median_rich = median,
           uci_rich = uci,
           lci_rich = lci,
           mean_rich = mean,
           sd_rich = sd)
  
  # Function to combine and plot --------------------------------------------
  
  veg_types <- covs2 %>%
    dplyr::select(gridnumber, dom.veg)
  
  covs3 <- covs %>%
    mutate(Grid = as.numeric(Grid)) %>%
    left_join(veg_types, by = c("Grid" = "gridnumber")) %>%
    mutate(Grid = as.character(Grid)) 
  
  
  all_dat <- covs3 %>%
    left_join(con, by = c("Grid", "Year")) %>%
    left_join(richness, by =c("Grid", "Year")) %>%
    filter(!is.na(dom.veg))
  
  # Select veg types with lots of data --------------------------------------
  
  some_dat <- all_dat %>%
    filter(dom.veg %in% c("pinyon juniper", "ponderosa pine"))
  
  # Look at correlation -----------------------------------------------------
  
  pj <- some_dat %>%
    filter(dom.veg == "pinyon juniper")
  
  mod1 <- lm(mean_con ~ CanCov_1000_mean,
             data = pj,
             family = "poisson")
  
  mod1gam <- gam(mean_con ~ s(CanCov_1000_mean),
                 #family = poisson,
                 data = pj)
  
  mod2 <- glm(mean_rich ~ CanCov_1000_mean,
              data = pj#,
              #family = "poisson"
  )
  
  summary(mod1gam)
  plot(mod1gam)
  summary(mod1)
  summary(mod2)
  
  cor(pj$mean_con, pj$mean_rich)
  
  pipo <- some_dat %>%
    filter(dom.veg == "ponderosa pine")
  
  mod3 <- glm(mean_con ~ CanCov_1000_mean,
              data = pipo#,
              #family = "poisson"
  )
  
  mod4 <- glm(mean_rich ~ CanCov_1000_mean,
              data = pipo#,
              #family = "poisson"
  )
  
  summary(mod3)
  
  summary(mod4)
  
  cor(pipo$mean_con, pipo$mean_rich)
  
  # Plot fn and sp richness -------------------------------------------------
  
  plot1 <- ggplot(some_dat) +
    geom_pointrange(aes(x = CanCov_1000_mean, 
                        y = mean_con,
                        ymin = mean_con-sd_con,
                        ymax = mean_con+sd_con),
                    alpha = 0.2) +
    facet_grid(dom.veg~., scales = "free")
  
  plot2 <- ggplot(some_dat) +
    geom_pointrange(aes(x = CanCov_1000_mean, 
                        y = mean_rich,
                        ymin = mean_rich-sd_rich,
                        ymax = mean_rich+sd_rich),
                    alpha = 0.2) +
    facet_grid(dom.veg ~., scales = "free")
  
  plot1 + plot2
  
  
  # Plot each ---------------------------------------------------------------
  
  plota <- some_dat %>%
    filter(dom.veg == "pinyon juniper") %>%
    ggplot() +
    xlim(0,62)+
    ylim(0,4.5)+
    geom_pointrange(aes(x = CanCov_1000_mean, 
                        y = mean_con,
                        ymin = mean_con-sd_con,
                        ymax = mean_con+sd_con),
                    alpha = 0.1) +
    geom_smooth(aes(x = CanCov_1000_mean,
                    y = mean_con),
                se = F,
                color  = "#3A9AB2",
                linewidth = 1.5) +
    labs(x = "",
         y = "Functional group richness ")+
    theme_minimal()+
    theme(axis.text=element_text(size=16),axis.title=element_text(size=16))
  
  summary(mod2)
  plotb <- some_dat %>%
    filter(dom.veg == "pinyon juniper") %>%
    ggplot() +
    xlim(0,62)+
    geom_pointrange(aes(x = CanCov_1000_mean, 
                        y = mean_rich,
                        ymin = mean_rich-sd_rich,
                        ymax = mean_rich+sd_rich),
                    alpha = 0.1) +
    geom_abline(slope = 0.09571,
                intercept = 17.07420,
                linewidth = 1.5,
                color = "#3A9AB2")+
    scale_y_continuous(name = "Species richness", limits=c(0,50),
                       sec.axis = sec_axis(~., name = "Pinyon-juniper",label=NULL) # Secondary axis title
    ) +
    labs(x = "") +
    theme_minimal()+
    theme(axis.text=element_text(size=16),axis.title=element_text(size=16),
      # Customize the appearance of the right axis title
      axis.title.y.right = element_text(
        angle = 270,      # Keep text vertical
        vjust = 0.5,     # Center vertically
        hjust = 0.5      # Center horizontally relative to axis
      )
    )
  
  summary(mod3)
  plotc <- some_dat %>%
    filter(dom.veg == "ponderosa pine") %>%
    ggplot() +
    xlim(0,62)+
    ylim(0,4.5)+
    geom_pointrange(aes(x = CanCov_1000_mean, 
                        y = mean_con,
                        ymin = mean_con-sd_con,
                        ymax = mean_con+sd_con),
                    alpha = 0.1) +
    labs(x = "",
         y = "Functional group richness")+
    theme_minimal()+
    theme(axis.text=element_text(size=16),axis.title=element_text(size=16))
  
  summary(mod4)
  plotd <- some_dat %>%
    filter(dom.veg == "ponderosa pine") %>%
    ggplot() +
    xlim(0,62)+
    geom_pointrange(aes(x = CanCov_1000_mean, 
                        y = mean_rich,
                        ymin = mean_rich-sd_rich,
                        ymax = mean_rich+sd_rich),
                    alpha = 0.1) +
    geom_abline(slope = 0.085807,
                intercept = 18.099345,
                linewidth = 1.5,
                color = "#3A9AB2")+
    scale_y_continuous(name = "Species richness", limits=c(0,50),
                       sec.axis = sec_axis(~., name = "Ponderosa pine",label=NULL) # Secondary axis title
    ) +
    labs(x = "") +
    theme_minimal()+
    theme(axis.text=element_text(size=16),axis.title=element_text(size=16),
      # Customize the appearance of the right axis title
      axis.title.y.right = element_text(
        angle = 270,      # Keep text vertical
        vjust = 0.5,     # Center vertically
        hjust = 0.5      # Center horizontally relative to axis
      )
    )
  
  #plota + plotb + plotc + plotd
  
  firstrow <- plot_grid(plota,plotb,ncol=2,rel_heights=c(0.1,0.1))
  finalrow <- plot_grid(plotc,plotd,ncol=2,rel_heights=c(0.1,0.1))
  combinedtitle <- ggdraw() + draw_label("Canopy cover")
  combinedgrid <- plot_grid(firstrow,finalrow,combinedtitle,nrow=3,rel_heights=c(1,1,0.1))
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_Fig8_frich_v02",".jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = combinedgrid,dpi=600,width=400,height=400,units='mm')
  
  ##########################
  #MANUSCRIPT BOX FIGURE 1 #
  ##########################
  my_plot = ggplot(data=SR.year.df[SR.year.df$PriorityLandscape=='FourFRI' & SR.year.df$inPL.x==1 & is.na(SR.year.df$dom.veg)==FALSE,],
                   aes(x=factor(trt.flat),y=median,color=factor(trt.flat),fill=factor(aftertrt.flat)))+
    geom_jitter(aes(x=factor(trt.flat),y=median),alpha=0.6,size=0.75,width=0.3,na.rm=TRUE)+
    geom_boxplot(aes(x=factor(trt.flat),y=median),alpha=0.8,width=0.8, na.rm=TRUE)+
    labs(title="Species richness with treatment and dominant vegetation type across the 4FRI Priority Landscape")+
    scale_x_discrete(label=xlabels)+
    xlab("Grid type")+
    ylab("SR median")+
    facet_wrap(.~dom.veg.flat)+
    scale_fill_manual(name="Treatment indicator",labels=c('Before','After'),values=c(
      "#BBCCEE",
      "#222255"))+
    scale_color_manual(values=c(
      "gray40",
      "black"),guide='none')+
    theme_bw()+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_SR_trt_veg_BACI.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=250,height=210,units='mm')
  
  #########################
  #MANUSCRIPT BOX FIGURE 2#
  #########################
  titlename <- paste("Species richness distribution of canopy cover with treatment across the 4FRI Priority Landscape",sep="")
  plotlabel <- c('0'='Control','1'='Impact','pinyon juniper'='pinyon juniper','ponderosa pine'='ponderosa pine')
  
  my_plot = ggplot(data=SR.year.df[SR.year.df$PriorityLandscape=='FourFRI' & SR.year.df$inPL.x==1 & is.na(SR.year.df$dom.veg)==FALSE & SR.year.df$dom.veg!='madrean oak' & SR.year.df$dom.veg!='mixed conifer',],
                   aes(y=median,x=.data[["cancov.flat"]],fill=factor(aftertrt.flat)))+
    geom_jitter(aes(y=median,x=.data[["cancov.flat"]]),alpha=0.4,size=0.75,shape=21)+
    labs(title=titlename)+
    facet_grid(dom.veg.flat~trt.flat,labeller = as_labeller(plotlabel))+
    ylab("SR median")+
    xlab("Canopy cover")+
    scale_fill_manual(name="Treatment indicator",labels=c('Before','After'),values=c(
      "#BBCCEE",
      "#222255"))+
    theme_bw()+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_SR_noyear_canopycov_trt.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=250,height=210,units='mm')  
}

