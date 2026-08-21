# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 05/22/2025

# Code purpose: plot covariates to help with understanding covariate distribution

#################################### Intro #####################################

# Name: plot.cov
# Description:  function to plot covariates

################################# Arguments ####################################
# wrangled.data:
#       list of y, occ.covs, and det.covs (standardized) from wrangling step

# grid.loc:
#       dataframe containing grid location information

# site.cov:
#       dataframe containing all site covariates (constant over time) to plot
#       includes covariates not standardized for elevation, latitude, inPL,
#       average wildfire severity, average prescribed fire severity, wildfire
#       wildfire history and site number

# sitecovnames:
#       list of names to be used in plotting for the covariates

# trthist.prop.df:
#       dataframe of treatment history proportions of mechanical, prescribed, or both

# trt.prop.df:
#       dataframe of treatment during study with proportions of mechanical, prescribed or both

# veg.types:
#       dataframe of dominant vegetation type and number of vegetation types (size number of grids)

# landname:
#       vector of landscape names used for plotting

################################## Output ######################################

# outputs plots of covariates 

################################################################################

plot.cov <- function(wrangled.data,grid.loc,site.cov,sitecovnames,trthist.prop.df,trt.prop.df,veg.types,landname){
 
  #extract wrangled data of occupancy covariates to merge with location info
  gridnames <- dimnames(wrangled.data$y)[[2]]
  gridnumber <- seq(1,length(gridnames))

  #################################
  # for covariates with just site #
  #################################
  cov.df <- data.frame(gridnames,gridnumber,site.cov,trt.df,veg.types)
  cov2.df <- left_join(cov.df,grid.loc, by='gridnumber')
  
  ################
  # SI Figure 5a #
  ################
  #treatment history before the study
  my_plot = ggplot(data=cov2.df,
         aes(x=factor(inPL.x),fill=factor(trthist)))+
    geom_bar()+
    labs(title="Number of grids with treatment before the study")+
    facet_grid(.~PriorityLandscape)+
    xlab("Indicator of grid in priority landscape")+
    theme_bw()+
    scale_fill_manual(name="treatment before the study",labels=c('no','yes'),values=c(
      "#BBCCEE",
      "#222255"))+
      theme(legend.position = 'bottom')
    
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_trthist_SI_Fig5a.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=180,height=110,units='mm')
  
  ################
  # SI Figure 5b #
  ################
  #treatment during the study
  my_plot = ggplot(data=cov2.df,
                   aes(x=factor(inPL.x),fill=factor(trt)))+
    geom_bar()+
    labs(title="Number of grids with treatment during the study")+
    facet_grid(.~PriorityLandscape)+
    xlab("Indicator of grid in priority landscape")+
    theme_bw()+
    scale_fill_manual(name="treatment during the study",labels=c('no','yes'),values=c(
      "#BBCCEE",
      "#222255"))+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_trt_SI_Fig5b.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=180,height=110,units='mm')
  
  ################
  # SI Figure 5c #
  ################
  #trt during the study by veg types (just 4FRI)
  my_plot = ggplot(data=cov2.df[cov2.df$PriorityLandscape=='FourFRI',],
                   aes(x=factor(inPL.x),fill=factor(trt)))+
    geom_bar()+
    labs(title="Number of 4FRI grids with treatment by dominant vegetation type during the study")+
    xlab("Indicator of grid in priority landscape")+
    facet_grid(.~dom.veg)+
    theme_bw()+
    scale_fill_manual(name="treatment during the study",labels=c('no','yes'),values=c(
      "#BBCCEE",
      "#222255"))+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_covariate_trt_vegtype_SI_Fig5c.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=250,height=110,units='mm')
  
  ################
  # SI Figure 6a #
  ################
  #proportion types with treatment history
  trthist.prop.df$trthist.type = factor(trthist.prop.df$trthist.type,levels=c(
    "Both mechanical and prescribed fire",
    "Prescribed fire only",
    "Mechanical only"))
  
  my_plot = ggplot(data=trthist.prop.df,aes(y=prop.trthist.all,x=trthist.type,fill=trthist.type))+
    geom_bar(stat='identity')+
    xlab("Treatment type")+
    ylab("Percent of treatments")+
    ylim(0,101)+
    labs(title="Most grids with treatment before the study had only mechanical treatments")+
    scale_fill_manual(values=c("gray",
                               "gray",
                               "#BBCCEE"))+
    guides(fill='none')+
    coord_flip()+
    theme_minimal()
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_trthist_types_SI_Fig6a.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=250,height=110,units='mm')
  
  ################
  # SI Figure 6b #
  ################
  #proportion types with treatment during the study
  trt.prop.df$trt.type = factor(trt.prop.df$trt.type,levels=c(
    "Prescribed fire only",
    "Both mechanical and prescribed fire",
    "Mechanical only"))
  
  my_plot = ggplot(data=trt.prop.df,aes(y=prop.trt.all,x=trt.type,fill=trt.type))+
    geom_bar(stat='identity')+
    xlab("Treatment type")+
    ylab("Percent of treatments")+
    ylim(0,101)+
    labs(title="Most grids with treatment during the study had only mechanical treatments
         or both mechanical treatments and prescribed fire")+
    scale_fill_manual(values=c("gray",
                               "#BBCCEE",
                               "#BBCCEE"))+
    guides(fill='none')+
    coord_flip()+
    theme_minimal()
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_trt_types_SI_Fig6b.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=250,height=110,units='mm')
  
  ################
  # SI Figure 7b #
  ################
  #wildfire during the study
  my_plot = ggplot(data=cov2.df,
                   aes(x=factor(inPL.x),fill=factor(wildfire)))+
    geom_bar()+
    labs(title="Number of grids with wildfire during the study")+
    facet_grid(.~PriorityLandscape)+
    xlab("Indicator of grid in priority landscape")+
    theme_bw()+
    scale_fill_manual(name="wildfire during the study",labels=c('no','yes'),values=c(
      "#BBCCEE",
      "#222255"))+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_wildfire_SI_Fig7b.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=180,height=110,units='mm')
  
  ################
  # SI Figure 7a #
  ################
  #wildfire before the study
  my_plot = ggplot(data=cov2.df,
                   aes(x=factor(inPL.x),fill=factor(wfhist)))+
    geom_bar()+
    labs(title="Number of grids with wildfire before the study")+
    facet_grid(.~PriorityLandscape)+
    xlab("Indicator of grid in priority landscape")+
    theme_bw()+
    scale_fill_manual(name="wildfire before the study",labels=c('no','yes'),values=c(
      "#BBCCEE",
      "#222255"))+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_wfhist_SI_Fig7a.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=180,height=110,units='mm')

  ################
  # SI Figure 3 #
  ################
  my_plot = ggplot(data=cov2.df,
         aes(y=Grid_Lat_NAD83,x=elev.notstd,group=factor(inPL.x),color=factor(inPL.x)))+
    geom_point(alpha=0.6,size=2)+
    facet_grid(.~PriorityLandscape)+
    labs(title="Distribution of latitude and elevation across Region 3 priority landscapes")+
    ylab('Latitude')+
    xlab('Elevation (m)')+
    scale_color_manual(name="Indicator of grid in priority landscape",labels=c('no','yes'),values=c(
      "#BBCCEE",
      "#222255"))+
    theme_bw()+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_latelev_SI_Fig3.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=200,height=110,units='mm')
  
  ################
  # SI Figure 4 #
  ################
  #veg types and number of vegtypes per grid (all priority landscapes)
  data.subset <- cov2.df %>%
    select(PriorityLandscape,dom.veg,ntypes)
  
  clean.data <- na.omit(data.subset)
  
  pal <- wes_palette("Cavalcanti1",5,type='continuous')
  
  my_plot = ggplot(data=clean.data,
                   aes(x=ntypes,fill=factor(dom.veg)))+
    geom_bar()+
    xlab("Number of vegetation types per grid")+
    facet_wrap(~dom.veg)+
    theme_bw()+
    scale_fill_manual(guide = 'none',values=pal)+
    theme(legend.position = 'bottom')
  
  filename <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_covariate_ntype_vegtype_SI_Fig4.jpeg",sep="")
  ggsave(file=here::here("DataOutput","plots",filename),plot = my_plot,dpi=600,width=250,height=110,units='mm')

}