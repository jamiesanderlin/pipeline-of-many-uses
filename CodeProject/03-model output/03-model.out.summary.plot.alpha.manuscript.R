# Data wrangle
# RMRS 
# Author: Jamie Sanderlin
# Date: 09/26/2025

# Code purpose: plot all alpha summary plots of species by covariate 

#################################### Intro #####################################

# Name: plot.alpha
# Description:  function to plot alpha summaries for all species random
#               effects for detection covariates

################################# Arguments ####################################
# alpha:
#       description

# parameterlist:
#       dataframe of all covariates to plot

# parameternames:
#       list of names to be used in plotting 

# landname:
#       vector of landscape names used for plotting

################################## Output ######################################

# outputs plots of alpha summaries by species for detection covariates

################################################################################

plot.alpha <- function(alpha,parameterlist,parameternames,landname){
  
  allparameter <- c()
  allpropnames <- c()
  allpropvalues <- c()
  
  allparameter.div <- c()
  alldivnames <- c()
  alldivvalues <- c()
  
  for(i in 1:length(parameterlist)){
    alpha.parameter <- alpha[grep(parameterlist[i], rownames(alpha)),]
  
    alpha.parameter$lbci <- alpha.parameter$'2.5%'
    alpha.parameter$ubci <- alpha.parameter$'97.5%'
    parameter.pos <- alpha.parameter %>%
      filter(lbci > 0.0)
    parameter.neg <- alpha.parameter %>%
      filter(ubci < 0.0)
    
    ##################################################
    
    n.parameter.pos <- dim(parameter.pos)[1]
    n.parameter.neg <- dim(parameter.neg)[1]
    n.parameter.neg.value <- -1*n.parameter.neg
    n.parameter.zero <- (dim(alpha.parameter)[1])-n.parameter.pos-n.parameter.neg
    n.species <- dim(alpha.parameter)[1]
  
    prop.pos <- n.parameter.pos/n.species
    prop.neg <- n.parameter.neg/n.species
    prop.zero <- (n.species-n.parameter.pos-n.parameter.neg)/n.species
  
    prop.names <- c('positive','no response','negative')
    prop.values <- c(prop.pos,prop.zero,prop.neg)
    parameter <- rep(parameternames[i],3)
  
    allparameter <- c(allparameter,parameter)
    allpropnames <- c(allpropnames,prop.names)
    allpropvalues <- c(allpropvalues,prop.values)
    
    div.names <- c('positive','negative')
    div.values <- c(n.parameter.pos,n.parameter.neg.value)
    parameter.div <- rep(parameternames[i],2)
    
    allparameter.div <- c(allparameter.div,parameter.div)
    alldivnames <- c(alldivnames,div.names)
    alldivvalues <- c(alldivvalues,div.values)
  }
  
  parameter.alpha.plot <- data.frame(allparameter,allpropnames,allpropvalues)
  
  parameter.alpha.plot.div <- data.frame(allparameter.div,alldivnames,alldivvalues)
  
  my_plot2 = ggplot(data=parameter.alpha.plot.div,aes(x=factor(allparameter.div), y=alldivvalues,fill=forcats::fct(alldivnames)))+
    geom_bar(stat='identity')+
    labs(title="Number of species with significant responses")+
    xlab("Covariate")+
    ylab("Number of species")+
    scale_fill_manual(name="Response",guide = guide_legend(reverse =TRUE),values=c(
      "#BBCCEE",
      "#222255"
    ))+
    coord_flip()+
    theme_minimal()+
    theme(legend.position = "bottom")
  
  filename2 <- paste(landname[[1]],"_",landname[[2]],"_",landname[[3]],"_alphas_nspecies_SI_Fig2.jpeg",sep="")
  
  ggsave(file=here::here("DataOutput","plots",filename2),plot = my_plot2,dpi=600,width=180,height=110,units='mm')
  
}