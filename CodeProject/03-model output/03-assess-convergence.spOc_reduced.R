#author: Ana Miller-ter Kuile
#date: 5/21/2025

#purpose: this script looks at the convergence by parameters
#for the multi-region model

# Load packages -----------------------------------------------------------

package.list <- c("tidyverse", 'here' #general packages
)

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

#theme_set(theme_classic())

# Load Rhat ---------------------------------------------------------------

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

commoutname <- paste(regionname[[1]],"_",landtemp,"_Rhat_community_full.rds",sep="")
comm <- readRDS(here("DataOutput",commoutname))

spoutname <- paste(regionname[[1]],"_",landtemp,"_Rhat_species_full.rds",sep="")
sp <- readRDS(here("DataOutput", spoutname))

# Pull out Rhats ----------------------------------------------------------

# Community ---------------------------------------------------------------

comm_rhat <- as.data.frame(comm$psrf)

comm_rhat %>%
  rename(rhat = 'Point est.') %>%
  mutate(cutoff = case_when(rhat <= 1.2 ~ "below",
                            rhat > 1.2 ~ "above",
                            TRUE ~ NA_character_)) %>%
  group_by(cutoff) %>%
  tally() %>%
  ungroup() %>%
  pivot_wider(names_from = cutoff,
              values_from = n) %>%
  summarise(perc_converged = below/(above+below))

#which ones?
comm_over <- comm_rhat %>%
   filter(`Point est.` > 1.2) %>%
  rownames_to_column(var = "parm")

sp_rhat <- as.data.frame(sp$psrf)

sp_rhat %>%
  rename(rhat = 'Point est.') %>%
  mutate(cutoff = case_when(rhat <= 1.2 ~ "below",
                            rhat > 1.2 ~ "above",
                            TRUE ~ NA_character_)) %>%
  group_by(cutoff) %>%
  tally() %>%
  ungroup() %>%
  pivot_wider(names_from = cutoff,
              values_from = n) %>%
  summarise(perc_converged = below/(above+below))

sp_over <-  sp_rhat %>%
  filter(`Point est.` > 1.2) %>%
  rownames_to_column(var = "parm")

# Rhat Function -----------------------------------------------------------

# Graph RHat per parameter ------------------------------------------------

rhat_graph_fun <- function(list){
  
  #this creates a dtaaframe out of the Rhat values from the model
  df <- data.frame(id = names(list),
                   Rhat = unlist(lapply(list, paste, collapse = ","))) %>%
    #splits Rhat by , when that list element had more than one value
    mutate(Rhat = str_split(Rhat, ",")) %>%
    #unnests - so makes each Rhat a new row in the df
    unnest(c(Rhat)) %>%
    #make sure Rhat is a numeric
    mutate(Rhat = as.numeric(Rhat)) 
  
  #plot histogram and make sure all below 1.1
  plot <- ggplot(df, aes(x = Rhat)) +
    geom_histogram() +
    geom_vline(xintercept = 1.1, linetype = 2) +
    theme_bw() +
    scale_y_sqrt() +
    #this is facetted by the parameter ID so you
    # can find problematic parameters
    facet_wrap(~ id)
  
  return(plot)
}


# Run on list -------------------------------------------------------------

rhat_graph_fun(list = mod_rhat)
