#author: Ana Miller-ter Kuile
#date: 5/21/2025

#purpose: this script looks at the convergence by parameters
#for the multi-region model

###################
# load packages  #
###################
library(spOccupancy)
library(coda)
library(dplyr)
library(mcmcplots)
library(magrittr)


# Load outputs ------------------------------------------------------------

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

chain1name <- paste(regionname[[1]],"_",landtemp,"_chain1_samples.rds",sep="")
chain1 <- readRDS(file=here::here("DataOutput",chain1name))

chain2name <- paste(regionname[[1]],"_",landtemp,"_chain2_samples.rds",sep="")
chain2 <- readRDS(file=here::here("DataOutput",chain2name))

chain3name <- paste(regionname[[1]],"_",landtemp,"_chain3_samples.rds",sep="")
chain3 <- readRDS(file=here::here("DataOutput",chain3name))

# Get Rhat for all samples ------------------------------------------------

# Community level parameters ----------------------------------------------

chain1_comm <- as.data.frame(chain1$beta.comm.samples) %>%
  bind_cols(as.data.frame(chain1$alpha.comm.samples)) %>%
  # bind_cols(as.data.frame(chain1$tau.sq.beta.samples)) %>%
  # bind_cols(as.data.frame(chain1$tau.sq.alpha.samples)) %>%
  # bind_cols(as.data.frame(chain1$beta.samples)) %>%
  # bind_cols(as.data.frame(chain1$alpha.samples)) %>%
  # bind_cols(as.data.frame(chain1$sigma.sq.p.samples)) %>%
  # bind_cols(as.data.frame(chain1$alpha.star.samples)) %>%
  # bind_cols(as.data.frame(chain1$sigma.sq.psi.samples)) %>%
  # bind_cols(as.data.frame(chain1$beta.star.samples))  %>%
  as.mcmc()

chain2_comm <- as.data.frame(chain2$beta.comm.samples) %>%
  bind_cols(as.data.frame(chain2$alpha.comm.samples)) %>%
  # bind_cols(as.data.frame(chain2$tau.sq.beta.samples)) %>%
  # bind_cols(as.data.frame(chain2$tau.sq.alpha.samples)) %>%
  # bind_cols(as.data.frame(chain2$beta.samples)) %>%
  # bind_cols(as.data.frame(chain2$alpha.samples)) %>%
  # bind_cols(as.data.frame(chain2$sigma.sq.p.samples)) %>%
  # bind_cols(as.data.frame(chain2$alpha.star.samples)) %>%
  # bind_cols(as.data.frame(chain2$sigma.sq.psi.samples)) %>%
  # bind_cols(as.data.frame(chain2$beta.star.samples)) %>%
  as.mcmc()

chain3_comm <- as.data.frame(chain3$beta.comm.samples) %>%
  bind_cols(as.data.frame(chain3$alpha.comm.samples)) %>%
  # bind_cols(as.data.frame(chain3$tau.sq.beta.samples)) %>%
  # bind_cols(as.data.frame(chain3$tau.sq.alpha.samples)) %>%
  # bind_cols(as.data.frame(chain3$beta.samples)) %>%
  # bind_cols(as.data.frame(chain3$alpha.samples)) %>%
  # bind_cols(as.data.frame(chain3$sigma.sq.p.samples)) %>%
  # bind_cols(as.data.frame(chain3$alpha.star.samples)) %>%
  # bind_cols(as.data.frame(chain3$sigma.sq.psi.samples)) %>%
  # bind_cols(as.data.frame(chain3$beta.star.samples)) %>%
  as.mcmc()

mcmc_comm <- mcmc.list(chain1_comm, chain2_comm, chain3_comm)

Rhat_comm <- gelman.diag(mcmc_comm, multivariate= F)

commoutname <- paste(regionname[[1]],"_",landtemp,"_Rhat_community_full.rds",sep="")
saveRDS(Rhat_comm, file=here::here("DataOutput",commoutname))

# Species -----------------------------------------------------------------


chain1_sp <- as.data.frame(chain1$beta.samples) %>%
  # bind_cols(as.data.frame(chain1$alpha.comm.samples)) %>%
  # bind_cols(as.data.frame(chain1$tau.sq.beta.samples)) %>%
  # bind_cols(as.data.frame(chain1$tau.sq.alpha.samples)) %>%
  bind_cols(as.data.frame(chain1$alpha.samples)) %>%
  # bind_cols(as.data.frame(chain1$sigma.sq.p.samples)) %>%
  # bind_cols(as.data.frame(chain1$alpha.star.samples)) %>%
  # bind_cols(as.data.frame(chain1$sigma.sq.psi.samples)) %>%
  # bind_cols(as.data.frame(chain1$beta.star.samples))  %>%
  as.mcmc()

chain2_sp <- as.data.frame(chain2$beta.samples) %>%
  # bind_cols(as.data.frame(chain2$alpha.comm.samples)) %>%
  # bind_cols(as.data.frame(chain2$tau.sq.beta.samples)) %>%
  # bind_cols(as.data.frame(chain2$tau.sq.alpha.samples)) %>%
  bind_cols(as.data.frame(chain2$alpha.samples)) %>%
  # bind_cols(as.data.frame(chain2$sigma.sq.p.samples)) %>%
  # bind_cols(as.data.frame(chain2$alpha.star.samples)) %>%
  # bind_cols(as.data.frame(chain2$sigma.sq.psi.samples)) %>%
  # bind_cols(as.data.frame(chain2$beta.star.samples)) %>%
  as.mcmc()

chain3_sp <- as.data.frame(chain3$beta.samples) %>%
  # bind_cols(as.data.frame(chain3$alpha.comm.samples)) %>%
  # bind_cols(as.data.frame(chain3$tau.sq.beta.samples)) %>%
  # bind_cols(as.data.frame(chain3$tau.sq.alpha.samples)) %>%
  bind_cols(as.data.frame(chain3$alpha.samples)) %>%
  # bind_cols(as.data.frame(chain3$sigma.sq.p.samples)) %>%
  # bind_cols(as.data.frame(chain3$alpha.star.samples)) %>%
  # bind_cols(as.data.frame(chain3$sigma.sq.psi.samples)) %>%
  # bind_cols(as.data.frame(chain3$beta.star.samples)) %>%
  as.mcmc()

mcmc_sp <- mcmc.list(chain1_sp, chain2_sp, chain3_sp)

Rhat_sp <- gelman.diag(mcmc_sp, multivariate= F)

spoutname <- paste(regionname[[1]],"_",landtemp,"_Rhat_species_full.rds",sep="")
saveRDS(Rhat_sp, file=here::here("DataOutput",spoutname))


# MCMC plots --------------------------------------------------------------

#mcmcplot(mcmc_comm,
#         dir = '/scratch/atm234/multiregion_birds/Region3/outputs/mcmcplots/run1_comm_full')

#mcmcplot(mcmc_sp,
#         dir = '/scratch/atm234/multiregion_birds/Region3/outputs/mcmcplots/run1_sp_full')
