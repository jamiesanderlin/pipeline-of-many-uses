#author: Jamie Sanderlin
#date: 4/10/2025

#purpose: this script uses wrangled IMBCR bird and veg data for multi-species occupancy models
#         for multiple seasons using spOccupancy. it also runs the model

###################
# load packages  #
###################
library(spOccupancy)
library(coda)
library(dplyr)
library(mcmcplots)
library(magrittr)
library(MCMCvis)


# Load outputs ------------------------------------------------------------

chain1 <- readRDS(file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_chain1_samples.rds')

chain2 <- readRDS(file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_chain2_samples.rds')

chain3 <- readRDS(file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_chain3_samples.rds')

# Get summaries for species-level alphas and betas -----------------------------------

# Combine chains ----------------------------------------------------------

beta1 <- as.data.frame(chain1$beta.samples)
beta2 <- as.data.frame(chain2$beta.samples)
beta3 <- as.data.frame(chain3$beta.samples)

beta_mcmc <- mcmc.list(beta1, beta2, beta3)

alpha1 <- as.data.frame(chain1$alpha.samples)
alpha2 <- as.data.frame(chain2$alpha.samples)
alpha3 <- as.data.frame(chain3$alpha.samples)

alpha_mcmc <- mcmc.list(alpha1, alpha2, alpha3)

# Get summaries -----------------------------------------------------------

#occupancy beta estimates for species
beta.out <- MCMCsummary(beta_mcmc)

saveRDS(beta.out, file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_betasummary.rds')

#detection alpha estimates for species
alpha.out <- MCMCsummary(alpha_mcmc)

saveRDS(alpha.out, file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_alphasummary.rds')
