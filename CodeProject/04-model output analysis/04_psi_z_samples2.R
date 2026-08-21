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
library(tidyr)

# Load outputs ------------------------------------------------------------

chain1 <- readRDS(file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_chain1_zpsisamples.rds')

chain2 <- readRDS(file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_chain1_zpsisamples.rds')

chain3 <- readRDS(file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_chain1_zpsisamples.rds')

# Get summaries for species-level alphas and betas -----------------------------------

# Combine chains ----------------------------------------------------------

z1 <- as.data.frame(chain1$z.samples)
z2 <- as.data.frame(chain2$z.samples)
z3 <- as.data.frame(chain3$z.samples)

z_list <- list(z1, z2, z3)

z_mcmc <- mcmc.list(z1, z2, z3)

saveRDS(z_list, file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_z_list.rds')


psi1 <- as.data.frame(chain1$psi.samples)
psi2 <- as.data.frame(chain2$psi.samples)
psi3 <- as.data.frame(chain3$psi.samples)

psi_list <- list(psi1, psi2, psi3)

psi_mcmc <- mcmc.list(psi1, psi2, psi3)

saveRDS(psi_list, file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_psi_list.rds')

# Get summaries -----------------------------------------------------------

#occupancy probability summary
psi.out <- MCMCsummary(psi_mcmc)

saveRDS(psi.out, file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_psisummary.rds')


# Get species richness samples --------------------------------------------

z1_df <- as_tibble(z1, rownames = "Sample") %>%
  pivot_longer(
    cols = -Sample,
    names_sep = "\\.",
    names_to = c("Species", "Grid", "Year")
  ) 

z1_rich <- z1_df %>%
  filter(value > 0) %>%
  group_by(Sample, Grid, Year) %>%
  summarise(Richness = n()) %>%
  ungroup() %>%
  mutate(Chain = 1) %>%
  dplyr::select(Chain, Sample, Grid, Year, Richness)

z2_df <- as_tibble(z2, rownames = "Sample") %>%
  pivot_longer(
    cols = -Sample,
    names_sep = "\\.",
    names_to = c("Species", "Grid", "Year")
  ) 

z2_rich <- z2_df %>%
  filter(value > 0) %>%
  group_by(Sample, Grid, Year) %>%
  summarise(Richness = n()) %>%
  ungroup() %>%
  mutate(Chain = 2) %>%
  dplyr::select(Chain, Sample, Grid, Year, Richness)

z3_df <- as_tibble(z3, rownames = "Sample") %>%
  pivot_longer(
    cols = -Sample,
    names_sep = "\\.",
    names_to = c("Species", "Grid", "Year")
  ) 

z3_rich <- z3_df %>%
  filter(value > 0) %>%
  group_by(Sample, Grid, Year) %>%
  summarise(Richness = n()) %>%
  ungroup() %>%
  mutate(Chain = 3) %>%
  dplyr::select(Chain, Sample, Grid, Year, Richness)

rich_samples <- z1_rich %>%
  bind_rows(z2_rich, z3_rich)

saveRDS(rich_samples, file='/scratch/atm234/multiregion_birds/Region3/outputs/reduced/R3_4FRI_EnchantedCircle_Prescott_richnesssamples.rds')
