# RMRS 
# Authors: Jessie Golding and Jamie Sanderlin 
# Date: 9/17/2024

# Code purpose: create files for wrangling bird and covariate data
# Load packages (check if installed and if not install them)

################################################################################
## Load required packages
# Function from https://vbaliga.github.io/verify-that-r-packages-are-installed-and-loaded/
## First specify the packages of interest
packages = c("here","coda","spOccupancy","lattice","ggplot2","gplots","dplyr","ggthemes","ggpubr","pals","MCMCvis",
             "wesanderson","wacolors","ggridges","cowplot","distributional","ggdist","tidyverse", "patchwork",
             'mgcv','ggpattern')

## Now load or install&load all
package.check <- lapply(
  packages,
  FUN = function(x) {
    if (!require(x, character.only = TRUE)) {
      install.packages(x, dependencies = TRUE)
      library(x, character.only = TRUE)
    }
  }
)
