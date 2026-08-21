# Load packages -----------------------------------------------------------

# Load packages, here and tidyverse for coding ease, 
package.list <- c("dplyr", 'tidyr') 

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

# Load data ---------------------------------------------------------------

#sample-level for each of the three chains

#Conifer seed eaters

con1 <- readRDS('/outputs/full/R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_chain1.rds')

con2 <- readRDS('/outputs/full/R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_chain2.rds')

con3 <- readRDS('/outputs/full/R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_chain3.rds')

# Combine -----------------------------------------------------------------

con <- con1 %>%
  bind_rows(con2, con3)

# Summarise ---------------------------------------------------------------

# Functions ---------------------------------------------------------------

sum_function <- function(df){
  df_sum <- df %>%
    group_by(Grid, Year) %>%
    summarise(mean = mean(n, na.rm =T),
              sd = sd(n, na.rm = T),
              median = median(n, na.rm = T),
              lci = quantile(n, 
                             na.rm = T,
                             probs = 0.025,
                             type = 8),
              uci = quantile(n, 
                             na.rm = T,
                             probs = 0.975,
                             type = 8)) %>%
    ungroup() 
  
  return(df_sum)
}

# Conifer -----------------------------------------------------------------

con_sum <- sum_function(con)

saveRDS(con_sum, file='/outputs/full/R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_sum.rds')

  
