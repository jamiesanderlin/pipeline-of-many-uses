# Load packages -----------------------------------------------------------

# Load packages, here and tidyverse for coding ease, 
package.list <- c("here", "tidyverse", "patchwork",
                  'mgcv') 


## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

theme_set(theme_bw())

# Load data ---------------------------------------------------------------

#conifer richness summary data
con <- readRDS(here('data',
                    '02_computing_cluster_outputs',
                    'R3_4FRI_EnchantedCircle_Prescott_coniferfunrichness_sum.rds')) %>%
  rename(mean_con = mean,
         sd_con = sd,
         median_con = median,
         lci_con = lci,
         uci_con = uci)

covs <- readRDS(here('data',
                     '00_covariate_data',
                     'R3_4FRI_EnchantedCircle_Prescott_All_Grid_Covariates_wKey.RDS'))

covs2 <- read.csv(here('data',
                       'habitat.cov.subset.csv'))

#how many total possible groups?? 
fn_groups <- read.csv(here('data',
                           '01_functional_groups',
                           'R3_conifer_functional_groups.csv'))

richness <- readRDS(here('data',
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
  geom_pointrange(aes(x = CanCov_1000_mean, 
                      y = mean_con,
                      ymin = mean_con-sd_con,
                      ymax = mean_con+sd_con),
                  alpha = 0.2) +
  geom_smooth(aes(x = CanCov_1000_mean,
                  y = mean_con),
              se = F,
              color  = "pink",
              linewidth = 2) +
  labs(x = "Canopy cover",
       y = "Functional richness \n (number of functional groups)",
       title = "Functional richness \n of conifer seed-eating birds")

summary(mod2)
plotb <- some_dat %>%
  filter(dom.veg == "pinyon juniper") %>%
  ggplot() +
  geom_pointrange(aes(x = CanCov_1000_mean, 
                      y = mean_rich,
                      ymin = mean_rich-sd_rich,
                      ymax = mean_rich+sd_rich),
                  alpha = 0.2) +
  geom_abline(slope = 0.09571,
              intercept = 17.07420,
              linewidth = 2,
              color = "pink")+
  scale_y_continuous(name = "Species richness", 
    sec.axis = sec_axis(~., name = "Pinyon-juniper") # Secondary axis title
  ) +
  labs(x = "Canopy cover",
       title = "Species richness \n of bird community") +
  theme(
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
  geom_pointrange(aes(x = CanCov_1000_mean, 
                      y = mean_con,
                      ymin = mean_con-sd_con,
                      ymax = mean_con+sd_con),
                  alpha = 0.2) +
  labs(x = "Canopy cover",
       y = "Functional richness \n (number of functional groups)")

summary(mod4)
plotd <- some_dat %>%
  filter(dom.veg == "ponderosa pine") %>%
  ggplot() +
  geom_pointrange(aes(x = CanCov_1000_mean, 
                      y = mean_rich,
                      ymin = mean_rich-sd_rich,
                      ymax = mean_rich+sd_rich),
                  alpha = 0.2) +
  geom_abline(slope = 0.085807,
              intercept = 18.099345,
              linewidth = 2,
              color = "pink")+
  scale_y_continuous(name = "Species richness", 
                     sec.axis = sec_axis(~., name = "Ponderosa pine") # Secondary axis title
  ) +
  labs(x = "Canopy cover") +
  theme(
    # Customize the appearance of the right axis title
    axis.title.y.right = element_text(
      angle = 270,      # Keep text vertical
      vjust = 0.5,     # Center vertically
      hjust = 0.5      # Center horizontally relative to axis
    )
  )

plota + plotb + plotc + plotd

# ggsave(here('pictures',
#             'conifer_species_richness.jpg'),
#        height = 5,
#        width = 6, 
#        units = "in",
#        dpi = 300)
