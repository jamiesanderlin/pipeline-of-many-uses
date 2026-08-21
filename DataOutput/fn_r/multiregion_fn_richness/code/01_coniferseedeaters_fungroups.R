# Load packages -----------------------------------------------------------

# Load packages, here and tidyverse for coding ease, 
package.list <- c("here", "tidyverse",
                  'lubridate', 'vegan',
                  'cluster', 'fpc', 'ape', 'factoextra',
                  "RVAideMemoire", 'ggfortify') #posterior graphing)

## Installing them if they aren't already on the computer
new.packages <- package.list[!(package.list %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

## And loading them
for(i in package.list){library(i, character.only = T)}

theme_set(theme_bw())

# Load data ---------------------------------------------------------------

#traits compiled from AVONET
all_traits <- read.csv(here('data',
                            '00_trait_data',
                            'R3_all_bird_traits.csv'))

# Select traits -----------------------------------------------------------

#get only those that eat conifer seeds, from all about birds
conifer_traits <- all_traits %>%
  filter(Conifer_Seed_Eater == "Yes") %>%
  dplyr::select(species, Mass, Hand.Wing.Index) 

# Explore traits ----------------------------------------------------------

#plot their traits 
ggplot(conifer_traits, aes(x = Mass, y = Hand.Wing.Index)) +
  geom_point() +
  labs(x = "Mass", y = "Dispersal distance \n (wing morphology)") +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank())

# ggsave(here("pictures", 
#             "conifer_groups.jpg"),
#        height = 3,
#        width = 3.5, 
#        units = "in")

#subset community by these traits
conifer_traits2 <- conifer_traits %>%
  mutate(Size_Dispersal = case_when((Mass < 60 & Hand.Wing.Index < 20) ~ "small_low_dispersal",
                           (Mass < 60 & Hand.Wing.Index > 20) ~ "small_high_dispersal",
                           (Mass > 60 & Hand.Wing.Index > 20) ~ "big_high_dispersal",
                           (Mass > 60 & Hand.Wing.Index < 20) ~ "big_low_dispersal",
                           TRUE ~ NA_character_)) 

#plot that
conifer_traits2 %>%
  ggplot(aes(x = Mass, y = Hand.Wing.Index, color = Size_Dispersal)) +
  geom_point(size = 2) +
  scale_color_manual(values = c('#762a83', '#c2a5cf',
                                '#1b7837','#a6dba0'),
                     labels = c("Big, long dispersal",
                                "Big, short dispersal",
                                "Small, long dispersal",
                                "Small, short dispersal")) +
labs(x = "Mass", y = "Dispersal distance \n (wing morphology)") +
  theme(legend.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.position = "none")

# ggsave(here("pictures", 
#             "conifer_groups_color.jpg"),
#        height = 3,
#        width = 3.5, 
#        units = "in")

# Export ------------------------------------------------------------------

#get a group ID based on the four categories
conifer_groups <- conifer_traits2 %>%
  group_by(Size_Dispersal) %>%
  mutate(dispersal_group = cur_group_id()) %>%
  ungroup() %>%
  dplyr::select(species, Size_Dispersal, dispersal_group)

#explort
write.csv(conifer_groups, row.names = F,
          here('data',
               '01_functional_groups',
               'R3_conifer_functional_groups.csv'))

