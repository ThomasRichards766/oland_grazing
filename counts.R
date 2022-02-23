#Library
library(readxl)
library(readr)
library(tidyverse)
library(patchwork)

#plot_dimensions

plot_dimensions <- read_excel(
  "plot_dimensions.xlsx",
  col_types = c("text", "text", "skip",
                "skip", "skip", "skip", "skip", "numeric")
)

plot_dimensions <-
  plot_dimensions %>%
  rename(treatment = treat)
head(plot_dimensions)

#species datasets

#Shrubs
shrub_count <-
  read_delim("shrub_data.csv",
             ";",
             escape_double = FALSE,
             trim_ws = TRUE)
shrub_count <- as.data.frame(shrub_data)



head(shrub_count)
str(shrub_count)

#calculate densities/metre^2
shrub_dens <-
  shrub_count %>%
  filter(site != "Torpmossen") %>%
  left_join(plot_dimensions) %>%
  mutate(across(where(is.numeric), ~ .x / area , .names = "density-{.col}"))  %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  select(1, 2, starts_with("density")) %>%
  select(!"density-area")



#Herbs
herb_count <- read_csv("herb_data.csv")
herb_count <- as.data.frame(herb_count)
head(herb_count)
herb_count <- rename(herb_count, treatment = treat)
str(herb_count)


herb_dens <-
  herb_count %>%
  left_join(plot_dimensions) %>%
  mutate(across(where(is.numeric), ~ .x / area , .names = "density-{.col}"))  %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  select(1, 2, starts_with("density")) %>%
  select(!"density-area")


#Tree
tree_count <- read_csv("tree_data.csv")

cols(
  site = col_character(),
  treatment = col_character(),
  species = col_character(),
  dbase_mm = col_double(),
  alive = col_double()
)

head(tree_count)
str(tree_count)


tree_count <-
  tree_count %>%
  select(site, treatment, species, alive) %>%
  group_by(site, treatment, species) %>%
  summarise(sum_tot = sum(alive)) %>%
  pivot_wider(names_from = species, values_from = sum_tot) %>%
  rename(
    betula_pendula = birch,
    pinus_sylvestris = pine,
    populus_tremula = asp
  )


tree_dens <-
  tree_count %>%
  # rename( treat = treatment ) %>%
  left_join(plot_dimensions) %>%
  mutate(across(where(is.numeric), ~ .x / area , .names = "density-{.col}"))  %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  select(1, 2, starts_with("density")) %>%
  select(!"density-area")





###### figure #####

##### Shrubs #####

head(shrub_dens, 14)

shrub <-
  shrub_dens %>%
  pivot_longer(cols = 3:11,
               names_to = "species",
               values_to = "dens") %>%
  separate(species, into = c(NA, "species"), sep = "-") %>%
  pivot_wider(names_from = treatment, values_from = dens)

shrub[is.na(shrub)] <- 0

shrub_effect <-
  shrub %>%
  mutate(effect = Exclosure - Control) %>%
  group_by(species) %>% 
  mutate(group = "shrub")


shrub_sum <-
  shrub_effect %>%
  summarise(
    mean = mean(effect, na.rm = TRUE),
    sd = sd(effect, na.rm = TRUE),
    n = n()
  )

##### herbs #####

head(herb_dens, 14)

herb <-
  herb_dens %>%
  pivot_longer(cols = 3:6,
               names_to = "species",
               values_to = "dens") %>%
  separate(species, into = c(NA, "species"), sep = "-") %>%
  pivot_wider(names_from = treatment, values_from = dens)

herb[is.na(herb)] <- 0

herb_effect <-
  herb %>%
  mutate(effect = Exclosure - Control) %>%
  group_by(species) %>% 
  mutate(group ="herb")


herb_sum <-
  herb_effect %>%
  summarise(
    mean = mean(effect, na.rm = TRUE),
    sd = sd(effect, na.rm = TRUE),
    n = n()
  )

##### Trees #####
head(tree_dens, 30)


tree_dens[is.na(tree_dens)] <- 0

tree <-
  tree_dens %>%
  pivot_longer(cols = 3:5,
               names_to = "species",
               values_to = "dens") %>%
  separate(species, into = c(NA, "species"), sep = "-") %>%
  
  pivot_wider(names_from = treatment, values_from = dens)




tree[is.na(tree)] <- 0

tree_effect <-
  tree %>%
  mutate(effect = Exclosure - Control) %>%
  group_by(species) %>% 
  mutate(group = "tree") %>% 
  select(site, species, Exclosure, Control, effect, group)


all_sum <-
  all_effect %>%
  summarise(
    mean = mean(effect, na.rm = TRUE),
    sd = sd(effect, na.rm = TRUE),
    n = n()
  )

all_sum <- all_sum[order(all_sum$mean),]


#lollipop
P_herb_effect <- ggplot(herb_effect, aes(x = species, y = effect, colour = group)) +
  geom_point(alpha = 0.5) +
  stat_summary(geom = "point",
               fun = "mean",
               col = "black")

P_shrub_effect <- ggplot(shrub_effect, aes(x = species, y = effect, colour = group)) +
  geom_point(alpha = 0.5) +
  stat_summary(geom = "point",
               fun = "mean",
               col = "black")

P_tree_effect <- ggplot(tree_effect, aes(x = species, y = effect, colour = group)) +
  geom_point(alpha = 0.5) +
  stat_summary(geom = "point",
               fun = "mean",
               col = "black")




##### all #####
all_effect <- rbind(herb_effect, shrub_effect, tree_effect) 
all_effect <- all_effect[order(all_effect$effect),]
  
all_sum <-
  all_effect %>%
  summarise(
    mean = mean(effect, na.rm = TRUE),
    sd = sd(effect, na.rm = TRUE),
    n = n()
  )

all_sum <- all_sum[order(all_sum$mean),]

cat <- distinct(as.data.frame(cbind(all_effect$species, all_effect$group)))

cat <- 
  cat %>% 
  rename( species =V1, group = V2) 



str(cat)
str(all_sum)
all_sum <- left_join(all_sum, cat)

all_sum$species <- ordered(c( "Potentilla_erecta",
                                    "Filipendula_vulgaris",
                                    "Anthyllis_vulneraria",
                                    "salix_repens",
                                    "Plantago_lancolata",
                                    "rhamnus_cathartica",
                                    "sorbus_aucuparia",
                                    "rose_canina",
                                    "sorbus_intermedia", 
                                    "pinus_sylvestris",
                                    "betula_pendula",
                                    "frangula_alnus",
                                    "calluna_vulgaris", 
                                    "juniperus_communis", 
                                     "populus_tremula", 
                                     "potentilla_fruticosa"))
levels(all_sum$species)
          
P_effect_species <- ggplot( all_sum, aes(x = species, y = mean, colour = group)) +
  geom_point(size = 2) +
  geom_segment(aes(y = 0,
                  x = species,
                  yend = mean,
                  xend = species, 
                  col= group))+
  geom_hline(yintercept = 0, linetype = "longdash")+
  #scale_x_continuous(order, labels = "species", breaks = "species")+
  theme_classic()+
  #coord_flip() +
NULL
P_effect_species

P_effect_group <- ggplot( all_sum, aes(x = group, y = mean, colour = group)) +
  geom_boxplot()+
   geom_point(size = 5) +
 
  #geom_violin()+
  #geom_segment()+
  #geom_segment(aes(y = 0,
  #                 x = species,
  #                 yend = mean,
  #                 xend = species, 
  #                 col= group))+
  geom_hline(yintercept = 0, linetype = "longdash")+
  labs(x = NULL)+
  theme_classic()+
  coord_flip() +
  NULL
P_effect_group

P_effect_species+P_effect_group+ 
  plot_layout(widths = c(2, 1))


tC <- tree_count %>%
  pivot_longer(cols = 3:5,
               names_to = "species",
               values_to = "count")
ggplot(tC, aes(x = species, y = count)) +
  geom_point() +
  facet_grid(. ~ treatment, scales = "free_x")
