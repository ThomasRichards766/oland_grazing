#Library
library(readxl)
library(readr)
library(tidyverse)
library(patchwork)



#plot_dimensions
plot_dimensions <- read_excel("plot_dimensions.xlsx",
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
             ",",
             escape_double = FALSE,
             trim_ws = TRUE)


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
tail(herb_count)
herb_count <- rename(herb_count, treatment = treat)
herb_count <- herb_count[1:14,1:6] #remove bullshit rows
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
  select(site, treat, species, count) %>%
  group_by(site, treat, species) %>%
  summarise(sum_tot = sum(count)) %>%
  pivot_wider(names_from = species, values_from = sum_tot) 
  


tree_dens <-
  tree_count %>%
  rename( treatment = treat ) %>%
  left_join(plot_dimensions) %>%
  mutate(across(where(is.numeric), ~ .x / area , .names = "density-{.col}"))  %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  select(1, 2, starts_with("density")) %>%
  select(!"density-area") %>% 
  rename( treat = treatment )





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
  mutate(group = "herb")


herb_sum <-
  herb_effect %>%
  summarise(
    mean = mean(effect, na.rm = TRUE),
    sd = sd(effect, na.rm = TRUE),
    n = n()
  )

##### Trees #####
head(tree_dens, 30)
#View(tree_dens)

tree_dens[is.na(tree_dens)] <- 0

tree <-
  tree_dens %>%
  pivot_longer(cols = 3:7,
               names_to = "species",
               values_to = "dens") %>%
  separate(species, into = c(NA, "species"), sep = "-") %>%
  pivot_wider(names_from = treat, values_from = dens)

view(tree)

tree[is.na(tree)] <- 0

tree_effect <-
  tree %>%
  mutate(effect = Exclosure - Control) %>%
  group_by(species) %>%
  mutate(group = "tree") %>%
  select(site, species, Exclosure, Control, effect, group)

tree_effect[tree_effect$species == "betula_pendula",]
tree[tree$species == "betula_pendula",]


#lollipop
P_herb_effect <-
  ggplot(herb_effect, aes(x = species, y = effect, colour = group)) +
  geom_point(alpha = 0.5) +
  stat_summary(geom = "point",
               fun = "mean",
               col = "black")

P_shrub_effect <-
  ggplot(shrub_effect, aes(x = species, y = effect, colour = group)) +
  geom_point(alpha = 0.5) +
  stat_summary(geom = "point",
               fun = "mean",
               col = "black")

P_tree_effect <-
  ggplot(tree_effect, aes(x = species, y = effect, colour = group)) +
  geom_point(alpha = 0.5) +
  stat_summary(geom = "point",
               fun = "mean",
               col = "black")




##### all #####
all_effect <- rbind(herb_effect, shrub_effect, tree_effect)
all_effect <- all_effect[order(all_effect$effect), ]

all_sum <-
  all_effect %>%
  summarise(
    mean = mean(effect, na.rm = TRUE),
    sd = sd(effect, na.rm = TRUE),
    n = n()
  )

str(all_sum)


cat <-
  distinct(as.data.frame(cbind(all_effect$species, all_effect$group)))

cat <-
  cat %>%
  rename(species = V1, group = V2)



str(cat)
str(all_sum)
all_sum <- left_join(all_sum, cat)

#all_sum$species <- ordered(
# c(
#   "Potentilla_erecta",
#   "Filipendula_vulgaris",
#   "Anthyllis_vulneraria",
#   "salix_repens",
#   "Plantago_lancolata",
#   "rhamnus_cathartica",
#   "sorbus_aucuparia",
#   "rose_canina",
#   "sorbus_intermedia",
#   "pinus_sylvestris",
#   "betula_pendula",
#   "frangula_alnus",
#   "calluna_vulgaris",
#   "juniperus_communis",
#   "populus_tremula",
#   "potentilla_fruticosa"
# )
#

all_sum <- all_sum %>% 
  ungroup() %>% 
  arrange(mean) %>% 
  mutate(ord = (seq_along(mean)))
str(all_sum)


P_effect_species <-
ggplot(all_sum, aes(x = ord, y = mean, colour = group)) +
  geom_point(size = 2) +
  geom_segment(aes(
    y = 0,
    x = ord,
    yend = mean,
    xend = ord,
    col = group
  )) +
  geom_hline(yintercept = 0, linetype = "longdash") +
  scale_x_continuous(breaks = all_sum$ord, label = all_sum$species)+
  theme_classic() +
  coord_flip()+ 
  theme(legend.justification=c(0,1),
        legend.position=c(0.05,0.9),
        legend.title = element_blank()) +
  NULL
P_effect_species

P_effect_species + 
  theme(legend.justification=c(0,1),
        legend.position=c(0.05,0.9),
        legend.title = element_blank())



P_effect_group <-
  ggplot(all_sum, aes(x = group, y = mean, colour = group)) +
 geom_boxplot() +
 geom_jitter(size = 5, width = 0.05, alpha = 0.5) +
 
 #geom_violin()+
 #geom_segment()+
  #geom_point(size = 2)+
 #geom_segment(aes(y = 0,
 #                x = group,
 #                yend = mean,
 #                xend = group,
 #                col= group))+
 geom_hline(yintercept = 0, linetype = "longdash") +
 labs(x = NULL) +
 theme_classic() +
 theme(legend.position = "none")+
 coord_flip() +
 NULL
P_effect_group

P_effect_species + P_effect_group +
 plot_layout(widths = c(2, 1))
#
#
#tC <- tree_count %>%
#  pivot_longer(cols = 3:5,
#               names_to = "species",
#               values_to = "count")
#
#ggplot(tC, aes(x = species, y = log(count), colour = treat)) +
#  geom_point() +
#  facet_grid(. ~ treat, scales = "free_y")
#