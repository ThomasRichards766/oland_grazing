## 
library(tidyverse)


## leaf morphology ##

leafdata <- read.delim("~/Dropbox/projects/Öland_grazing_succession/leafmass_data.csv")

head(leafdata)

leaf$fl_height <- as.numeric(leaf$fl_height)

###### data cleaning #####
leaf_wt <- 
  leafdata %>% 
  separate(code, into =c("site", "code"), sep = 2) %>% # split ID code into components
  separate(code, into =c("treat", "code"), sep = 1) %>% 
  separate(code, into =c("species", "rep"), sep = 2) %>% 
  mutate(flowering = ifelse(fl_height =="V", 0, 1)) %>% #add new col for vegetative/flowering
  mutate(fl_height = ifelse(fl_height > 0, fl_height, "NA")) %>% # add NA for species with no measurement
  mutate(fl_height = ifelse(fl_height =="V", "NA", fl_height)) %>% # replace V with NA (vegetative is now a new variable)
  mutate(N = replace_na(N, 2)) %>% 
  mutate(treat = recode(treat, E = "exclosure", C = "control", `3` = "exclosure")) %>% #correct error in treatment (3= E)
  mutate(species = recode(species, PP = "PL")) %>% #correct error in species (pp = PL)
  mutate(rep = recode(rep, O5 = "05", L01 = "01")) %>%  #correct spelling error in replicate (non-numeric)
  select( -ID) %>% 
  subset(species != "I1") # drop unknown error

head(leaf_wt)


##### data visualisation #####
ggplot(leaf_wt, aes(x= treat, y = dry_weight_2 / N, colour = species))+
  geom_boxplot()+
  facet_wrap(.~species, scales = "free")+
  theme_classic()

leaf_wt$fl_height <- as.numeric(leaf_wt$fl_height)

ggplot(leaf_wt, aes(x= treat, y = fl_height, colour = species))+
  geom_boxplot()+
  facet_wrap((.~site))


unique (leaf$species)


#vegetation height
veg_height <- read_delim("veg_height_21.csv",  ";", escape_double = FALSE,  trim_ws = TRUE)

vh <- 
  veg_height %>% 
  select(1:3) %>% 
  filter(Site != "Torpmossen") %>% 
  group_by(Site, Treatment) %>% 
  summarise(min = min(VegHeight), max = max(VegHeight), mean = mean(VegHeight), var = sd(VegHeight))

vh


ggplot(vh, aes(x= Treatment, y = mean, colour = Site))+
  geom_jitter(width = 0.05)+
  ylab("Vegetation Height")+
  #facet_wrap((.~Site))+
    theme_classic()

ggplot(veg_height, aes(x= Treatment, y = VegHeight))+
  geom_violin()+
  geom_jitter(width = 0.1, alpha = 0.3, aes ( colour = Site))+
  ylab("Vegetation Height")+
  #facet_wrap((.~Site))+
  theme_classic()


