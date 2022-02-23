# libraries
library(readr)
library(tidyverse)
library(ggpubr)
library(rstatix)

#data
#shrub_data <- read.csv("~/Dropbox/projects/Öland_grazing_succession/oland_shrubshrub_data.csv", sep=";")
shrub_data <- read_delim("shrub_data.csv", ";", escape_double = FALSE, trim_ws = TRUE)

head(shrub_data)
unique(shrub_data$site)
shrub_data <- 
shrub_data %>% 
  mutate(habit = ifelse(species =="sorbus_aucuparia", "shrub", habit))  #add new col for vegetative/flowering
  

shrubs <- 
  shrub_data %>% 
    filter(habit =="shrub")

shrub_data %>% 
  group_by(site, treat, species) %>%
  summarise( n = n())


str(shrubs)  
unique(shrubs$site)


ggplot(shrubs, aes(x = treat, y = count, colour = treat))+
  #geom_bar(stat="identity",position='dodge')+
  geom_boxplot()+
  facet_wrap(.~species, scale = "free")+
  theme_minimal()
##### veg height #####

veg_height_21 <- read.csv("~/Dropbox/projects/Öland_grazing_succession/veg_height_21.csv", sep=";", stringsAsFactors=TRUE)
head(veg_height_21)

VH_summary <- 
  veg_height_21 %>% 
  select(-Year) %>% 
  group_by(Site, Treatment) %>% 
  summarise(
    mean = mean(VegHeight, na.rm = TRUE),
    sd = sd(VegHeight, na.rm = TRUE),
    n = n())

VH_summary

height_wide <- 
  veg_height_21 %>% 
  select(-Year) %>% 
  group_by(Site, Treatment) %>% 
  mutate(sample = seq_along(Site )) %>% 
  pivot_wider(names_from = Treatment, values_from = VegHeight)#%>% 
  
mod1 <- (lm(VegHeight~ Treatment * Site, data = veg_height_21))

Anova(mod1)
summary(mod1)

  

P <- ggplot(veg_height_21, aes(x= Treatment, y = VegHeight, colour = Treatment, fill =Treatment))+ #
  #geom_jitter(width = 0.2)+
  geom_dotplot(binaxis='y', stackdir='center')+
  #geom_violin(position="dodge", alpha=0.5, outlier.colour="transparent") +
 # geom_boxplot(width = 0.35, colour = "black")+
  facet_wrap(.~ Site)+
  theme_minimal()

P
P +  
  stat_summary(fun.y=mean, geom="point", color="Black")



height_plot <- 
  ggplot(VH_summary)+
  geom_jitter(data = veg_height_21, aes(x= Treatment, y = VegHeight, colour = Treatment, alpha = 0.05), width = 0.15)+
  geom_point( aes(x=Treatment, y=mean), stat="identity", fill="skyblue", alpha=0.7) +
  geom_errorbar( aes(x=Treatment, ymin=mean-sd, ymax=mean+sd), width=0.1)+
  facet_wrap(.~ Site, ncol = 2)+
  theme_classic()+
  #theme(axis.title.x = element_blank(), axis.title.y = element_blank())+
  theme(legend.position = "none") +
theme(#aspect.ratio = 1,
  #axis.line.x = element_line(colour = "black"),
      strip.background = element_blank(),
      strip.placement = "outside",
     strip.text.y = element_text(size = 12)
     )+
  annotate("segment", x=-Inf, xend=Inf, y=-Inf, yend=-Inf, size = 1.1)+
  annotate("segment", x=-Inf, xend=-Inf, y=-Inf, yend=Inf, size = 1.1)+

  NULL



VH_summary
stat.test <- compare_means( VegHeight~Treatment, group.by = "Site", data = veg_height_21, method = "t.test")

stat.test <- stat.test %>%
  mutate(y.position = c(rep(60, 7)))



height_plot + stat_pvalue_manual(stat.test, label = "p.signif")




##### speceis changes #####

head(shrub_data)
str(shrub_data)

#counts <- 
#  as.data.frame(
#  shrub_data %>% 
#  group_by(site, treatmen, habit, species) %>%
#  summarise( n = n()) 
  
head(counts)
str(counts)

count_summary <- 
  counts %>% 
  filter(species != "") %>% 
  pivot_wider( names_from = treat, values_from = n) %>% 
  replace_na(list(control = 0, exclosure = 0)) %>% 
  mutate(diff = exclosure - control)

   
  
ggplot(count_summary, aes(x= diff, y = habit, colour = habit))+
  geom_boxplot()

  mutate(control)

##### random summary stats #####
unique(shrub_data$species)
unique(shrub_data[shrub_data$habit =="shrub",] $species)
unique(shrub_data[shrub_data$habit =="tree",] $species)
       

shrub_data[shrub_data$species =="sorbus_aucuparia" ,]
summary(veg_height_21)
