##### veg height #####

#packages
library(readr)
library(tidyverse)
library(car)
library(ggpubr)

#colour pallette
col=c("#A11717", "#086387", "#D1AC45")



#data
veg_height_21 <- read_delim("veg_height_21.csv",   ";", escape_double = FALSE, trim_ws = TRUE)
head(veg_height_21)


#wrangling
VH_summary <- 
  veg_height_21 %>% 
  select(-Year) %>% 
  group_by(Site, Treatment) %>% 
  summarise(
    mean = mean(VegHeight, na.rm = TRUE),
    sd = sd(VegHeight, na.rm = TRUE),
    n = n())

VH_summary

#Analyses
height_wide <- 
  veg_height_21 %>% 
  select(-Year) %>% 
  group_by(Site, Treatment) %>% 
  mutate(sample = seq_along(Site )) %>% 
  pivot_wider(names_from = Treatment, values_from = VegHeight)#%>% 

mod1 <- (lm(VegHeight~ Treatment * Site, data = veg_height_21))

Anova(mod1)
summary(mod1)


#Figure
P <- ggplot(veg_height_21, aes(x= Treatment, y = VegHeight, colour = Treatment, fill =Treatment))+ #
  #geom_jitter(width = 0.2)+
  geom_dotplot(binaxis='y', stackdir='center')+
  #geom_violin(position="dodge", alpha=0.5, outlier.colour="transparent") +
  # geom_boxplot(width = 0.35, colour = "black")+
  geom_point(stat = "summary", fun = "mean", color="Black")+
  facet_wrap(.~ Site)+
  theme_minimal()

P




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
height_plot


VH_summary
stat.test <- compare_means( VegHeight~Treatment, group.by = "Site", data = veg_height_21, method = "t.test")

stat.test <- stat.test %>%
  mutate(y.position = c(rep(60, 7)))



height_plot + stat_pvalue_manual(stat.test, label = "p.signif")


