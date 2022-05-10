# Packages
library(readxl)
library(tidyverse)
library(patchwork)
library(readr)
library(lme4)
library(lmerTest)
#library(extraoperators)
#library(JWileymisc)
#library(multilevelTools)
#library(ggrepel)

recode <- dplyr::recode

###### import data #####

#rename cols syntax
#names(my_data)[1] <- "sepal_length"
#names(my_data)[2] <- "sepal_width"




#leaf mass data
#leafdata  <- read_table("Documents/GitHub/oland_grazing/leafmass_data.csv")
#leafdata <- read_excel(" leafmass_data.xls")
leafdata  <- read_table("leafmass_data.csv")
leafdata$fl_height <- as.numeric(leafdata$fl_height)
 
head(leafdata)

#leaf area data
#leafareaResults <- read_csv("Documents/GitHub/oland_grazing/Results_cleaned.csv")
leafareaResults <- read_csv("Results_cleaned.csv")
#leafareaResults <- read_excel("Results_cleaned.xls", col_types = c("skip", "text", "numeric",   "numeric", "numeric", "numeric",  "numeric", "numeric"))
head(leafareaResults)

#leaf area summary
#leafareaSummary<- read_excel("Summary_cleaned.xls",   col_types = c("text", "numeric", "numeric",  "numeric", "numeric","numeric", "numeric","numeric"))
#leafareaSummary <- read_excel("Summary_cleaned.xls")
leafareaSummary<- read_csv("Summary_cleaned.csv")
head(leafareaSummary)
names(leafareaSummary)




###### data cleaning - leaf weight#####
leaf_wt <- 
  leafdata %>% 
  separate(sitecode, into =c("site", "code"), sep = 2) %>% # split ID code into components
  separate(code, into =c("treat", "code"), sep = 1) %>% 
  separate(code, into =c("species", "rep"), sep = 2) %>% 
  mutate(flowering = ifelse(fl_height =="V", 0, 1)) %>% #add new col for vegetative/flowering
  mutate(fl_height = ifelse(fl_height > 0, fl_height, "NA")) %>% # add NA for species with no measurement
  mutate(fl_height = ifelse(fl_height =="V", "NA", fl_height)) %>% # replace V with NA (vegetative is now a new variable)
 # mutate(N = replace_na( N,2)) %>% 
  mutate(N = recode(N, "?" = "NA")) %>% #recode uncertain values as NA
  #mutate(N = as.double(N)) %>% 
  mutate(treat = recode(treat, "E" = "exclosure", "C" = "control", `3` = "exclosure")) %>% #correct error in treatment (3= E)
  mutate(species = recode(species, PP = "PL")) %>% #correct error in species (pp = PL)
  mutate(rep = recode(rep, O5 = "05", L01 = "01")) %>%  #correct spelling error in replicate (non-numeric)
  select( -ID) %>% 
  subset(species != "I1") # drop unknown error

head(leaf_wt)

unique(leaf_wt$N)
unique(leaf_wt$treat)




##### data visualisation #####
#ggplot(leaf_wt, aes(x= treat, y = dry_weight_2 / N, colour = species))+
#  geom_boxplot()+
#  facet_wrap(.~species, scales = "free")+
#  theme_classic()
##
#leaf_wt$fl_height <- as.numeric(leaf_wt$fl_height)
#
#ggplot(leaf_wt, aes(x= treat, y = fl_height, colour = species))+
#  geom_boxplot()+
#  facet_wrap((.~site))
#
#
#unique (leaf$species)




#####


#clean summmary table
LA_sum <- 
  leafareaSummary %>% 
  rename(Label = Slice) %>% 
  group_by(Label) %>% 
  #mutate(rank = seq_along(Label)) %>% 
  separate(Label, into =c( "code"), sep = -4) %>% # split ID code into components
  separate(code, into =c("site", "code"), sep = 2) %>% # split ID code into components
  separate(code, into =c("treat", "code"), sep = 1) %>% # split ID code into components
  separate(code, into =c("species", "rep"), sep = 2) %>% # split ID code into components
  mutate(treat = recode(treat, E = "exclosure", C = "control", `3` = "exclosure")) %>% #correct error in treatment (3= E)
  select(site, treat, species, rep, Count,TotalArea= `Total Area` )
LA_sum




#clean individual leaf measures table

LA <- 
  leafareaResults %>% 
  group_by(Label) %>% 
  mutate(rank = seq_along(Label)) %>% 
  separate(Label, into =c( "code"), sep = -4) %>% # split ID code into components
  separate(code, into =c("site", "code"), sep = 2) %>% # split ID code into components
  separate(code, into =c("treat", "code"), sep = 1) %>% # split ID code into components
  separate(code, into =c("species", "rep"), sep = 2) %>% # split ID code into components
  mutate(treat = recode(treat, E = "exclosure", C = "control", `3` = "exclosure")) %>% #correct error in treatment (3= E)
  select(site, treat, species, rep,rank, Area, Perim = Perim.)
LA
unique(LA$site)
unique(leaf_wt$site)
#join summary

# as there are two individual leaves per image and only 1 measure of leaf weight for both leaves combined, 
# I need to calculate the proportion of mass per leaf based on proportion of area (assume SLA is =)

full_leafdata <- 
  LA %>% 
  left_join(LA_sum) %>%  #add total leaf area 
  mutate(prop.Area = Area/TotalArea) %>% #calculate proportions of total area for each leaf in image
  left_join(leaf_wt) %>% # add leaf dry weight
  mutate(leaf.Drywt = dry_weight_2/prop.Area) %>% #calculate proportion of total weight based on leaf area
  mutate(SLA = Area/leaf.Drywt) %>% 
  mutate(LMA = leaf.Drywt/Area)#mutate(Area.mm = Area/8.365)



#head(full_leafdata)
##View(full_leafdata)
#
#
#full_leafdata[full_leafdata$species == "F1",]
#
##function to add sample size
#give.n <- function(x){
#  return(c(y = mean(x), label = length(x)))
#}
#
##function to calculate stats/remove outliers
#calc_boxplot_stat <- function(x) {
#  coef <- 1.5
#  n <- sum(!is.na(x))
#  # calculate quantiles
#  stats <- quantile(x, probs = c(0.0, 0.25, 0.5, 0.75, 1.0))
#  names(stats) <- c("ymin", "lower", "middle", "upper", "ymax")
#  iqr <- diff(stats[c(2, 4)])
#  # set whiskers
#  outliers <- x < (stats[2] - coef * iqr) | x > (stats[4] + coef * iqr)
#  if (any(outliers)) {
#    stats[c(1, 5)] <- range(c(stats[2:4], x[!outliers]), na.rm = TRUE)
#  }
#  return(stats)
#}
#
#
#LMA_plot <- ggplot(full_leafdata, aes(x= treat, y = LMA))+
#  #geom_jitter()+
#  #geom_boxplot(outlier.shape = NA)+
#  stat_summary(fun.data = calc_boxplot_stat, geom="boxplot") + 
#  facet_wrap(~species, scales="free")+
#  theme_classic()+
#  theme(#aspect.ratio = 1,
#    #axis.line.x = element_line(colour = "black"),
#    strip.background = element_blank(),
#    strip.placement = "outside",
#    strip.text.y = element_text(size = 12)
#  )
#
#
#
#Area_plot <- ggplot(full_leafdata, aes(x= treat, y = Area))+
#  #geom_jitter()+
#  geom_boxplot()+
#  facet_wrap((species~.), scale = "free")+
#  theme_classic()+
#  theme(#aspect.ratio = 1,
#    #axis.line.x = element_line(colour = "black"),
#    strip.background = element_blank(),
#    strip.placement = "outside",
#    strip.text.y = element_text(size = 12)
#  )
#
#
#Drywt_plot <- ggplot(full_leafdata, aes(x= treat, y = leaf.Drywt))+
#  #geom_jitter()+
#  geom_boxplot()+
#  facet_wrap((species~.), scale = "free")+
#  theme_classic()+
#  theme(#aspect.ratio = 1,
#    #axis.line.x = element_line(colour = "black"),
#    strip.background = element_blank(),
#    strip.placement = "outside",
#    strip.text.y = element_text(size = 12)
#  )
#
##combined boxplot
#LMA_plot / Area_plot / Drywt_plot
#
#

#
#VH_summary <- 
#ull_leafdata %>% 
# group_by(species, treat, rep) %>% 
# summarise(
#   mean = mean(Area, na.rm = TRUE),
#   sd = sd(Area, na.rm = TRUE),
#   n = n())
#

#to deal with within individual variation, I summarise to average trait values across both leaves
mod_data <- 
  full_leafdata %>% 
  group_by(site, species, treat, rep)  %>% 
  summarise(
    area = mean(Area, na.rm = TRUE),
    LMA = mean(LMA, na.rm = TRUE),
    mass = mean(dry_weight_2, na.rm = TRUE),
    n = n()) %>% 
  ungroup() %>% 
  mutate(SP_name = case_when(
    species == "AN" ~ "A. vulneraria",
    species == "FI" ~ "F. vulgaris",
    species == "PO" ~ "P. erecta", 
    species == "PL" ~ "P. lanceolata")) %>% 
  mutate(line = seq_along(mass))




head(mod_data)
tail(mod_data)

#remove outliers/ measurement errors
mod_data <- 
  mod_data %>% 
  filter(site != "MI") %>% 
  filter(!line %in% c(107, 133, 455))

unique(mod_data$site )
mod_data %>% 
  filter(site != "MI")

p_LMA <- ggplot(mod_data)+
  geom_jitter(data = mod_data, aes(x= treat, y =log(LMA), colour = treat), alpha = 0.5, width = 0.08)+
  stat_summary(geom = "crossbar", mapping = aes( x= treat, y =log(LMA)), fun = "mean", width = 0.3)+
  facet_wrap(.~ SP_name, ncol = 2, scale = "free")+
  theme_classic()+
  theme(strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.y = element_text(size = 12))+ 
  theme(legend.position = "none")+
  NULL
p_LMA

p_LA<- ggplot(mod_data)+
  geom_jitter(data = mod_data, aes(x= treat, y =log(area), colour = treat), alpha = 0.5, width = 0.08)+
  stat_summary(geom = "crossbar", mapping = aes( x= treat, y =log(area)), fun = "mean", width = 0.3)+
  facet_wrap(.~ SP_name, ncol = 2, scale = "free")+
  theme_classic()+
  theme(strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.y = element_text(size = 12))+
  theme(legend.position = "none")+
  NULL
p_LA

p_Lmass<- ggplot(mod_data)+
  geom_jitter(data = mod_data, aes(x= treat, y =log(mass), colour = treat), alpha = 0.5, width = 0.08)+
  stat_summary(geom = "crossbar", mapping = aes( x= treat, y =log(mass)), fun = "mean", width = 0.3)+
  facet_wrap(.~ SP_name, ncol = 2, scale = "free")+
  theme_classic()+
  theme(strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.y = element_text(size = 12))+
  theme(legend.position = "none")+
  NULL
p_Lmass

summary_treatment_effect <- 
  mod_data %>% 
  group_by(treat, species) %>% 
  summarise(
    area = mean(area, na.rm = TRUE),
    LMA = mean(LMA, na.rm = TRUE),
    mass = mean(mass, na.rm = TRUE)) %>% 
  pivot_longer(3:5, names_to = "trait", values_to = "val") %>% 
  pivot_wider(names_from = treat, values_from = val) %>% 
  mutate(effect = ( exclosure-control)/control) %>% 
  arrange(trait, species)


ggplot(summary_treatment_effect, aes(x=trait, y = effect, colour = species))+
  geom_jitter()

p_Lmass/p_LA/p_LMA

ggplot(mod_data)+
  geom_jitter(data = mod_data, aes(x= treat, y =log(area), colour = treat), alpha = 0.5, width = 0.08)+
  #stat_summary(geom = "crossbar", mapping = aes( x= treat, y =log(LA)), fun = "mean", width = 0.3)+
  facet_wrap(.~ site, scale = "free")

##### models #####

# add model diagnostics and structure from 
# https://cran.r-project.org/web/packages/multilevelTools/vignettes/lmer-vignette.html
##### working #####
head(full_leafdata)



#outliers

#p_LMA + geom_label_repel(aes(x= treat, y =log(LMA), label = line ), box.padding   = 0.35,  point.padding = 0.5, max.overlaps = 250,  egment.color = 'grey50')

#LMA = 107, 455, 133

#p_LA + geom_label_repel(aes(x= treat, y =log(area), label = line ), box.padding   = 0.35,  point.padding = 0.5, max.overlaps = 250,  egment.color = 'grey50')




#p_ + geom_label_repel(aes(x= treat, y =log(area), label = line ), box.padding   = 0.35,  point.padding = 0.5, max.overlaps = 250, segment.color = 'grey50')

m1=lmer(log(LMA)~treat*species+(1|site), data=mod_data)
m2=lmer(log(LMA)~treat+species+(1|site), data=mod_data)
anova(m1, m2)
summary(m1)
summary(m2)
anova(m1)
anova(m2)

plot(m1)


m3=lmer(log(mass)~treat*species+(1|site), data=mod_data)
m4=lmer(log(mass)~treat+species+(1|site), data=mod_data)
anova(m3, m4)
summary(m3)
anova(m3)
plot(m3)

m5=lmer(log(area)~treat*species+(1|site), data=mod_data)
m6=lmer(log(area)~treat+species+(1|site), data=mod_data)
anova(m5, m6)
summary(m5)
anova(m5)


library(sjPlot)
tab_model( m3, m5, m1, file = "LMERtable.html")


##### Individual species models - same results #####
##### models - anthyllis #####

dat_an <- full_leafdata[full_leafdata$species == "AN",]

unique(dat_an$site)

#m=lmer(Area~treat+species+(1|site), data=full_leafdata)

m1=lm(log(Area)~treat+site, dat_an)
m2=lm(log(leaf.Drywt)~treat+site, dat_an)
m3=lm(log(LMA)~treat+site, dat_an)


anova(m1)
anova(m2)
anova(m3)       
summary(m3)

#AN (not enough replication for interaction term)
#treat sig. Area
#site sig dry.wt
#treat, site sig. LMA


##### models - Potentilla #####

dat_po <- full_leafdata[full_leafdata$species == "PO",]

unique(dat_po$site)

m4=lm(log(Area)~treat*site, dat_po)
m5=lm(log(leaf.Drywt)~treat*site, dat_po)
m6=lm(log(LMA)~treat*site, dat_po)


anova(m4)
summary(m4)
anova(m5)
anova(m6)  
summary(m6)
plot(m9)

# PO
# site, treatment and interaction sig. Area
# site, treatment and interaction sig. dry wt
# only site sig LMA


##### models - Plantago #####

dat_pl <- full_leafdata[full_leafdata$species == "PL",]

unique(dat_pl$site)

m7=lm(log(Area)~treat*site, dat_pl)
m8=lm(log(leaf.Drywt)~treat*site, dat_pl)
m9=lm(log(LMA)~treat*site, dat_pl)


anova(m7)
summary(m7)
anova(m8)
anova(m9)
summary(m9)
plot(m9)


#PL
#site, treat, not interaction sig, Area
#site, treat, not interaction(but marginally) sig, drywt


##### models - Plantago #####

dat_fi <- full_leafdata[full_leafdata$species == "FI",]

unique(dat_fi$site)

m10=lm(log(Area)~treat*site, dat_fi)
m11=lm(log(leaf.Drywt)~treat*site, dat_fi)
m12=lm(log(LMA)~treat*site, dat_fi)


anova(m10)
summary(m10)
anova(m11)
anova(m12)
summary(m12)
plot(m12)

#treat, site, interaction sig for Area
#treat, site, interaction sig for drywt
#treat, site(0.051),  not interaction sig for LMA
