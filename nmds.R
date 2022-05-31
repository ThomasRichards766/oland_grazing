# libraries
library(readr)
library(tidyverse)
library(indicspecies)
library(vegan)


##### data ####

#species datasets
shrub_data <- read_delim("shrub_data.csv", ",", escape_double = FALSE, trim_ws = TRUE)
shrub_data <- as.data.frame(shrub_data)
head(shrub_data)
str(shrub_data)
rename(shrub_data, treat= treatment )


herb_data <- read_csv("herb_data.csv")
herb_data <- as.data.frame(herb_data[, 1:6])
head(herb_data)
str(herb_data)

#combined species counts
vegcount <- 
  herb_data %>% 
  rename( treatment = treat) %>% 
  left_join(shrub_data)
str(vegcount)
head(vegcount)



#make species/community matrix
vegcount[1:14,3:15]
names <- names(vegcount)[3:15]

community_matrix=as.matrix(vegcount[1:14,3:15] , dimnames=list(paste("community",1:14,sep=""), names))

str(community_matrix)


#run mds
mds <- metaMDS(community_matrix, distance = "bray",  autotransform = FALSE) #, 
plot(mds)
mds

str(mds)
mds$species
mds$points

spp.fit <- envfit(mds, community_matrix, permutations = 9999)
spp.fit

#dissimilarity index
vegdist(community_matrix, method="bray")


#species/environment Indicator values
ind <- multipatt(community_matrix, vegcount$treatment, control = how(nperm=9999))
summary(ind)
ind


##### ggplot #####

head(vegcount)

site.scrs <- as.data.frame(scores(mds, display = "sites")) #save NMDS results into dataframe
site.scrs <- cbind( vegcount[1:14,1:2], site.scrs) #add grouping variable "Management" to dataframe


#centroids
cent <- aggregate(cbind(NMDS1, NMDS2) ~ treatment, data = site.scrs, FUN = mean)
#add centroids to nmds score
segs <- merge(site.scrs, setNames(cent, c('treatment','oNMDS1','oNMDS2')),
              by = 'treatment', sort = FALSE)

ggplot(segs, aes(x=NMDS1, y = NMDS2,  colour =  treatment))+
  geom_segment( aes(xend = oNMDS1, yend = oNMDS2)) + # spiders
  #geom_point(data = cent, size = 4) +                         # centroids
  geom_point() +                                              # sample scores
  coord_fixed() +                                              # same axis scaling
  theme_classic()

#diagnostic
stressplot(mds)   
#Low scatter around the line suggests that original dissimilarities are well preserved in the reduced number of dimensions.


#test statistics - treatment effect

#adonis: Permutational Multivariate Analysis of Variance Using Distance Matrices 
#(permutational or non-parametric MANOVA) 
div <- adonis2(community_matrix ~ treatment , data = segs, permutations = 10000, method="bray")
div
citation("vegan")


data(dune)
data(dune.env)
## default test by terms
adonis2(dune ~ Management*A1, data = dune.env)
## overall tests
adonis2(dune ~ Management*A1, data = dune.env, by = NULL)