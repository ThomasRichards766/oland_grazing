#libraries
library(readr)


# import data
tree_data <- read_csv("tree_data.csv")

cols(
  site = col_character(),
  treatment = col_character(),
  species = col_character(),
  dbase_mm = col_double(),
  alive = col_double()
)

head(tree_data)
str(tree_data)

tree_data$count <-  rep(1, nrow(tree_data))

sort(rep(c("Mockelmossen", "Torpmossen", "Ammatornmossen", "Olstorp4", "Olstorp2", "Morbylilla2", "Morbylilla1", "Olstorp3"), 2))


names <- 
  as.data.frame(cbind(
  site =rep(sort(rep(c("Mockelmossen", "Torpmossen", "Ammatornmossen", "Olstorp4", "Olstorp2", "Morbylilla2", "Morbylilla1", "Olstorp3"), 2))),
  treatment = rep(c("Control", "Exclosure"), 8) ))

tree_data %>% 
  mutate(est = ifelse(dbase_mm < 20, 0, 1)) %>% 
  mutate(old = ifelse(dbase_mm > 100, 1, 0)) %>% 
  group_by(site, treatment, species) %>% 
  summarise(sum_tot = sum(count), sum_est = sum(est), sum_founders = sum(old)) 
