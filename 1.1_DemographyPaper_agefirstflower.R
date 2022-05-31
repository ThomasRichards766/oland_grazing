head(demo)
demo[demo$Individnr == 1000, ]

demo_age <- 
demo %>% 
  select(pop, treat, Individnr, transitions,  flowering) %>% 
  group_by(pop, Individnr, treat) %>% 
  mutate(id = cur_group_id()) %>% 
  arrange(id) %>% 
  mutate(age = seq_along(id)) %>% 
  filter(age < 6) %>% 
  filter(flowering == 1) 


demo_age %>% 
  slice( 1) %>% 
  ungroup() %>% 
  group_by(treat) %>% 
  summarise(mean = mean(age), sd = sd(age))


demo_age %>% 
  ungroup() %>% 
  group_by(treat, age) %>% 
  summarise(n = sum(age))


demo_age[demo_age$Individnr == 1000, ]

unique(demo_age$age)

demo_age[demo_age$age > 6, ]

ggplot(demo_age, aes(x=age, y = flowering, colour = pop))+
  #geom_boxplot()+
  stat_summary(aes(y = flowering, colour= pop ), fun.y=mean,  geom="line",group=1)
