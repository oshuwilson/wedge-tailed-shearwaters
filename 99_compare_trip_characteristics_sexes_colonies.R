#------------------------------------------------------------------------------------------------------
# Fit linear mixed effects models to compare trip characteristics between sexes and Seychelles colonies
#------------------------------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(nlme) 

# read in trip characteristics
tc <- readRDS("output/trip_chars/trip_characteristics.rds")

# create region variable to join seychelles islands
tc <- tc %>%
  mutate(region = case_when(
    island == "DA" ~ "SY",
    island == "FO" ~ "SY",
    island == "RE" ~ "RE"
  ))

# check that each island has multiple trips per bird
test <- tc %>% group_by(island, id) %>% summarise(n_distinct(trip_id))
# Foquet does not - use normal models for this

# separate each island
da <- tc %>%
  filter(island == "DA")
fo <- tc %>%
  filter(island == "FO")
re <- tc %>%
  filter(island == "RE")


#-------------------------------------------------------------------------------
# Trip Duration
#-------------------------------------------------------------------------------

# sex for each island 
m1_da <- lme(duration ~ sex, random = ~1|id, data = da %>% drop_na(sex), method = "ML")
summary(m1_da) 
m1_fo <- lm(duration ~ sex, random = ~1|id, data = fo %>% drop_na(sex), method = "ML")
summary(m1_fo)
m1_re <- lme(duration ~ sex, random = ~1|id, data = re %>% drop_na(sex), method = "ML")
summary(m1_re) 

# compare trip duration across colonies
m1_island <- lme(duration ~ island, random = ~1|id, data = tc, method = "ML")
summary(m1_island) # no significant differences between islands


#-------------------------------------------------------------------------------
# Max Distance
#-------------------------------------------------------------------------------

# clean up
rm(list = setdiff(ls(), c("tc", "da", "fo", "re")))

# sex for each island 
m1_da <- lme(max_dist ~ sex, random = ~1|id, data = da %>% drop_na(sex), method = "ML")
summary(m1_da) 
m1_fo <- lm(max_dist ~ sex, random = ~1|id, data = fo %>% drop_na(sex), method = "ML")
summary(m1_fo)
m1_re <- lme(max_dist ~ sex, random = ~1|id, data = re %>% drop_na(sex), method = "ML")
summary(m1_re) 

# compare trip max_dist across colonies
m1_island <- lme(max_dist ~ island, random = ~1|id, data = tc, method = "ML")
summary(m1_island) # no significant differences between islands

#-------------------------------------------------------------------------------
# Path Distance
#-------------------------------------------------------------------------------

# clean up
rm(list = setdiff(ls(), c("tc", "da", "fo", "re")))

# sex for each island 
m1_da <- lme(path_dist ~ sex, random = ~1|id, data = da %>% drop_na(sex), method = "ML")
summary(m1_da) 
m1_fo <- lm(path_dist ~ sex, random = ~1|id, data = fo %>% drop_na(sex), method = "ML")
summary(m1_fo) 
m1_re <- lme(path_dist ~ sex, random = ~1|id, data = re %>% drop_na(sex), method = "ML")
summary(m1_re) 

# compare trip path_dist across colonies
m1_island <- lme(path_dist ~ island, random = ~1|id, data = tc, method = "ML")
summary(m1_island) # no significant differences between islands


#-------------------------------------------------------------------------------
# Average Speed
#-------------------------------------------------------------------------------

# clean up
rm(list = setdiff(ls(), c("tc", "da", "fo", "re")))

# sex for each island 
m1_da <- lme(avg_speed ~ sex, random = ~1|id, data = da %>% drop_na(sex), method = "ML")
summary(m1_da) 
m1_fo <- lm(avg_speed ~ sex, random = ~1|id, data = fo %>% drop_na(sex), method = "ML")
summary(m1_fo)
m1_re <- lme(avg_speed ~ sex, random = ~1|id, data = re %>% drop_na(sex), method = "ML")
summary(m1_re) 

# compare trip avg_speed across colonies
m1_island <- lme(avg_speed ~ island, random = ~1|id, data = tc, method = "ML")
summary(m1_island) # no significant differences between islands
