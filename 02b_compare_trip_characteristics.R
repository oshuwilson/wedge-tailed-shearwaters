#-------------------------------------------------------------------------------
# Plot Trip Characteristics
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(cowplot)
library(nlme)

# read in data
data <- readRDS("output/trip_chars/trip_characteristics.rds")

# create region labels
data <- data %>%
  mutate(region = case_when(
    island == "RE" ~ "Réunion",
    island != "RE" ~ "Seychelles"))

# create the variance structure object
vindent <- varIdent(form=~1|region)

#-------------------------------------------------------------------------------
# Max Distance
#-------------------------------------------------------------------------------

# fit linear mixed-effects model
m1 <- lme(max_dist ~ region, random = ~1|id, data = data, method = "ML",
          weights = vindent)
summary(m1)

# fit null model for comparison
m0 <- lme(max_dist ~ 1, random = ~1|id, data = data, method = "ML")
anova(m1, m0)


#-------------------------------------------------------------------------------
# Duration
#-------------------------------------------------------------------------------

# fit linear mixed-effects model
m1 <- lme(duration ~ region, random = ~1|id, data = data, method = "ML",
          weights = vindent)
summary(m1)

# fit null model for comparison
m0 <- lme(duration ~ 1, random = ~1|id, data = data, method = "ML",
          weights = vindent)
anova(m1, m0)


#-------------------------------------------------------------------------------
# Path Distance
#-------------------------------------------------------------------------------

# fit linear mixed-effects model
m1 <- lme(path_dist ~ region, random = ~1|id, data = data, method = "ML",
          weights = vindent)
summary(m1)

# fit null model for comparison
m0 <- lme(path_dist ~ 1, random = ~1|id, data = data, method = "ML",
          weights = vindent)
anova(m1, m0)


#-------------------------------------------------------------------------------
# Average Speed
#-------------------------------------------------------------------------------

# fit linear mixed-effects model
m1 <- lme(avg_speed ~ region, random = ~1|id, data = data, method = "ML",
          weights = vindent)
summary(m1)

# fit null model for comparison
m0 <- lme(avg_speed ~ 1, random = ~1|id, data = data, method = "ML",
          weights = vindent)
anova(m1, m0)
