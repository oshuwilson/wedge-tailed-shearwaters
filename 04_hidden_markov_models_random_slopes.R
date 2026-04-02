#-------------------------------------------------------------------------------
# Fit Hidden Markov Models to tracks
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)
library(foreach)
library(doParallel)
library(hmmTMB)
library(miceRanger)
library(moveHMM)

# define region of interest
this_region <- "reunion"

# define variables based on model selection
if(this_region == "seychelles"){
  vars <- c("depth", "sst", "mld", "wind", "sal")
} 
if(this_region == "reunion"){
  vars <- c("slope", "sst", "wind", "eke", "sstgrad")
}

# load in tracks
tracks <- readRDS("output/extraction/extracted.RDS") %>%
  filter(hmm != "background") %>%
  select(-hmm)

# filter to region of interest
if(this_region == "seychelles"){
  tracks <- tracks %>%
    filter(lat > - 17)
} else if(this_region == "reunion"){
  tracks <- tracks %>%
    filter(lat < - 17)
}

# if reunion, limit to 2016/17 season
if(this_region == "reunion"){
  tracks <- tracks %>%
    filter(date < as_date("2017-07-01"))
}

#-------------------------------------------------------------------------------
# Hidden Markov Models
#-------------------------------------------------------------------------------

# convert tracks to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "epsg:4326")

# convert to a metres projection 
trax <- project(trax, "epsg:27703")
plot(trax, pch = ".")

# return to data frame
trax <- as.data.frame(trax, geom = "XY")

#calculate relocation speed in m/s
trax <- trax %>%
  group_by(id) %>%
  mutate(lag_x = lag(x),
         lag_y = lag(y),
         lag_date = lag(date)) %>%
  ungroup() %>%
  mutate(x_diff = lag_x - x,
         y_diff = lag_y - y,
         date_diff = as.numeric(difftime(date, lag_date, units = "secs"))) %>%
  mutate(ux = x_diff/date_diff,
         vx = y_diff/date_diff) %>%
  mutate(speed = sqrt(ux^2 + vx^2)) %>%
  select(-lag_x, -lag_y, -lag_date, -x_diff, -y_diff, -date_diff, -ux, -vx)

# plot speeds to check
ggplot(trax, aes(x = speed)) +
  geom_histogram() +
  xlim(NA, 17)

# remove anomalous unrealistically fast locations 
trax <- trax %>%
  filter(speed < 17 | is.na(speed))
  
# format data for hmmTMB
trax <- trax %>%
  rename(ID = id) %>%
  mutate(ID = factor(ID))

# log chlorophyll
trax <- trax %>%
  mutate(log_chl = log(chl))

# isolate predictors - don't include current velocity due to collinearity with eddy kinetic energy
preds <- trax %>%
  select(all_of(vars))

#impute missing covariate values
if(sum(is.na(preds)) > 0){
  imp <- miceRanger(preds, m = 1)
  preds <- completeData(imp)[[1]]
}

#re-add imputed data
trax <- trax %>% 
  select(-all_of(vars)) %>%
  bind_cols(preds)

# remove unnecessary columns
trax <- trax %>%
  select(ID, date, x, y, speed, all_of(vars))

# order individual data  
trax <- trax %>%
  arrange(ID, date)

# create hmmTMB object
data <- prepData(trax, 
                 type = "UTM",
                 coordNames = c("x", "y")) #easting/northing formatting

# convert speed to NA when angle is NA - start and end of trips
data <- data %>%
  select(-step) %>%
  mutate(speed = case_when(
    is.na(angle) ~ NA,
    TRUE ~ speed))

#shift covariates up by one index to align with turning angles
shift_up <- function(col){
  c(col[-1], NA)
}
data <- data %>%
  mutate(across(all_of(vars), shift_up))

# make ID a factor
data$ID <- as.factor(data$ID)

# fixed effects and random intercept component of formula
fixed <- paste0("~ ", paste(vars, collapse = " + "), "+ s(ID, bs = 're')")
fixed

# random slope component of formula
slopes <- paste(" s(ID, by = ", paste0("", vars, ""), ", bs = 're')", collapse = " + ")
slopes

# make formula
formula <- as.formula(paste0(fixed, "+", slopes))
formula

# establish hidden process model
hid1 <- MarkovChain$new(data = data, n_states = 2, formula = formula,
                        initial_state = 2) #assume initial state is transit

# define observation distributions
dists <- list(speed = "gamma2", angle = "vm")

# read in par0 values from previous testing
par0 <- readRDS("output/ars/hmm_par0.rds")

# establish observations
obs1 <- Observation$new(data = data, dists = dists, par = par0, n_states = 2)

# setup HMM
hmm1 <- HMM$new(obs = obs1, hid = hid1)

# fit HMM
hmm1$fit(silent = TRUE)

# export HMM
saveRDS(hmm1, paste0("output/hmm/hmm_model_", this_region, "_slopes.RDS"))

# read in hmm
hmm1 <- readRDS(paste0("output/hmm/hmm_model_", this_region, "_slopes.RDS"))

# plot distributions
hmm1$plot_dist()

#function to plot transition probability matrices
source("code/R/tpm.R")

# plot covariate effects for each variable
for(this_var in vars){
  print(this_var)
  
  # plot
  p1 <- tpm(model = hmm1, var = this_var)
  print(p1)
  
  # export plot
  ggsave(paste0("output/hmm/slopes_", this_region, "_", this_var, "_tpm.png"), p1, width = 8, height = 6)
}
