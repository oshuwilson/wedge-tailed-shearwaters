#-------------------------------------------------------------------------------
# Hidden Markov Model Selection
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)
library(aniMotum)
library(foreach)
library(doParallel)
library(hmmTMB)
library(miceRanger)
library(moveHMM)

# define region of interest
this_region <- "seychelles"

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
# Data Preparation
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
  select(depth, slope, sst, mld, eke, log_chl, sstgrad, sal, wind)

#impute missing covariate values
if(sum(is.na(preds)) > 0){
  imp <- miceRanger(preds, m = 1)
  preds <- completeData(imp)[[1]]
}

#re-add imputed data
trax <- trax %>% 
  select(-c(depth, slope, sst, mld, sal, curr, eke, log_chl, sstgrad, wind)) %>%
  bind_cols(preds)

# remove unnecessary columns
trax <- trax %>%
  select(-c(uo, vo, chl))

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


#-------------------------------------------------------------------------------
# Model Selection
#-------------------------------------------------------------------------------

# list of all candidate variables
vars <- c("depth", "slope", "sst", "mld", "eke", "log_chl", "sstgrad", "sal", "wind")

# create all combinations of variables
var_combos <- unlist(lapply(1:length(vars), function(x) combn(vars, x, simplify = FALSE)), recursive = FALSE)

# only include combos with up to 5 predictors to avoid overfitting
# var_combos <- var_combos[lengths(var_combos) <= 5]

# include blank model
var_combos <- c(list(c()), var_combos)

# set up parallel processing
cl <- makeCluster(10)
registerDoParallel(cl)

# fit models in parallel
model_fits <- foreach(i = 1:length(var_combos), .packages = "hmmTMB", .combine = "rbind") %dopar% {
  
  # define formula for current model
  if(length(var_combos[[i]]) == 0){
    formula <- ~1
  } else {
    formula <- as.formula(paste("~", paste(var_combos[[i]], collapse = "+ ")))
  }
  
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
  
  # get model AIC
  AICc <- hmm1$AIC_conditional()
  AICm <- hmm1$AIC_marginal()
  llk <- hmm1$llk()
  
  # get predictor combo
  predictors <- var_combos[[i]]
  
  # convert predictors to string for table
  predictors <- paste(predictors, collapse = ", ")
  
  # create table
  if(i == 1){
    performance <- data.frame(
      predictors = "none",
      AICc = AICc,
      AICm = AICm,
      llk = llk
    )
  } else {
    performance <- data.frame(
      predictors = predictors,
      AICc = AICc,
      AICm = AICm,
      llk = llk
    )
  }
  
  # return performance table
  return(performance)
  
}

# end parallelisation
stopCluster(cl)

# arrange by AIC
model_fits <- model_fits %>%
  arrange(AICc)

# retain any models within 2 of lowest AIC and the null model
best_models <- model_fits %>%
  filter(AICc <= min(AICc) + 2 | predictors == "none") %>%
  arrange(-llk)

# export model performance tables
saveRDS(model_fits, paste0("output/hmm/", this_region, "_model_fits_2.RDS"))
saveRDS(best_models, paste0("output/hmm/", this_region, "_best_models_2.RDS"))
