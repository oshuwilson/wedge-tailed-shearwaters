#-------------------------------------------------------------------------------
# Fit Hidden Markov Models and Move Persistence Models to tracks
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
library(moveHMM)

# load in tracks
tracks <- readRDS("data/tracks/all_tracks.rds")

# limit to incubation
tracks <- tracks %>%
  filter(stage == "incubation")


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

# remove three anomalous unrealistically fast locations 
trax <- trax %>%
  filter(speed < 17 | is.na(speed))
  
# format data for hmmTMB
trax <- trax %>%
  rename(ID = id) %>%
  mutate(ID = factor(ID))

# covariate-free dataframe
cov_free <- trax %>%
  select(ID, x, y, date, speed)

# create hmmTMB object
data <- prepData(cov_free, 
                 type = "UTM") #easting/northing formatting

# convert speed to NA when angle is NA - start and end of trips
data <- data %>%
  select(-step) %>%
  mutate(speed = case_when(
    is.na(angle) ~ NA,
    TRUE ~ speed))

# establish hidden process model
hid1 <- MarkovChain$new(data = data, n_states = 2, 
                        initial_state = 2) #assume initial state is transit

# define observation distributions
dists <- list(speed = "gamma2", angle = "vm")

# visualise swimming speeds for initial estimates
hist(data$speed)
hist(data$angle)

# for reproducibility 
set.seed(777)

# list for Par0 values
all_pars <- list()

# null variable for loglikelihood results
all_llk <- NULL

# number of tries with different starting values
niter <- 25

# set up parallelisation
cl <- makePSOCKcluster(10)
registerDoParallel(cl)

# loop through iterations
all_hmm <- foreach(i = 1:niter, .packages = "hmmTMB") %dopar% {
  
  # this iteration
  iter <- i
  
  # speed mean
  spdMean0 <- runif(2, 
                    min = c(0.2, 2),
                    max = c(1, 5))
  
  # speed sd
  spdSd0 <- runif(2, 
                  min = c(0.2, 1),
                  max = c(0.5, 3))
  
  # turning angle mean
  angleMean0 <- c(0,0)
  
  # turning angle concentration
  angleConc0 <- runif(2, 
                      min = c(0.5, 5),
                      max = c(2, 15))
  
  # combine together
  speed <- list(mean = spdMean0, sd = spdSd0)
  angle <- list(mu = angleMean0, kappa = angleConc0)
  par0 <- list(speed = speed, angle = angle)
  
  # establish observations
  obs1 <- Observation$new(data = data, dists = dists, par = par0, n_states = 2)
  
  # setup HMM
  hmm1 <- HMM$new(obs = obs1, hid = hid1)
  
  # fit HMM
  hmm1$fit(silent = TRUE)
  
  # return HMM
  return(hmm1)
  
}

# stop parallelisation
stopCluster(cl)

# identify the best model by maximum log-likelihood (often multiple best due to numerical stability)
all_llk <- NULL
for(i in 1:niter){
  this_hmm <- all_hmm[[i]]
  this_llk <- this_hmm$llk()
  loglk <- data.frame(loglike = this_llk, iteration = i)
  all_llk <- bind_rows(all_llk, loglk)
}

top_model <- all_llk %>% 
  arrange(desc(loglike)) %>%
  slice(1) %>%
  pull(iteration)

# get corresponding best HMM to use par0s later
top_hmm <- all_hmm[[top_model]]

# remove all_hmm for processing
rm(all_hmm)

# plot the flight speed and turning angle distributions
dist_plots <- top_hmm$plot_dist()

# modify dist plots
speed_plot <- dist_plots[[1]] +
  labs(x = "Flight Speed (m/s)", y = "Density") +
  scale_color_manual(labels = c("ARS", "Transit", "Total"), values = c("steelblue4", "darkred", "black"),
                     name = "State") +
  scale_linetype_manual(labels = c("ARS", "Transit", "Total"), values = c("solid", "solid", "dashed"),
                        name = "State") 
speed_plot

angle_plot <- dist_plots[[2]] +
  labs(x = "Turning Angle (radians)", y = "Density") +
  scale_color_manual(labels = c("ARS", "Transit", "Total"), values = c("steelblue4", "darkred", "black"),
                     name = "State") +
  scale_linetype_manual(labels = c("ARS", "Transit", "Total"), values = c("solid", "solid", "dashed"),
                        name = "State")
angle_plot

# extract par0 values from top model
top_obs <- top_hmm$obs()
top_par <- top_obs$par()[,,1]

# extract individual components
spdMean0 <- as.numeric(top_par[1,])
spdSD0 <- as.numeric(top_par[2,])
angleMean0 <- as.numeric(top_par[3,])
angleConc0 <- as.numeric(top_par[4,])

# combine together
speed <- list(mean = spdMean0, sd = spdSD0)
angle <- list(mu = angleMean0, kappa = angleConc0)
par0 <- list(speed = speed, angle = angle)

# get predicted hidden states
trax$state <- top_hmm$viterbi()
trax <- trax %>%
  mutate(state = case_when(
    .$state == 1 ~ "ARS",
    .$state == 2 ~ "Transit"
  ))

#convert to terra
terr <- trax %>%
  as.data.frame() %>%
  vect(geom = c("x", "y"), crs = "epsg:27703")

# project to lat-lon
terr <- project(terr, "epsg:4326")

# plot
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(terr))
p1 <- ggplot() +
  geom_spatvector(data = coast, fill = "lightgrey") +
  geom_spatvector(data = terr, aes(colour = state), size = 0.5) +
  scale_colour_manual(values = c("ARS" = "steelblue4", "Transit" = "darkred")) +
  theme_minimal() +
  labs(colour = "State") 
p1 + ggview::canvas(8, 10)

# get final tracks with HMM states
hmm_tracks <- terr %>% 
  as.data.frame(geom = "XY") %>%
  rename(lon = x, lat = y, hmm = state) 

# export with HMM states
saveRDS(hmm_tracks, "output/ars/hmm_tracks.rds")

# export par0 values for use in future models
saveRDS(par0, "output/ars/hmm_par0.rds")

# export plot
ggsave("output/ars/hmm_plot.png", p1, width = 8, height = 10, dpi = 300)

# export distribution plots
dist_plots <- cowplot::plot_grid(speed_plot, angle_plot, ncol = 1, labels = "AUTO")
dist_plots + ggview::canvas(8, 12)
ggsave("output/ars/hmm_speed_dist.png", speed_plot, width = 8, height = 6, dpi = 300)
ggsave("output/ars/hmm_angle_dist.png", angle_plot, width = 8, height = 6, dpi = 300)
ggsave("output/ars/hmm_dist_plots.png", dist_plots, width = 8, height = 12, dpi = 300)
