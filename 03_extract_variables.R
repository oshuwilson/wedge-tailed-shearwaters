#-------------------------------------------------------------------------------
# Extract Environmental Variables
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)

# load in tracks with behavioural states
tracks <- readRDS("output/ars/hmm_tracks.rds") %>%
  rename(id = ID)


#-------------------------------------------------------------------------------
# Background Sampling
#-------------------------------------------------------------------------------

# convert tracks to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "EPSG:4326")

# split into Seychelles and Reunion
seychelles <- trax %>% filter(island != "RE")
reunion <- trax %>% filter(island == "RE")

# create minimum convex hulls for each island group
seychelles_hull <- convHull(seychelles)
plot(seychelles, pch = ".")
plot(seychelles_hull, add = TRUE)

reunion_hull <- convHull(reunion)
plot(reunion, pch = ".")
plot(reunion_hull, add = TRUE)

# read in coastline for this area
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(trax))

# erase coast from hulls to create sampling area
seychelles_hull <- erase(seychelles_hull, coast)
reunion_hull <- erase(reunion_hull, coast)

# sample 30000 random points in each hull
seychelles_bg <- spatSample(seychelles_hull, size = 30000)
reunion_bg <- spatSample(reunion_hull, size = 30000)

# sample dates and ids proportionately from tracking data
seychelles_bg$date <- sample(seychelles$date, size = nrow(seychelles_bg), replace = T)
seychelles_bg$id <- sample(seychelles$id, size = nrow(seychelles_bg), replace = T)

reunion_bg$date <- sample(reunion$date, size = nrow(reunion_bg), replace = T)
reunion_bg$id <- sample(reunion$id, size = nrow(reunion_bg), replace = T)

# combine tracks with background points
seychelles <- rbind(seychelles %>% select(id, date, hmm), seychelles_bg %>% select(id, date) %>% mutate(hmm = "background"))
reunion <- rbind(reunion %>% select(id, date, hmm), reunion_bg %>% select(id, date) %>% mutate(hmm = "background"))

# export for future use
saveRDS(seychelles, "output/extraction/seychelles_prep.rds")
saveRDS(reunion, "output/extraction/reunion_prep.rds")


#-------------------------------------------------------------------------------
# Extract environmental variables
#-------------------------------------------------------------------------------

# clean up 
rm(list=ls())

# load in dynamic extraction function
source("code/R/dynamic_extract.R")

# read in prepared data
seychelles <- readRDS("output/extraction/seychelles_prep.rds")
reunion <- readRDS("output/extraction/reunion_prep.rds")

# combine together
data <- rbind(seychelles, reunion)

# read in static variables
depth <- rast("E:/Satellite_Data/static/depth/depth.nc")
slope <- rast("E:/Satellite_Data/static/slope/slope.nc")

# extract static variables
data$depth <- extract(depth, data, ID = F)
data$slope <- extract(slope, data, ID = F)

# extract dynamic variables
data <- dynamic_extract("sst", data)
data <- dynamic_extract("mld", data)
data <- dynamic_extract("sal", data)
data <- dynamic_extract("uo", data)
data <- dynamic_extract("vo", data)

# create current metrics
data$curr <- sqrt((data$uo^2) + (data$vo^2))
data$eke <- 0.5 * ((data$uo^2) + (data$vo^2))

# get chlorophyll with unique function
data <- dynamic_chlorophyll(tracks = data)

# get dist2front with unique function
data <- dynamic_front_dist(tracks = data)

# get sstgrad with unique function
data <- dynamic_sstgrad(tracks = data)

# get wind with unique function
seychelles <- data %>% filter(id %in% unique(seychelles$id))
reunion <- data %>% filter(id %in% unique(reunion$id))

seychelles <- dynamic_wind(tracks = seychelles, region = "seychelles")
reunion <- dynamic_wind(tracks = reunion, region = "reunion")
data <- rbind(seychelles, reunion)

# convert back to dataframe
data <- as.data.frame(data, geom = "XY") %>%
  rename(lon = x, lat = y)

# remove NA depth values (all other covariates will be NA)
#data <- data %>% drop_na(depth)

# export data 
saveRDS(data, "output/extraction/extracted.RDS")
