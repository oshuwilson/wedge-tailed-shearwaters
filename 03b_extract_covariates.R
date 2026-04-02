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

# convert tracks to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "EPSG:4326")

# split into Seychelles and Reunion
seychelles <- trax %>% filter(island != "RE")
reunion <- trax %>% filter(island == "RE")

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

# rejoin datasets
data <- rbind(seychelles, reunion)

# convert back to dataframe
data <- as.data.frame(data, geom = "XY") %>%
  rename(lon = x, lat = y)

# export data 
saveRDS(data, "output/extraction/extracted.RDS")
