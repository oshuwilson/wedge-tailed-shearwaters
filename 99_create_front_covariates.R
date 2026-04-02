#-------------------------------------------------------------------------------
# Create Frontal Metrics
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)
library(grec)
library(rnaturalearth)

# read in tracks for incubation
tracks <- readRDS("data/tracks/all_tracks.rds") %>%
  filter(stage == "incubation")

# define spatial extent
range(tracks$lon)
range(tracks$lat)
e <- ext(42, 66, -28, 0)

# get list of unique dates of tracks
dates <- unique(as_date(tracks$date)) %>%
  sort()
plot(dates)

# list of unique years of tracks
years <- unique(year(dates))
years


#-------------------------------------------------------------------------------
# Sea Surface Temperature Fronts
#-------------------------------------------------------------------------------

# get list of SST raster files
sst_files <- list.files("E:/Satellite_Data/daily/sst", full.names = T)

# limit to years of interest
sst_files <- sst_files[grep(paste(years, collapse = "|"), sst_files)]

# for each file
for(i in 1:length(sst_files)){
  print(i)
  file <- sst_files[i]
  
  # read in raster
  sst_yr <- rast(file)
  
  # limit to dates of interest
  sst_yr <- sst_yr[[as_date(time(sst_yr)) %in% dates]]
  
  # crop to area of interest
  sst_yr <- crop(sst_yr, e)
  
  # join to other years
  if(i == 1) {
    sst <- sst_yr
  } else {
    sst <- c(sst, sst_yr)
  }
}

# calculate sst gradients using Belkin O'Reilly contextual median filter
hgrad <- getGradients(sst, method = "BelkinOReilly2009")
plot(hgrad[[1]])

# export hgrad
writeRaster(hgrad, "output/rasters/sstgrad.tif", overwrite = T)

# experiment with different thresholds to identify fronts
plot(hgrad[[1]] > 0.25)
plot(hgrad[[1]] > 0.5)
plot(hgrad[[1]] > 0.6)
plot(hgrad[[1]] > 0.75)

# 0.5 preserves most frontal structures around Seychelles and Reunion
# check for other layers
plot(hgrad[[c(20, 40, 60, 80)]] > 0.5)

# apply this threshold to all layers
fronts <- hgrad > 0.5

# assign CRS to fronts to enable distance calculation
crs(fronts) <- "EPSG:4326"

# calculate distance to front - loop over layers due to gridDist function
for(i in 1:nlyr(fronts)){
  print(i)
  dist <- gridDist(fronts[[i]], target = 1, scale = 1000)
  
  # join to other layers
  if(i == 1) {
    dist_to_front <- dist
  } else {
    dist_to_front <- c(dist_to_front, dist)
  }
}

# export dist_to_front raster
writeRaster(dist_to_front, "output/rasters/dist_to_sst_front.tif", overwrite = T)


#-------------------------------------------------------------------------------
# Chlorophyll Fronts
#-------------------------------------------------------------------------------

# clean up
rm(list = setdiff(ls(), c("years", "dates", "e", "tracks")))

# list of chlorophyll raster files
chl_files <- list.files("E:/Satellite_Data/daily/chl/resampled", full.names = T,
                        pattern = "*resampled.nc")

# limit to years of interest
chl_files <- chl_files[grep(paste(years, collapse = "|"), chl_files)]

# for each file
for(i in 1:length(chl_files)){
  print(i)
  file <- chl_files[i]
  
  # read in raster
  chl_yr <- rast(file)
  
  # limit to dates of interest
  chl_yr <- chl_yr[[as_date(time(chl_yr)) %in% dates]]
  
  # crop to area of interest
  chl_yr <- crop(chl_yr, e)
  
  # join to other years
  if(i == 1) {
    chl <- chl_yr
  } else {
    chl <- c(chl, chl_yr)
  }
}

# calculate chlorophyll gradients using Belkin O'Reilly contextual median filter
hgrad_chl <- getGradients(log(chl), method = "BelkinOReilly2009")
plot(hgrad_chl[[1]])

# experiment with different thresholds to identify fronts
plot(hgrad_chl[[1]] > 0.25)
plot(hgrad_chl[[1]] > 0.5)
plot(hgrad_chl[[1]] > 0.75)
plot(hgrad_chl[[1]] > 1)

# again 0.5 seems to preserve most frontal structures around Seychelles and Reunion
plot(hgrad_chl[[c(20, 40, 60, 80)]] > 0.5)

# apply this threshold to all layers
fronts_chl <- hgrad_chl > 0.5

# assign CRS to fronts to enable distance calculation
crs(fronts_chl) <- "EPSG:4326"

# calculate distance to front - loop over layers due to gridDist function
for(i in 1:nlyr(fronts_chl)){
  print(i)
  dist <- gridDist(fronts_chl[[i]], target = 1, scale = 1000)
  
  # join to other layers
  if(i == 1) {
    dist_to_front_chl <- dist
  } else {
    dist_to_front_chl <- c(dist_to_front_chl, dist)
  }
}
plot(dist_to_front_chl[[1:12]])

# export dist_to_front_chl raster
writeRaster(dist_to_front_chl, "output/rasters/dist_to_chl_front.tif", overwrite = T)
