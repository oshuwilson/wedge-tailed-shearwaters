#-------------------------------------------------------------------------------
# Visualise tracks over satellite data
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)
library(grec)

# read in tracks for incubation
tracks <- readRDS("data/tracks/all_tracks.rds") %>%
  filter(stage == "incubation")

# split into seychelles and reunion
seychelles <- tracks %>% 
  filter(island != "RE")
reunion <- tracks %>% 
  filter(island == "RE")

# define spatial extents
range(seychelles$lat)
range(seychelles$lon)
ext_seychelles <- ext(47, 61, -16, 0)

range(reunion$lat)
range(reunion$lon)
ext_reunion <- ext(46, 56, -28, -19)

# get lists of unique dates 
dates_seychelles <- unique(as_date(seychelles$date)) %>%
  sort()
dates_reunion <- unique(as_date(reunion$date)) %>%
  sort()

# convert tracks to vector objects
seychelles <- vect(seychelles, geom = c("lon", "lat"), crs = "EPSG:4326")
reunion <- vect(reunion, geom = c("lon", "lat"), crs = "EPSG:4326")

#-------------------------------------------------------------------------------
# Seychelles
#-------------------------------------------------------------------------------

# read in daily sst data for 2017
sst <- rast("E:/Satellite_Data/daily/sst/sst_2017.nc")

# limit to appropriate dates
sst <- sst[[as_date(time(sst)) %in% dates_seychelles]]

# crop to seychelles extent
sst <- crop(sst, ext_seychelles)

# test plot
ggplot() +
  geom_spatraster(data = sst[[c(7, 14, 21, 28)]]) +
  geom_spatvector(data = seychelles, size = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal() +
  facet_wrap(~lyr)

# looks quite like these birds are feeding in frontal regions
# plot hour by hour

# round track dates to the nearest hour
seychelles <- seychelles %>%
  mutate(date_rounded = round(date, units = "hours"))

# list all unique hours
hours <- unique(seychelles$date_rounded) %>%
  sort()

# for each hour
for(i in 1:length(hours)) {
  # define hour
  this_hour <- hours[i]
  print(paste0(i, "/", length(hours)))
  
  # limit sst to this hour
  sst_hour <- sst[[as_date(time(sst)) == as_date(this_hour)]]
  
  # limit tracks to this hour
  tracks_hour <- seychelles %>%
    filter(date_rounded == this_hour)
  
  # plot
  p1 <- ggplot() +
    geom_spatraster(data = sst_hour) +
    geom_spatvector(data = tracks_hour, size = 1) +
    scale_fill_viridis_c() +
    theme_minimal() +
    labs(title = this_hour)
  
  # convert i to a 3-digit number for file naming
  i_padded <- str_pad(i, width = 3, pad = "0")
  
  # export 
  ggsave(paste0("exploration/animations/seychelles_sst/seys_", i_padded, ".png"), p1, width = 8, height = 6)
}

# read in ssh
ssh <- rast("E:/Satellite_Data/daily/ssh/ssh_2017.nc")

# limit to appropriate dates
ssh <- ssh[[as_date(time(ssh)) %in% dates_seychelles]]

# crop to seychelles extent
ssh <- crop(ssh, ext_seychelles)

# test plot
ggplot() +
  geom_spatraster(data = ssh[[14]]) +
  geom_spatvector(data = seychelles, size = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal() +
  facet_wrap(~lyr)

#calculate sst gradients using Belkin O'Reilly contextual median filter
hgrad <- getGradients(sst[[10]], method = "BelkinOReilly2009")
plot(hgrad)
plot(seychelles, col = "white", add = T, pch = ".")

#identify fronts using classification
m <- c(-Inf, 0.75, 0,
       0.75, Inf, 1)
m <- matrix(m, ncol = 3, byrow = TRUE)
class <- classify(hgrad, m)
plot(class)
plot(seychelles, col = "white", add = T)

# read in chlorophyll
chl <- rast("E:/Satellite_Data/daily/chl/resampled/chl_2017_resampled.nc")

# limit to appropriate dates
chl <- chl[[as_date(time(chl)) %in% dates_seychelles]]

# crop to seychelles extent
chl <- crop(chl, ext_seychelles)

# test plot
ggplot() +
  geom_spatraster(data = chl[[c(7, 14, 21, 28)]]) +
  geom_spatvector(data = seychelles, size = 0.5, alpha = 0.5) +
  scale_fill_viridis_c(trans = "log") +
  theme_minimal() +
  facet_wrap(~lyr)


# read in depth
depth <- rast("E:/Satellite_Data/static/depth/depth.nc")

# crop to seychelles extent
depth <- crop(depth, ext_seychelles)

# test plot
ggplot() +
  geom_spatraster(data = depth) +
  geom_spatvector(data = seychelles, size = 0.5, alpha = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal()

# read in slope
slope <- rast("E:/Satellite_Data/static/slope/slope.nc")

# crop to seychelles extent
slope <- crop(slope, ext_seychelles)

# test plot
ggplot() +
  geom_spatraster(data = slope) +
  geom_spatvector(data = seychelles, size = 0.5, alpha = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal()


#-------------------------------------------------------------------------------
# Reunion
#-------------------------------------------------------------------------------

# remove all objects from Seychelles processing
rm(list = setdiff(ls(), c("reunion", "ext_reunion", "dates_reunion")))

# most data come from 2016/17 incubation period
reunion %>%
  group_by(year(date %>% round("years"))) %>%
  summarise(n()) %>%
  as.data.frame()

# limit tracks to these dates
reunion <- reunion %>%
  filter(as_date(date) >= as_date("2016-12-01") & 
           as_date(date) <= as_date("2017-02-28"))

# read in sst for 2016 and 2017 and combine
sst_2016 <- rast("E:/Satellite_Data/daily/sst/sst_2016.nc")
sst_2017 <- rast("E:/Satellite_Data/daily/sst/sst_2017.nc")
sst <- c(sst_2016[[as_date(time(sst_2016)) %in% dates_reunion]], 
         sst_2017[[as_date(time(sst_2017)) %in% dates_reunion]])
rm(sst_2016, sst_2017)

# crop to reunion extent
sst <- crop(sst, ext_reunion)

# test plot
ggplot() +
  geom_spatraster(data = sst[[c(7, 14, 21, 28)]]) +
  geom_spatvector(data = reunion, size = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal() +
  facet_wrap(~lyr)

# round track dates to the nearest hour
reunion <- reunion %>%
  mutate(date_rounded = round(date, units = "hours"))

# list all unique hours
hours <- unique(reunion$date_rounded) %>%
  sort()

# for each hour
for(i in 1:length(hours)) {
  # define hour
  this_hour <- hours[i]
  print(paste0(i, "/", length(hours)))
  
  # limit sst to this hour
  sst_hour <- sst[[as_date(time(sst)) == as_date(this_hour)]]
  
  # limit tracks to this hour
  tracks_hour <- reunion %>%
    filter(date_rounded == this_hour)
  
  # plot
  p1 <- ggplot() +
    geom_spatraster(data = sst_hour) +
    geom_spatvector(data = tracks_hour, size = 1) +
    scale_fill_viridis_c() +
    theme_minimal() +
    labs(title = this_hour)
  
  # convert i to a 3-digit number for file naming
  i_padded <- str_pad(i, width = 3, pad = "0")
  
  # export 
  ggsave(paste0("exploration/animations/reunion_sst/reun_", i_padded, ".png"), p1, width = 8, height = 6)
}

# read in ssh for 2016 and 2017 and combine
ssh_2016 <- rast("E:/Satellite_Data/daily/ssh/ssh_2016.nc")
ssh_2017 <- rast("E:/Satellite_Data/daily/ssh/ssh_2017.nc")
ssh <- c(ssh_2016[[as_date(time(ssh_2016)) %in% dates_reunion]], 
         ssh_2017[[as_date(time(ssh_2017)) %in% dates_reunion]])
rm(ssh_2016, ssh_2017)

# crop to reunion extent
ssh <- crop(ssh, ext_reunion)

# test plot
ggplot() +
  geom_spatraster(data = ssh[[14]]) +
  geom_spatvector(data = reunion, size = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal() +
  facet_wrap(~lyr)

#calculate sst gradients using Belkin O'Reilly contextual median filter
hgrad <- getGradients(sst[[21]], method = "BelkinOReilly2009")
plot(hgrad)
plot(reunion, col = "white", add = T, pch = ".")

#identify fronts using classification
m <- c(-Inf, 0.75, 0,
       0.75, Inf, 1)
m <- matrix(m, ncol = 3, byrow = TRUE)
class <- classify(hgrad, m)
plot(class)
plot(seychelles, col = "white", add = T)

# read in chlorophyll for 2016 and 2017 and combine
chl_2016 <- rast("E:/Satellite_Data/daily/chl/resampled/chl_2016_resampled.nc")
chl_2017 <- rast("E:/Satellite_Data/daily/chl/resampled/chl_2017_resampled.nc")
chl <- c(chl_2016[[as_date(time(chl_2016)) %in% dates_reunion]], 
         chl_2017[[as_date(time(chl_2017)) %in% dates_reunion]])
rm(chl_2016, chl_2017)

# crop to reunion extent
chl <- crop(chl, ext_reunion)

# test plot
ggplot() +
  geom_spatraster(data = chl[[c(7, 14, 21, 28)]]) +
  geom_spatvector(data = reunion, size = 0.5, alpha = 0.5) +
  scale_fill_viridis_c(trans = "log") +
  theme_minimal() +
  facet_wrap(~lyr)

# read in depth
depth <- rast("E:/Satellite_Data/static/depth/depth.nc")

# crop to reunion extent
depth <- crop(depth, ext_reunion)

# test plot
ggplot() +
  geom_spatraster(data = depth) +
  geom_spatvector(data = reunion, size = 0.5, alpha = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal()

# read in slope
slope <- rast("E:/Satellite_Data/static/slope/slope.nc")

# crop to reunion extent
slope <- crop(slope, ext_reunion)

# test plot
ggplot() +
  geom_spatraster(data = slope) +
  geom_spatvector(data = reunion, size = 0.5, alpha = 0.5) +
  scale_fill_viridis_c() +
  theme_minimal()
