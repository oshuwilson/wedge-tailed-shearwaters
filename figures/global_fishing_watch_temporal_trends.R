rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(gfwr)
library(terra)
library(tidyverse)
library(tidyterra)
library(sf)

# run this code then enter the following line to setup access key (restart session afterwards)
#usethis::edit_r_environ()
#GFW_TOKEN="eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCIsImtpZCI6ImtpZEtleSJ9.eyJkYXRhIjp7Im5hbWUiOiJKb3NodWEgV2lsc29uIFR1bmEgRmlzaGVyaWVzIiwidXNlcklkIjo1NzkzNiwiYXBwbGljYXRpb25OYW1lIjoiSm9zaHVhIFdpbHNvbiBUdW5hIEZpc2hlcmllcyIsImlkIjo1MDU3LCJ0eXBlIjoidXNlci1hcHBsaWNhdGlvbiJ9LCJpYXQiOjE3NzM4NTM3NDIsImV4cCI6MjA4OTIxMzc0MiwiYXVkIjoiZ2Z3IiwiaXNzIjoiZ2Z3In0.LMRYQeQ5FWE9dahPU8ZA7NDCzcbHian-Ws49lQB80Z7vRD9-8Ilkxndx7orDNuHHkl8bQ0gZtbmNkGvE0uVH_hbriKC96novZdh2ZBbVUmMNNagKky8bvghIoksPuSMzV15w-fy5Bb8hQVkhfGvJ76-J8IQgc3jIytkAfubDXJ2B_k1DgAoIffC52x2knzWumtokdk_wK7wuDcXq6xCvwgrLHbi18ETLcAm5UuAgeJL0gea3x-NyxM2ft-MagX82XTHdiF01CkCycU13Yqs9Kqa6hEQmsHe7GrOjIVDaqVGV-nABA8OVcSRa6voyZ8FQ9WTxv1mcZAPEWuWW8r9k_bXBtREOUvkmAXekQN53tUEIUVTQrvsdG1mEr3MNUodO5hdgVcMC3mq-RSkqk_zwWB8H-bDJDMcuIjDj4jQ8F_HmWSewBsF_NvO7MLAuEd9KsjzJLs2agdZTKyJR3U_Qw2z7Y-fuiOR6cplR5JogOSM8AsOSl5bcY3MxMVOA9Uvn"

# code to retrieve key
#key <- Sys.getenv("GFW_TOKEN")

#-------------------------------------------------------------------------------
# Info for GFW website to get list of vessels
#-------------------------------------------------------------------------------

# get min and max dates of tracks
tracks <- readRDS("data/tracks/all_tracks.rds")
seychelles <- tracks %>% filter(island != "RE")
reunion <- tracks %>% filter(island == "RE") %>%
  filter(date < as_date("2017-07-01") &
           date > as_date("2016-07-01"))
# min(seychelles$date) # 2017-09-26
# max(seychelles$date) # 2017-10-26
# min(reunion$date) # 2016-12-12
# max(reunion$date) # 2017-01-25
# 
# # get min and max lon/lat of tracks
# range(seychelles$lon) # 47 to 61
# range(seychelles$lat) # -17 to 0
# range(reunion$lon) # 45 to 57
# range(reunion$lat) # -29 to -16
# 
# # create bounding boxes
# seychelles_bbox <- ext(47, 61, -17, 0) %>% vect()
# reunion_bbox <- ext(45, 57, -29, -16) %>% vect()
# 
# # export as shapefiles
# writeVector(seychelles_bbox, "data/bounding_boxes/seychelles_bbox.shp")
# writeVector(reunion_bbox, "data/bounding_boxes/reunion_bbox.shp")
# test <- vect("data/bounding_boxes/seychelles_bbox.shp")
# plot(test)
# crs(test)


#-------------------------------------------------------------------------------
# Get vessel times and coordinates for vessels in area of interest
#-------------------------------------------------------------------------------

# 1. Seychelles

# read in shapefiles and convert to sf
seychelles_bbox <- read_sf("data/bounding_boxes/seychelles_bbox.shp")

# for each year
years <- 2016:2025
for(this_year in years){
  print(this_year)
  
  # get fishing effort
  fishing_effort <- gfwr::gfw_ais_fishing_hours(spatial_resolution = "LOW", 
                                                temporal_resolution = "DAILY",
                                                start_date = paste0(this_year, "-09-26"),
                                                end_date = paste0(this_year, "-10-26"),
                                                region_source = "USER_SHAPEFILE",
                                                region = seychelles_bbox,
                                                group_by = "GEARTYPE")
  
  # rename lat and lon
  fishing_effort <- fishing_effort %>%
    rename(lon = Lon, lat = Lat, total_effort = `Apparent Fishing Hours`)
  
  # compute the total for each lat/lon and geartype
  fishing_effort <- fishing_effort %>%
    group_by(lon, lat) %>%
    summarise(total_effort = sum(total_effort)) %>%
    ungroup()
  
  # calibrate
  fishing_effort <- fishing_effort %>% as.data.frame() %>%
    mutate(lon = round(lon / 0.1) * 0.1,
           lat = round(lat / 0.1) * 0.1) 
  
  # create blank array of all 0.1 degree grid cells in bounding box
  grid <- expand.grid(lon = seq(47, 61, by = 0.1), lat = seq(-17, 0, by = 0.1))
  
  # calibrate
  grid <- grid %>%
    mutate(lon = round(lon / 0.1) * 0.1,
           lat = round(lat / 0.1) * 0.1) 
  
  # add apparent fishing hours for each gear type 
  effort_grid <- grid %>% 
    left_join(fishing_effort, by = c("lon", "lat")) %>%           
    select(lon, lat, total_effort) %>%
    replace_na(list(total_effort = 0))
  
  # convert to spatvector
  effort_vect <- effort_grid %>%
    vect(geom = c("lon", "lat"), crs = "epsg:4326")
  
  # rasterise
  effort_rast <- rasterize(effort_vect, rast(ext(47, 61, -17, 0), res = 0.1), field = "total_effort")
  plot(effort_rast)
  
  # assign year
  time(effort_rast) <- as_date(paste0(this_year, "-10-01"))
  
  # join to others
  if(this_year == years[1]){
    all_effort <- effort_rast
  } else {
    all_effort <- c(all_effort, effort_rast)
  }
}

# change layer names
names(all_effort) <- years

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(effort_rast))

# read in colony location
colony <- read.csv("data/colony_coords.csv") %>%
  filter(island == "DA") %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in EEZs and MPAs
eez <- readRDS("data/eez/eez.rds") %>%
  crop(ext(effort_rast))
mpa <- readRDS("data/eez/mpa_2017.rds") %>%
  crop(ext(effort_rast))

# clamp to 75 hours
all_effort <- clamp(all_effort, lower = 0, upper = 75)

# plot
p1 <- ggplot() +
  geom_spatraster(data = all_effort[[1:9]]) +
  geom_spatvector(data = coast, fill = "grey90", colour = NA) +
  geom_spatvector(data = eez, fill = NA, col = "grey90", linewidth = 0.5, linetype = "dashed", alpha = 0.7) +
  geom_spatvector(data = mpa, col = NA, fill = "orange", alpha = 0.7) +
  geom_spatvector(data = colony, size = 3, shape = 17, col = "darkred") +
  scale_fill_viridis_c(trans = "sqrt", na.value = "grey90", name = "Apparent Fishing Effort (hours)",
                       breaks = c(0, 25, 50, 75), labels = c("0", "25", "50", "75+")) +
  facet_wrap(~lyr, ncol = 3) + 
  theme_minimal() +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0))
p1 + ggview::canvas(12, 12)

# export
ggsave("text/figures/seychelles_fishing_effort.png", p1, width = 12, height = 12)



# 2. Reunion

# clean up
rm(list=ls())

# read in shapefiles and convert to sf
reunion_bbox <- read_sf("data/bounding_boxes/reunion_bbox.shp")

# for each year
years <- 2016:2025
for(this_year in years){
  print(this_year)
  
  # get fishing effort
  fishing_effort <- gfwr::gfw_ais_fishing_hours(spatial_resolution = "LOW", 
                                                temporal_resolution = "DAILY",
                                                start_date = paste0(this_year, "-12-12"),
                                                end_date = paste0(this_year+1, "-01-25"),
                                                region_source = "USER_SHAPEFILE",
                                                region = reunion_bbox,
                                                group_by = "GEARTYPE")
  
  # rename lat and lon
  fishing_effort <- fishing_effort %>%
    rename(lon = Lon, lat = Lat, total_effort = `Apparent Fishing Hours`)
  
  # calibrate
  fishing_effort <- fishing_effort %>% as.data.frame() %>%
    mutate(lon = round(lon / 0.1) * 0.1,
           lat = round(lat / 0.1) * 0.1) 
  
  # create blank array of all 0.1 degree grid cells in bounding box
  grid <- expand.grid(lon = seq(45, 57, by = 0.1), lat = seq(-29, -16, by = 0.1))
  
  # calibrate
  grid <- grid %>%
    mutate(lon = round(lon / 0.1) * 0.1,
           lat = round(lat / 0.1) * 0.1) 
  
  # add apparent fishing hours for each gear type 
  effort_grid <- grid %>% 
    left_join(fishing_effort, by = c("lon", "lat")) %>%           
    select(lon, lat, total_effort) %>%
    replace_na(list(total_effort = 0))
  effort_grid$lat %>% unique() %>% sort()
  
  # convert to spatvector
  effort_vect <- effort_grid %>%
    vect(geom = c("lon", "lat"), crs = "epsg:4326")
  
  # rasterise
  effort_rast <- rasterize(effort_vect, rast(ext(45, 57, -29, -16), res = 0.101), field = "total_effort")
  plot(effort_rast)
  
  # assign year
  time(effort_rast) <- as_date(paste0(this_year, "-10-01"))
  
  # join to others
  if(this_year == years[1]){
    all_effort <- effort_rast
  } else {
    all_effort <- c(all_effort, effort_rast)
  }
}

# change layer names
names(all_effort) <- years

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(effort_rast))

# read in colony location
colony <- read.csv("data/colony_coords.csv") %>%
  filter(island == "RE") %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in EEZs
eez <- readRDS("data/eez/eez.rds") %>%
  crop(ext(effort_rast))

# plot
p1 <- ggplot() +
  geom_spatraster(data = all_effort[[1:9]]) +
  geom_spatvector(data = coast, fill = "grey90", colour = NA) +
  geom_spatvector(data = eez, fill = NA, col = "grey90", linewidth = 0.5, linetype = "dashed", alpha = 0.7) +
  #geom_spatvector(data = mpa, col = NA, fill = "orange", alpha = 0.7) +
  geom_spatvector(data = colony, size = 3, shape = 17, col = "darkred") +
  scale_fill_viridis_c(trans = "sqrt", na.value = "grey90", name = "Apparent Fishing Effort (hours)",
                       breaks = c(0, 25, 50, 75), labels = c("0", "25", "50", "75+")) +
  facet_wrap(~lyr, ncol = 3) + 
  theme_minimal() +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0))
p1 + ggview::canvas(12, 12)

# export
ggsave("text/figures/reunion_fishing_effort.png", p1, width = 12, height = 12)
