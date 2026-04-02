#-------------------------------------------------------------------------------
# Organise tracking data
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)

#-------------------------------------------------------------------------------
# 1. Seychelles
#-------------------------------------------------------------------------------

# read in tracking data
tracks <- read.csv("Original Files/Latest Data from Dani/wts_sey_rawdata_corrected.csv")

# format date 
tracks <- tracks %>%
  mutate(date = parse_date_time(date, orders = "Ymd HMS"))

# rename and keep key columns
tracks <- tracks %>%
  rename(trip_id = id_trip,
         island = Island,
         dist2col = dist_col,
         sex = Sex) %>%
  select(id, trip_id, date, lat, lon, land, island, dist2col, sex)

# all tracks recorded during incubation
tracks <- tracks %>%
  mutate(stage = "incubation")

# export
saveRDS(tracks, "data/tracks/seychelles.rds")


#-------------------------------------------------------------------------------
# 2. Reunion
#-------------------------------------------------------------------------------

# clean up
rm(list=ls())

# read in tracking data
tracks <- readRDS("Original Files/wts_re_clean_tracks_2015-2019.rds")

# rename and keep key columns
tracks <- tracks %>%
  rename(trip_id = id_trip,
         date = date_gmt,
         lat = plat,
         lon = plon) %>%
  select(id, trip_id, date, lat, lon, sex, stage)

# add island
tracks <- tracks %>%
  mutate(island = "RE")

# format sex
tracks <- tracks %>%
  mutate(sex = case_when(
    sex == "M" ~ "Male",
    sex == "F" ~ "Female",
    sex == "U" ~ NA
  ))

# format stage
tracks <- tracks %>%
  mutate(stage = case_when(
    stage == "inc" ~ "incubation",
    stage == "inc_fail" ~ "incubation failed",
    stage == "early_chick hatching" ~ "early chick-rearing",
    stage == "late_chick" ~ "late chick-rearing"
  ))

# change id to trip id without the trip number (all numbers following .)
tracks <- tracks %>%
  mutate(id = str_replace(trip_id, "\\..*", ""))

# change . in trip_id to _
tracks <- tracks %>%
  mutate(trip_id = str_replace(trip_id, "\\.", "_"))

# read in land
land <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv")

# convert tracks to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "epsg:4326")

# crop land to track extent
land <- crop(land, ext(trax))
plot(land)
plot(trax, pch = ".", add = T)

# add colony location
colony <- data.frame(id = "RE", lon = 55.5686, lat = -21.3750) %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")
plot(colony, col = "darkred", add = T)

# no points fall over land - all land values 0
trax <- trax %>%
  mutate(land = 0)

# calculate distance to colony
trax <- trax %>%
  mutate(dist2col = as.numeric(distance(., colony, unit = "km")))

# convert back to data frame
tracks <- trax %>%
  as.data.frame(geom = "XY") %>%
  rename(lon = x, lat = y)

# re-select columns to preserve same order as seychelles
tracks <- tracks %>%
  select(id, trip_id, date, lat, lon, land, island, dist2col, sex, stage)

# export
saveRDS(tracks, "data/tracks/reunion.rds")


#-------------------------------------------------------------------------------
# 3. Combine together
#-------------------------------------------------------------------------------

# clean up
rm(list=ls())

# read in tracks
seychelles <- readRDS("data/tracks/seychelles.rds")
reunion <- readRDS("data/tracks/reunion.rds")

# combine together
tracks <- bind_rows(seychelles, reunion)

# load land
land <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv")

# convert tracks to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "epsg:4326")

# crop land to track extent
land <- crop(land, ext(trax))

# plot
ggplot() +
  geom_spatvector(data = land) +
  geom_spatvector(data = trax %>% filter(stage == "incubation"), aes(col = island), size = 0.5)

# export
saveRDS(tracks, "data/tracks/all_tracks.rds")
