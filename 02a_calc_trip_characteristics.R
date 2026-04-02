#-------------------------------------------------------------------------------
# Calculate Foraging Trip Characteristics
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)

# read in tracks
tracks <- readRDS("data/tracks/all_tracks.rds")

# limit to incubation of the relevant seasons
tracks <- tracks %>%
  filter(stage == "incubation") %>%
  filter(island != "RE" | date < as_date("2017-07-01"))

# remove incomplete trips
tracks <- tracks %>% 
  filter(!trip_id %in% c("WTS_RE_DEC2016_25_1", "WTS_SY_OCT2017_W020_1"))

# convert to SpatVector
trax <- vect(tracks, geom=c("lon", "lat"), crs="EPSG:4326")

# trip duration
trip_duration <- tracks %>%
  group_by(trip_id) %>%
  summarise(duration = as.numeric(max(date) - min(date), units="days")) %>%
  ungroup()

# max distance from the colony
max_distance <- tracks %>%
  group_by(trip_id) %>%
  summarise(max_dist = max(dist2col)) %>%
  ungroup()

# distance travelled (convert to lines fist)
inds <- unique(trax$trip_id)
lines <- lapply(inds, function(ind) {
  ind_trax <- trax[trax$trip_id == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$ind <- ind
  return(ind_line)
})
lines <- vect(lines)

# now calculate path distance
path_dist <- data.frame(
  trip_id = lines$ind,
  path_dist = perim(lines)/1000
)

#flight speeds between successive locations
trax2 <- project(trax, "epsg:27703")
plot(trax2, pch = ".")

# return to data frame
trax2 <- as.data.frame(trax2, geom = "XY")

# compute speeds
trax2 <- trax2 %>%
  group_by(trip_id) %>%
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
  select(-lag_x, -lag_y, -x_diff, -lag_date, -y_diff, -ux, -vx) %>%
  filter(speed < 17)

# limit to date_diffs under 5 hours
trax2 <- trax2 %>%
  filter(date_diff < 5*3600)

# calculate average speed per trip
avg_speed <- trax2 %>%
  group_by(trip_id) %>%
  summarise(avg_speed = mean(speed, na.rm = TRUE)) %>%
  ungroup()

# convert from m/s to km/h
avg_speed <- avg_speed %>%
  mutate(avg_speed = avg_speed * 3.6)

# calculate bearing between furthest location from the colony and the colony
colonies <- read.csv("data/colony_coords.csv") %>%
  rename(col_lon = lon,
         col_lat = lat)
bearings <- tracks %>%
  group_by(trip_id) %>%
  filter(dist2col == max(dist2col)) %>%
  ungroup() %>%
  left_join(colonies, by = "island") %>%
  mutate(bearing = atan2(lon - col_lon, lat - col_lat) * 180/pi) %>%
  select(trip_id, bearing)

# combine all trip characteristics into one data frame
trip_characteristics <- trip_duration %>%
  left_join(max_distance, by = "trip_id") %>%
  left_join(path_dist, by = "trip_id") %>%
  left_join(avg_speed, by = "trip_id") %>%
  left_join(bearings, by = "trip_id")
  
# add island and sex from tracks
trip_characteristics <- trip_characteristics %>%
  left_join(tracks %>% select(trip_id, id, island, sex) %>% distinct(), by = "trip_id")

# export
saveRDS(trip_characteristics, "output/trip_chars/trip_characteristics.rds")
