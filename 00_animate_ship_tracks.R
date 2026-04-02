#-------------------------------------------------------------------------------
# Animate Ship Tracks over Variables
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)

# define region
region <- "reunion"

# define variable
var <- "sal"

# variable long name
var_long <- "Salinity (PSU)"

# track colours
point_col <- "white"
line_col <- "grey90"

# read in tracks for incubation
tracks <- readRDS("data/tracks/all_tracks.rds") %>%
  filter(stage == "incubation")

# split based on region
if(region == "seychelles"){
  tracks <- tracks %>% filter(island != "RE")
} else if(region == "reunion"){
  tracks <- tracks %>% filter(island == "RE")
}

# if reunion, limit to before 2017-07-01
if(region == "reunion"){
  tracks <- tracks %>% filter(date < as_date("2017-07-01"))
}

# define spatial extent
if(region == "seychelles"){
  e <- ext(47, 61, -16, 0)
} else if(region == "reunion"){
  e <- ext(46, 56, -28, -19)
}

# get list of unique dates
dates <- unique(as_date(tracks$date)) %>% sort()

# get list of unique years
years <- unique(year(tracks$date)) %>% sort()

# convert tracks to vector object
trax <- tracks %>% vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in daily environmental data
for(year in years){
  this_pred <- rast(paste0("E:/Satellite_Data/daily/", var, "/", var, "_", year, ".nc"))
  if(year == years[1]){
    pred <- this_pred
  } else {
    pred <- c(pred, this_pred)
  }
}
rm(this_pred)

# limit to dates of interest
pred <- pred[[as_date(time(pred)) %in% dates]]

# crop to extent
pred <- crop(pred, e)

# get max and min pred values for plotting a consistent scale
val_range <- minmax(pred) 
val_min <- min(val_range) %>% floor()
val_max <- max(val_range) %>% ceiling()

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(e)

# read in colony locations
colony <- read.csv("data/colony_coords.csv")

# filter to this colony
if(region == "seychelles"){
  colony <- colony %>% filter(island == "DA")
} else if(region == "reunion"){
  colony <- colony %>% filter(island == "RE")
}

# convert to SpatVector
colony <- colony %>% vect(geom = c("lon", "lat"), crs = "epsg:4326")

# round track dates to the nearest hour
trax <- trax %>%
  mutate(date_rounded = round(date, units = "hours"))

# make sure trax are arranged by date and id
trax <- trax %>%
  arrange(id, date)

# list all unique hours
hours <- unique(trax$date_rounded) %>%
  sort()

# for each hour
for(i in 1:length(hours)){
  
  # print progress
  print(paste0(i, "/", length(hours)))
  
  # get hour
  this_hour <- hours[i]
  
  # limit predictor to this hour
  pred_hour <- pred[[as_date(time(pred)) == as_date(this_hour)]]
  
  # get points for this hour and preceding 5 hours
  points <- trax %>%
    filter(date_rounded <= this_hour &
             date_rounded >= this_hour - hours(5)) %>%
    arrange(id, date)
  
  # get latest location for each individual in points
  last <- points %>%
    group_by(id) %>%
    arrange(date) %>%
    slice_tail() %>%
    ungroup()
  
  # create lines for each individual
  inds <- unique(points$trip_id)
  lines <- lapply(inds, function(ind) {
    ind_trax <- points[points$trip_id == ind,]
    ind_line <- as.lines(ind_trax)
    ind_line$ind <- ind
    return(ind_line)
  })
  lines <- vect(lines)
  
  # plot frame
  frame <- ggplot() +
    geom_spatraster(data = pred_hour) + 
    geom_spatvector(data = coast, col = NA, fill = "lightgrey") + 
    geom_spatvector(data = colony, size = 3, col = "darkred", shape = 17) +
    geom_spatvector(data = lines, col = line_col, linewidth = 1,
                    lineend = "round") +
    geom_spatvector(data = last, col = point_col) +
    theme_minimal() +
    scale_x_continuous(expand = c(0,0)) +
    scale_y_continuous(expand = c(0,0)) +
    scale_fill_viridis_c(name = var_long, na.value = "lightgrey", 
                         limits = c(val_min, val_max))
  
  # convert i to a 3-digit number for file naming
  i_padded <- str_pad(i, width = 3, pad = "0")
  
  # export frame
  ggsave(paste0("exploration/animations/", var, "/", region, "/", i_padded, ".png"), 
         frame, width = 8, height = 6)
}

# use gifski to process at good quality and 20 fps
# then delete frames to save memory


#-------------------------------------------------------------------------------
# Unique version for eddy kinetic energy (expand)
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)

# define region
region <- "reunion"

# define variable
var <- "eke"

# variable long name
var_long <- "Eddy Kinetic Energy (m²/s²)"

# track colours
point_col <- "white"
line_col <- "grey90"

# read in ship tracks
tracks <- readRDS(paste0("data/ships/tracks/", region, "/all_tracks.rds"))

# define spatial extent
if(region == "seychelles"){
  e <- ext(47, 61, -16, 0)
} else if(region == "reunion"){
  e <- ext(46, 56, -28, -19)
}

# rename track columns
tracks <- tracks %>%
  rename(date = timestamp,
         id = name)

# get list of unique dates
dates <- unique(as_date(tracks$date)) %>% sort()

# get list of unique years
years <- unique(year(tracks$date)) %>% sort()

# convert tracks to vector object
trax <- tracks %>% vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in daily environmental data
for(year in years){
  this_uo <- rast(paste0("E:/Satellite_Data/daily/uo/uo_", year, ".nc"))
  this_vo <- rast(paste0("E:/Satellite_Data/daily/vo/vo_", year, ".nc"))
  if(year == years[1]){
    uo <- this_uo
    vo <- this_vo
  } else {
    uo <- c(uo, this_uo)
    vo <- c(vo, this_vo)
  }
}
rm(this_uo, this_vo)

# limit to dates of interest
uo <- uo[[as_date(time(uo)) %in% dates]]
vo <- vo[[as_date(time(vo)) %in% dates]]

# crop to extent
uo <- crop(uo, e)
vo <- crop(vo, e)

# create eke layer
pred <- (uo^2 + vo^2) / 2
rm(uo, vo)

# get max and min pred values for plotting a consistent scale
val_range <- minmax(pred) 
val_min <- 0
val_max <- 1

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(e)

# read in colony locations
colony <- read.csv("data/colony_coords.csv")

# filter to this colony
if(region == "seychelles"){
  colony <- colony %>% filter(island == "DA")
} else if(region == "reunion"){
  colony <- colony %>% filter(island == "RE")
}

# convert to SpatVector
colony <- colony %>% vect(geom = c("lon", "lat"), crs = "epsg:4326")

# round track dates to the nearest hour
trax <- trax %>%
  mutate(date_rounded = round(date, units = "hours"))

# make sure trax are arranged by date and id
trax <- trax %>%
  arrange(id, date)

# crop trax to limits
trax <- crop(trax, e)

# make a country identifier (REU flag = 1, others = 2)
trax <- trax %>%
  mutate(country = ifelse(flag == "REU", "Reunion", "Other"))

# make country a factor
trax$country <- factor(trax$country, levels = c("Reunion", "Other"))

# list all unique hours
hours <- unique(trax$date_rounded) %>%
  sort()

# for each hour
for(i in 1:length(hours)){
  
  # print progress
  print(paste0(i, "/", length(hours)))
  
  # get hour
  this_hour <- hours[i]
  
  # limit predictor to this hour
  pred_hour <- pred[[as_date(time(pred)) == as_date(this_hour)]]
  
  # get points for this hour and preceding 24 hours
  points <- trax %>%
    filter(date_rounded <= this_hour &
             date_rounded >= this_hour - hours(24)) %>%
    arrange(id, date)
  
  # get latest location for each ship in points
  last <- points %>%
    group_by(id) %>%
    arrange(date) %>%
    slice_tail() %>%
    ungroup()
  
  # create lines for each ship
  inds <- unique(points$id)
  lines <- lapply(inds, function(ind) {
    ind_trax <- points[points$id == ind,]
    ind_line <- as.lines(ind_trax)
    ind_line$ind <- ind
    return(ind_line)
  })
  lines <- vect(lines)
  
  # plot frame
  frame <- ggplot() +
    geom_spatraster(data = pred_hour) + 
    geom_spatvector(data = coast, col = NA, fill = "lightgrey") + 
    geom_spatvector(data = colony, size = 3, col = "darkred", shape = 17) +
    geom_spatvector(data = lines, col = line_col, linewidth = 1,
                    lineend = "round") +
    geom_spatvector(data = last, aes(shape = country), col = point_col) +
    theme_minimal() +
    scale_x_continuous(expand = c(0,0)) +
    scale_y_continuous(expand = c(0,0)) +
    scale_fill_viridis_c(name = var_long, na.value = "lightgrey", 
                         limits = c(val_min, val_max)) +
    scale_shape_manual(name = "Origin", values = c("Reunion" = 16, "Other" = 15), 
                       limits = c("Reunion", "Other"), drop = F) +
    guides(shape = guide_legend(override.aes = list(colour = "black", shape = c(16, 15))))
  frame
  
  # convert i to a 3-digit number for file naming
  i_padded <- str_pad(i, width = 3, pad = "0")
  
  # export frame
  ggsave(paste0("exploration/animations/ships/", var, "/", region, "/", i_padded, ".png"), 
         frame, width = 8, height = 6)
}

# use gifski to process at good quality and 20 fps
# then delete frames to save memory

#-------------------------------------------------------------------------------
# Unique version for windspeed (expand)
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)

# define region
region <- "reunion"

# define variable
var <- "wind"

# variable long name
var_long <- "Wind Velocity (m/s)"

# track colours
point_col <- "white"
line_col <- "grey90"

# read in tracks for incubation
tracks <- readRDS("data/tracks/all_tracks.rds") %>%
  filter(stage == "incubation")

# split based on region
if(region == "seychelles"){
  tracks <- tracks %>% filter(island != "RE")
} else if(region == "reunion"){
  tracks <- tracks %>% filter(island == "RE")
}

# if reunion, limit to before 2017-07-01
if(region == "reunion"){
  tracks <- tracks %>% filter(date < as_date("2017-07-01") &
                                date > as_date("2016-07-01"))
}

# convert tracks to vector object
trax <- tracks %>% vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in windspeed rasters
if(region == "seychelles"){
  pred <- rast("data/wind/velocity_seychelles.tif")
} else if(region == "reunion"){
  pred <- rast("data/wind/velocity_reunion.tif")
}

# get max and min pred values for plotting a consistent scale
val_range <- minmax(pred) 
val_min <- min(val_range) %>% floor()
val_max <- max(val_range) %>% ceiling()

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(pred))

# read in colony locations
colony <- read.csv("data/colony_coords.csv")

# filter to this colony
if(region == "seychelles"){
  colony <- colony %>% filter(island == "DA")
} else if(region == "reunion"){
  colony <- colony %>% filter(island == "RE")
}

# convert to SpatVector
colony <- colony %>% vect(geom = c("lon", "lat"), crs = "epsg:4326")

# round track dates to the nearest hour
trax <- trax %>%
  mutate(date_rounded = round(date, units = "hours"))

# make sure trax are arranged by date and id
trax <- trax %>%
  arrange(id, date)

# list all unique hours
hours <- unique(trax$date_rounded) %>%
  sort()

# for each hour
for(i in 172:length(hours)){
  
  # print progress
  print(paste0(i, "/", length(hours)))
  
  # get hour
  this_hour <- hours[i]
  
  # limit predictor to this hour
  pred_hour <- pred[[time(pred) == this_hour]]
  
  # get points for this hour and preceding 5 hours
  points <- trax %>%
    filter(date_rounded <= this_hour &
             date_rounded >= this_hour - hours(5)) %>%
    arrange(id, date)
  
  # get latest location for each individual in points
  last <- points %>%
    group_by(id) %>%
    arrange(date) %>%
    slice_tail() %>%
    ungroup()
  
  # create lines for each individual
  inds <- unique(points$trip_id)
  lines <- lapply(inds, function(ind) {
    ind_trax <- points[points$trip_id == ind,]
    ind_line <- as.lines(ind_trax)
    ind_line$ind <- ind
    return(ind_line)
  })
  lines <- vect(lines)
  
  # plot frame
  frame <- ggplot() +
    geom_spatraster(data = pred_hour) + 
    geom_spatvector(data = coast, col = NA, fill = "lightgrey") + 
    geom_spatvector(data = colony, size = 3, col = "darkred", shape = 17) +
    geom_spatvector(data = lines, col = line_col, linewidth = 1,
                    lineend = "round") +
    geom_spatvector(data = last, col = point_col) +
    theme_minimal() +
    scale_x_continuous(expand = c(0,0)) +
    scale_y_continuous(expand = c(0,0)) +
    scale_fill_viridis_c(name = var_long, na.value = "lightgrey", 
                         limits = c(val_min, val_max))
  
  # convert i to a 3-digit number for file naming
  i_padded <- str_pad(i, width = 3, pad = "0")
  
  # export frame
  ggsave(paste0("exploration/animations/", var, "/", region, "/", i_padded, ".png"), 
         frame, width = 8, height = 6)
}

# use gifski to process at good quality and 10 fps
# then delete frames to save memory