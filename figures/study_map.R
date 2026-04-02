#-------------------------------------------------------------------------------
# Study Map
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(terra)
library(tidyverse)
library(tidyterra)

# read in tracks
seychelles <- readRDS("data/tracks/seychelles.RDS") %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326") %>%
  filter(stage == "incubation")

reunion <- readRDS("data/tracks/reunion.RDS") %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326") %>%
  filter(stage == "incubation" &
           date > as_date("2016-07-01") &
           date < as_date("2017-07-01"))

# combine
tracks <- rbind(seychelles %>% mutate(region = "Seychelles"), 
                reunion %>% mutate(region = "Réunion"))

# create lines for each individual
inds <- unique(tracks$trip_id) 
lines <- lapply(inds, function(ind) {
  ind_trax <- tracks[tracks$trip_id == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$ind <- ind
  region <- ind_trax$region[1]
  ind_line$region <- region
  return(ind_line)
})
lines <- vect(lines)

# define spatial extent for study map
e <- ext(42, 65, -35, 0)
e2 <- ext(42, 65, -30, 0)

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(e)

# read in colony coordinates
colony <- read.csv("data/colony_coords.csv") %>%
  filter(island %in% c("DA", "RE")) %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in depth data for background shading
depth <- rast("~/OneDrive - University of Southampton/Documents/Predictor Data/processing/dShelf/depth.nc") %>%
  crop(e2)

# plot
p1 <- ggplot() +
  geom_spatraster(data = depth) +
  geom_spatvector(data = coast, fill = "grey80", colour = "grey60") +
  geom_spatvector(data = lines, aes(colour = region), linewidth = 0.3) +
  scale_color_manual(values = c("steelblue3", "#9F4242"), 
                     name = "Origin") +
  geom_spatvector(data = colony, shape = 17, size = 3) +
  scale_fill_binned(low = "white", high = "grey80", na.value = "white", 
                    breaks = seq(0, 8000, 2000), limits = c(0, NA),
                    name = "Depth (m)") +
  theme_minimal() +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme(panel.border = element_rect(color = "black", fill = NA))
p1 + ggview::canvas(10, 10)

# export
ggsave("text/figures/study_map.png", p1, width = 10, height = 10, units = "in", dpi = 300)
