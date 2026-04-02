#-------------------------------------------------------------------------------
# Plot Tracks over Relative Fishing Effort
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(sf)
library(tidyterra)
library(cowplot)
library(terra)

#-------------------------------------------------------------------------------
# Seychelles
#-------------------------------------------------------------------------------

# read in effort raster
effort_rast <- rast("data/ships/seychelles_fishing_effort.tif")
plot(effort_rast)

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  terra::crop(ext(effort_rast))

# read in tracking data
tracks <- readRDS("output/ars/hmm_tracks.RDS") %>%
  filter(lat > -17) %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# create lines for each individual
inds <- unique(tracks$trip_id)
lines <- lapply(inds, function(ind) {
  ind_trax <- tracks[tracks$trip_id == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$ind <- ind
  return(ind_line)
})
lines <- vect(lines)

# read in colony location
colony <- read.csv("data/colony_coords.csv") %>%
  filter(island == "DA") %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in EEZs and MPAs
eez <- readRDS("data/eez/eez.rds") %>%
  crop(ext(effort_rast))
mpa <- readRDS("data/eez/mpa_2017.rds") %>%
  crop(ext(effort_rast))

# visualise
p1 <- ggplot() +
  geom_spatraster(data = effort_rast) +
  geom_spatvector(data = coast, fill = "grey60", colour = NA) +
  geom_spatvector(data = eez, fill = NA, col = "grey60", linetype = "dashed", linewidth = 1, alpha = 0.7) +
  geom_spatvector(data = mpa, col = NA, fill = "orange", linewidth = 1, alpha = 0.7) +
  #geom_spatvector(data = colony, size = 3, shape = 17, col = "darkred") +
  #geom_spatvector(data = tracks, col = "white", alpha = 0.5, size = 0.5) +
  geom_spatvector(data = lines, col = "white", alpha = 0.6, linewidth = 0.5) +
  scale_fill_viridis_c(trans = "sqrt", name = "Fishing Effort (hours)", na.value = "grey90") + 
  theme_minimal() 
p1 + ggview::canvas(width = 10, height = 10)

# extract shipping effort to track locations
tracks$effort <- extract(effort_rast, tracks, ID = F)

# plot state vs effort
ggplot(tracks, aes(x = hmm, y = effort)) +
  geom_violin() +
  theme_minimal() +
  labs(x = "Fishing Effort (hours)", y = "Count")

# effect of state on effort
model <- lm(effort ~ hmm, data = tracks)
summary(model)

# test state vs effort
wilcox.test(effort ~ hmm, data = tracks)

# 75th quartile
tracks %>%
  as.data.frame() %>%
  group_by(hmm) %>%
  summarise(quantile(effort, probs = 0.75, na.rm = T))

#-------------------------------------------------------------------------------
# Réunion
#-------------------------------------------------------------------------------

# clean up
rm(list=setdiff(ls(), "p1"))

# read in effort raster
effort_rast <- rast("data/ships/reunion_fishing_effort.tif")

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(effort_rast))

# read in tracking data
tracks <- readRDS("output/ars/hmm_tracks.RDS") %>%
  filter(lat < -17) %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# limit to 2016/17 season
tracks <- tracks %>%
  filter(stage == "incubation") %>%
  filter(date > as_date("2016-07-01") &
           date < as_date("2017-07-01"))

# create lines for each individual
inds <- unique(tracks$trip_id)
lines <- lapply(inds, function(ind) {
  ind_trax <- tracks[tracks$trip_id == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$ind <- ind
  return(ind_line)
})
lines <- vect(lines)

# read in colony location
colony <- read.csv("data/colony_coords.csv") %>%
  filter(island == "RE") %>%
  vect(geom = c("lon", "lat"), crs = "epsg:4326")

# read in EEZs and MPAs
eez <- readRDS("data/eez/eez.rds") %>%
  crop(ext(effort_rast))
mpa <- readRDS("data/eez/mpa_2017.rds")
mpa <- mpa %>%
  crop(ext(effort_rast))
plot(eez)

# visualise
p2 <- ggplot() +
  geom_spatraster(data = effort_rast) +
  geom_spatvector(data = coast, fill = "grey60", colour = NA) +
  geom_spatvector(data = eez, fill = NA, col = "grey60", linetype = "dashed", linewidth = 1, alpha = 0.7) +
  #geom_spatvector(data = mpa, col = NA, fill = "orange", linewidth = 1, alpha = 0.7) +
  #geom_spatvector(data = colony, size = 3, shape = 17, col = "darkred") +
  #geom_spatvector(data = tracks, col = "white", alpha = 0.5, size = 0.5) +
  geom_spatvector(data = lines, col = "white", alpha = 0.6, linewidth = 0.5) +
  scale_fill_viridis_c(trans = "sqrt", name = "Fishing Effort (hours)", na.value = "grey90") + 
  theme_minimal() 
p2 + ggview::canvas(width = 10, height = 10)

# extract shipping effort to tracks
tracks$effort <- extract(effort_rast, tracks, ID = F)

# plot state vs effort
ggplot(tracks, aes(x = effort, fill = hmm)) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("steelblue3", "#9F4242"), name = "State") +
  theme_minimal() +
  scale_y_sqrt() +
  labs(x = "Fishing Effort (hours)", y = "Count")

# test state vs effort
wilcox.test(effort ~ hmm, data = tracks)

# 75th quartile
tracks %>%
  as.data.frame() %>%
  group_by(hmm) %>%
  summarise(quantile(effort, probs = 0.75))


#-------------------------------------------------------------------------------
# Plot Together
#-------------------------------------------------------------------------------

grid <- plot_grid(p1, p2, labels = c("A", "B"), ncol = 1)
grid + ggview::canvas(width = 7.5, height = 11)

# export
ggsave("text/figures/fishing_effort.png", grid, width = 7.5, height = 11, units = "in", dpi = 300)


