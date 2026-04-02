#-------------------------------------------------------------------------------
# Utilisation Distributions
#-------------------------------------------------------------------------------
  
rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(ctmm)
library(tidyverse)
library(terra)
library(tidyterra)

# choose colony
this_colony <- "FO"

# read in tracking data
tracks <- readRDS("data/tracks/all_tracks.rds")

# limit to incubation period
tracks <- tracks %>%
  filter(stage == "incubation")

# limit to this colony
tracks <- tracks %>%
  filter(island == this_colony)

# if Reunion, limit to before July 2017
if(this_colony == "RE"){
  tracks <- tracks %>%
  filter(date < as_date("2017-07-01") &
           date > as_date("2016-07-01"))
}

# rename columns to movebank format
tracks <- tracks %>%
  rename(individual.local.identifier = id,
         timestamp = date,
         location.long = lon,
         location.lat = lat)

# arrange by ID and date
tracks <- tracks %>%
  arrange(individual.local.identifier, timestamp)

# convert to telemetry object
tel <- as.telemetry(tracks)

# fit KDEs to each individual
fits <- lapply(tel, function(x) {
  m.iid <- ctmm.fit(x)
})

# fit UDs - weighted to account for irregular sampling
UDs <- akde(tel, fits, weights = T)

# compute population UD
popUD <- mean(UDs)
plot(popUD)

# convert to SpatRaster
popUD <- popUD %>% raster::raster() %>% rast()

# project to epsg:4326
popUD <- popUD %>% project("epsg:4326")

# delineate 95% and 50% contours
contour95 <- popUD %>% as.contour(levels = 0.95)
contour50 <- popUD %>% as.contour(levels = 0.5)

# convert contours to polygons
contour95 <- contour95 %>% as.polygons()
contour50 <- contour50 %>% as.polygons()

# convert tracks to SpatVector
trax <- tracks %>% vect(geom = c("location.long", "location.lat"), crs = "epsg:4326")

# get coastline
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(trax))

# plot
terra::plot(trax, pch = ".", col = "black")
terra::plot(contour95, add = T, col = "orange", alpha = 0.5)
terra::plot(contour50, add = T, col = "darkblue", alpha = 0.5)
terra::plot(coast, add = T, col = "darkgrey")

# export UDs
saveRDS(contour50, paste0("output/ud/", this_colony, "_contour50.rds"))
saveRDS(contour95, paste0("output/ud/", this_colony, "_contour95.rds"))

rm(list=ls())

# plot all three home ranges together
contour50_re <- readRDS("output/ud/reunion_contour50.rds")
contour95_re <- readRDS("output/ud/reunion_contour95.rds")
contour50_da <- readRDS("output/ud/DA_contour50.rds")
contour95_da <- readRDS("output/ud/DA_contour95.rds")
contour50_fo <- readRDS("output/ud/FO_contour50.rds")
contour95_fo <- readRDS("output/ud/FO_contour95.rds")

# area stats
expanse(contour50_re) %>% sum() / 1e6 
expanse(contour95_re) %>% sum() / 1e6
expanse(contour50_da) %>% sum() / 1e6
expanse(contour95_da) %>% sum() / 1e6
expanse(contour50_fo) %>% sum() / 1e6
expanse(contour95_fo) %>% sum() / 1e6

# read in coast
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(43, 59, -30, 0))

# get colony locations
coords <- readRDS("data/tracks/all_tracks.rds") %>%
  group_by(id) %>%
  summarise(lon = first(lon), lat = first(lat), island = first(island)) %>%
  group_by(island) %>%
  summarise(lon = mean(lon), lat = mean(lat))
coords <- vect(coords, geom = c("lon", "lat"), crs = "epsg:4326")


# plot
p2 <- ggplot() +
  geom_spatvector(data = contour95_re, fill = "steelblue1", alpha = .3, col = NA) +
  geom_spatvector(data = contour50_re, fill = "steelblue4", alpha = .3, col = NA) +
  geom_spatvector(data = contour95_da, fill = "coral1", alpha = .3, col = NA) +
  geom_spatvector(data = contour50_da, fill = "coral4", alpha = .3, col = NA) +
  geom_spatvector(data = contour95_fo, fill = "goldenrod1", alpha = .3, col = NA) +
  geom_spatvector(data = contour50_fo, fill = "goldenrod4", alpha = .3, col = NA) +
  geom_spatvector(data = coast, fill = "lightgrey", col = "lightgrey") +
  geom_spatvector(data = coords, col = "black", size = 3, shape = 17) +
  theme_minimal() +
  coord_sf(xlim = c(43, 59), ylim = c(-30, 0))
p2 + ggview::canvas(8, 10)

# export
ggsave("output/ud/home_ranges_colonies.png", width = 8, height = 10)
