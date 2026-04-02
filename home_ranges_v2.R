#-------------------------------------------------------------------------------
# Utilisation Distributions
#-------------------------------------------------------------------------------
  
rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(ctmm)
library(tidyverse)
library(terra)
library(tidyterra)

# choose island
this_region <- "seychelles"

# read in tracking data
tracks <- readRDS("data/tracks/all_tracks.rds")

# limit to incubation period
tracks <- tracks %>%
  filter(stage == "incubation")

# limit to this region
if(this_region == "seychelles"){
  tracks <- tracks %>%
    filter(island != "RE")
} else if(this_region == "reunion") {
  tracks <- tracks %>%
    filter(island == "RE")
}

# if Reunion, limit to before July 2017
if(this_region == "reunion"){
  tracks <- tracks %>%
  filter(date < as_date("2017-07-01"))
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
saveRDS(contour50, paste0("output/ud/", this_region, "_contour50.rds"))
saveRDS(contour95, paste0("output/ud/", this_region, "_contour95.rds"))

# read in UDs
contour50 <- readRDS(paste0("output/ud/", this_region, "_contour50.rds"))
contour95 <- readRDS(paste0("output/ud/", this_region, "_contour95.rds"))

# load coastline
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(contour95))

# convert tracks to lines
inds <- unique(trax$individual.local.identifier)
lines <- lapply(inds, function(ind) {
  ind_trax <- trax[trax$individual.local.identifier == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$individual.local.identifier <- ind
  return(ind_line)
})
lines <- vect(lines)

# plot
p1 <- ggplot() +
  geom_spatvector(data = contour95, fill = "steelblue1", alpha = .3, col = NA) +
  geom_spatvector(data = contour50, fill = "steelblue4", alpha = .3, col = NA) +
  #geom_spatvector(data = lines, col = "black", size = 0.5) +
  geom_spatvector(data = coast, fill = "darkgrey") +
  theme_void() +
  coord_sf(xlim = c(ext(contour95)[1], ext(contour95)[2]), 
           ylim = c(ext(contour95)[3], ext(contour95)[4]))
p1 + ggview::canvas(8, 6)

# export
ggsave(paste0("output/ud/", this_region, "_home_ranges.png"), width = 8, height = 6)


# plot both home ranges together
contour50_re <- readRDS("output/ud/reunion_contour50.rds")
contour95_re <- readRDS("output/ud/reunion_contour95.rds")
contour50_sey <- readRDS("output/ud/seychelles_contour50.rds")
contour95_sey <- readRDS("output/ud/seychelles_contour95.rds")

# area stats
expanse(contour50_re) %>% sum() / 1e6 
expanse(contour95_re) %>% sum() / 1e6
expanse(contour50_sey) %>% sum() / 1e6
expanse(contour95_sey) %>% sum() / 1e6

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
  geom_spatvector(data = contour95_sey, fill = "coral1", alpha = .3, col = NA) +
  geom_spatvector(data = contour50_sey, fill = "coral4", alpha = .3, col = NA) +
  geom_spatvector(data = coast, fill = "lightgrey", col = "lightgrey") +
  geom_spatvector(data = coords, col = "black", size = 3, shape = 17) +
  theme_void() +
  coord_sf(xlim = c(43, 59), ylim = c(-30, 0))
p2 + ggview::canvas(8, 10)

# export
ggsave("output/ud/home_ranges_both.png", width = 8, height = 10)
