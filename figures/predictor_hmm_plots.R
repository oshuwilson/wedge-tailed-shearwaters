#-------------------------------------------------------------------------------
# Plot HMM Tracks over Environmental Variables
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)
library(cowplot)

#-------------------------------------------------------------------------------
# Seychelles
#-------------------------------------------------------------------------------

# load in tracks
tracks <- readRDS("output/extraction/extracted.RDS") %>%
  filter(hmm != "background")

# limit to seychelles
tracks <- tracks %>%
  filter(lat > - 17)

# convert to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "EPSG:4326")
plot(trax, pch = ".")

# create lines for each track during strings of ARS and transit behaviour
inds <- unique(trax$id) 
lines <- lapply(inds, function(ind) {
  ind_trax <- trax[trax$id == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$ind <- ind
  region <- ind_trax$region[1]
  ind_line$region <- region
  return(ind_line)
})
lines <- vect(lines)

# isolate ARS segments
ars <- trax %>%
  filter(hmm == "ARS")

#-------------------------------------------------------------------------------
# Plot over Relevant Environmental Variables
#-------------------------------------------------------------------------------

# get unique dates of tracks
dates <- unique(as_date(tracks$date))

#--------------------------------
# Mixed Layer Depth
#--------------------------------

# read in mld
mld <- rast("E:/Satellite_Data/daily/mld/mld_2017.nc")
mld <- mld[[as_date(time(mld)) %in% dates]]

# crop to extent of tracks
mld <- crop(mld, ext(trax) +  c(1, 1, 1, 1))

# calculate mld stats
mld_mean <- app(mld, fun = "mean", na.rm = T)
mld_max <- app(mld, fun = "max", na.rm = T)
mld_var <- app(mld, fun = "var", na.rm = T)

plot(mld_mean)
plot(mld_max)
plot(mld_var)
# max probably best captures areas that at least ephemerally have greater MLD

# load coastline
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(trax) +  c(1, 1, 1, 1))

# plot tracks spatially
p_mld <- ggplot() + 
  geom_spatraster(data = mld_max) +
  geom_spatvector(data = coast, fill = "grey80", colour = "grey80") +
  geom_spatvector(data = lines, size = 0.3, col = "white", alpha = 0.5) +
  geom_spatvector(data = ars, size = 0.1, col = "white", alpha = 0.5) +
  labs(x = "", y = "", fill = "Mixed Layer\nDepth (m)") +
  theme_minimal() +
  scale_fill_viridis_c(na.value = "grey80")
p_mld 

#--------------------------------
# Sea Surface Temperature
#--------------------------------

# read in sst
sst <- rast("E:/Satellite_Data/daily/sst/sst_2017.nc")
sst <- sst[[as_date(time(sst)) %in% dates]]
sst <- crop(sst, ext(trax) +  c(1, 1, 1, 1))

# calculate sst stats
sst_mean <- app(sst, fun = "mean", na.rm = T)
sst_min <- app(sst, fun = "min", na.rm = T)
sst_max <- app(sst, fun = "max", na.rm = T)
sst_var <- app(sst, fun = "var", na.rm = T)

plot(sst_mean)
plot(sst_min)
plot(sst_max)
plot(sst_var)

# min temp best captures ephemeral cold currents/mixing events

# plot tracks spatially
p_sst <- ggplot() + 
  geom_spatraster(data = sst_min) +
  geom_spatvector(data = coast, fill = "grey80", colour = "grey80") +
  geom_spatvector(data = lines, size = 0.3, col = "white", alpha = 0.5) +
  geom_spatvector(data = ars, size = 0.1, col = "white", alpha = 0.5) +
  labs(x = "", y = "", fill = "Sea Surface\nTemperature (°C)") +
  theme_minimal() +
  scale_fill_viridis_c(na.value = "grey80")
p_sst

# plot together
sey_grid <- plot_grid(p_mld, p_sst, align = "hv", ncol = 1, labels = c("A", "B"))
sey_grid + ggview::canvas(width = 8, height = 11)

# export
ggsave("text/figures/seychelles_hmm_tracks.png", sey_grid, width = 8, height = 11, units = "in", dpi = 300)


#-------------------------------------------------------------------------------
# Reunion
#-------------------------------------------------------------------------------

# clean up
rm(list=ls())

# load in tracks
tracks <- readRDS("output/extraction/extracted.RDS") %>%
  filter(hmm != "background")

# limit to reunion
tracks <- tracks %>%
  filter(lat < - 17)

# convert to SpatVector
trax <- vect(tracks, geom = c("lon", "lat"), crs = "EPSG:4326")
plot(trax, pch = ".")

# create lines for each track during strings of ARS and transit behaviour
inds <- unique(trax$id) 
lines <- lapply(inds, function(ind) {
  ind_trax <- trax[trax$id == ind,]
  ind_line <- as.lines(ind_trax)
  ind_line$ind <- ind
  region <- ind_trax$region[1]
  ind_line$region <- region
  return(ind_line)
})
lines <- vect(lines)
plot(lines)

# get ARS locations alone
ars <- trax %>% filter(hmm == "ARS")


#--------------------------------
# Slope
#--------------------------------

# read in slope
slope <- rast("E:/Satellite_Data/static/slope/slope.nc")

# crop to extent of tracks
slope <- crop(slope, ext(trax) +  c(1, 1, 1, 1))
plot(slope)

# load coastline
coast <- rnaturalearth::ne_countries(scale = 10, returnclass = "sv") %>%
  crop(ext(trax) +  c(1, 1, 1, 1))

# plot
p_slope <- ggplot() + 
  geom_spatraster(data = slope) +
  geom_spatvector(data = coast, fill = "grey80", colour = "grey80") +
  geom_spatvector(data = lines, size = 0.3, col = "white", alpha = 0.5) +
  geom_spatvector(data = ars, size = 0.1, col = "white", alpha = 0.5) +
  labs(x = "", y = "", fill = "Slope (°)") +
  theme_minimal() +
  scale_fill_viridis_c(na.value = "grey80")


#--------------------------------
# Eddy Kinetic Energy
#--------------------------------

# get unique dates of tracks
dates <- unique(as_date(tracks$date))

# read in eke
uo1 <- rast("E:/Satellite_Data/daily/uo/uo_2016.nc")
uo2 <- rast("E:/Satellite_Data/daily/uo/uo_2017.nc")
uo <- c(uo1, uo2)
uo <- uo[[as_date(time(uo)) %in% dates]]
vo1 <- rast("E:/Satellite_Data/daily/vo/vo_2016.nc")
vo2 <- rast("E:/Satellite_Data/daily/vo/vo_2017.nc")
vo <- c(vo1, vo2)
vo <- vo[[as_date(time(vo)) %in% dates]]

# crop to extent of tracks
uo <- crop(uo, ext(trax) +  c(1, 1, 1, 1))
vo <- crop(vo, ext(trax) +  c(1, 1, 1, 1))

# calculate eke
eke <- (uo^2 + vo^2) / 2

# calculate eke stats
eke_mean <- app(eke, fun = "mean", na.rm = T)
eke_max <- app(eke, fun = "max", na.rm = T)
eke_var <- app(eke, fun = "var", na.rm = T)

plot(eke_mean)
plot(eke_max)
plot(eke_var)

# plot
p_eke <- ggplot() + 
  geom_spatraster(data = eke_max) +
  geom_spatvector(data = coast, fill = "grey80", colour = "grey80") +
  geom_spatvector(data = lines, size = 0.3, col = "white", alpha = 0.5) +
  geom_spatvector(data = ars, size = 0.1, col = "white", alpha = 0.5) +
  labs(x = "", y = "", fill = "Eddy Kinetic\nEnergy (m²/s²)") +
  theme_minimal() +
  scale_fill_viridis_c(na.value = "grey80")

# plot together
reu_grid <- plot_grid(p_slope, p_eke, align = "hv", ncol = 1, labels = c("A", "B"))
reu_grid + ggview::canvas(width = 8, height = 11)

# export
ggsave("text/figures/reunion_hmm_tracks.png", reu_grid, width = 8, height = 11, units = "in", dpi = 300)
