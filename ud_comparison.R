#-------------------------------------------------------------------------------
# Utilisation Distributions - Compare Overlap
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(ctmm)
library(tidyverse)
library(terra)
library(tidyterra)

#-------------------------------------------------------------------------------
# Seychelles
#-------------------------------------------------------------------------------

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

# get list of individuals with associated sexes and islands
ids <- tracks %>%
  select(individual.local.identifier, island, sex) %>%
  distinct()

# list all male IDs from DA and FO, and all female IDs from DA and FO
male_da <- ids %>%
  filter(sex == "Male" & island == "DA") %>%
  pull(individual.local.identifier)
male_fo <- ids %>%
  filter(sex == "Male" & island == "FO") %>%
  pull(individual.local.identifier)
female_da <- ids %>%
  filter(sex == "Female" & island == "DA") %>%
  pull(individual.local.identifier)
female_fo <- ids %>%
  filter(sex == "Female" & island == "FO") %>%
  pull(individual.local.identifier)

# list UD indices and names
UD_indices <- names(UDs)

# get population UDs for each group
male_da <- UDs[UD_indices %in% male_da]
male_fo <- UDs[UD_indices %in% male_fo]
female_da <- UDs[UD_indices %in% female_da]
female_fo <- UDs[UD_indices %in% female_fo]

# calculate population level UDs for each group
male_da_mean <- mean(male_da)
male_fo_mean <- mean(male_fo)
female_da_mean <- mean(female_da)
female_fo_mean <- mean(female_fo)

# calculate overlap between groups
# D'Arros Male vs Female - 0.727
overlap_da <- overlap(list(male_da_mean, female_da_mean))
overlap_da <- overlap_da$CI[,,2][2]

# Foquet Male vs Female - 0.977
overlap_fo <- overlap(list(male_fo_mean, female_fo_mean))
overlap_fo <- overlap_fo$CI[,,2][2]

# now combine males and females from the same islands
da <- c(male_da, female_da)
fo <- c(male_fo, female_fo)

# calculate means
da_mean <- mean(da)
fo_mean <- mean(fo)

# overlap between islands - 0.849
overlap_islands <- overlap(list(da_mean, fo_mean))
overlap_islands <- overlap_islands$CI[,,2][2]
overlap_islands

#-------------------------------------------------------------------------------
# Reunion
#-------------------------------------------------------------------------------

# clean up 
rm(list=ls())

# choose island 
this_region <- "reunion"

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

# get list of individuals with associated sexes and islands
ids <- tracks %>%
  select(individual.local.identifier, island, sex) %>%
  distinct()

# list all male and female IDS
male <- ids %>%
  filter(sex == "Male") %>%
  pull(individual.local.identifier)
female <- ids %>%
  filter(sex == "Female") %>%
  pull(individual.local.identifier)

# list UD indices and names
UD_indices <- names(UDs)

# get population UDs for each group
male <- UDs[UD_indices %in% male]
female <- UDs[UD_indices %in% female]

# calculate population level UDs for each group
male_mean <- mean(male)
female_mean <- mean(female)

# calculate overlap between groups
# Male vs Female - 0.866
overlap_sex <- overlap(list(male_mean, female_mean))
overlap_sex <- overlap_sex$CI[,,2][2]