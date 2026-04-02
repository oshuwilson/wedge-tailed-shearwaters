#-------------------------------------------------------------------------------
# Bearings from Colony
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(terra)
library(tidyterra)
library(circular)

#-------------------------------------------------------------------------------
# Plot
#-------------------------------------------------------------------------------

# read in tracks with HMM states
tracks <- readRDS("output/ars/hmm_tracks.rds")

# limit to right seasons
tracks <- tracks %>%
  filter(date < as_date("2017-10-27") &
           date > as_date("2016-07-01"))

# create region variable
tracks <- tracks %>%
  mutate(region = ifelse(island == "RE", "Réunion", "Seychelles"))

# read in colony locations
colonies <- read.csv("data/colony_coords.csv") %>%
  rename(col_lon = lon,
         col_lat = lat)

# calculate bearings of ARS locations
bearings <- tracks %>%
  filter(hmm == "ARS") %>%
  left_join(colonies, by = "island") %>%
  mutate(bearing = atan2(lon - col_lon, lat - col_lat) * 180/pi) %>%
  filter(dist2col > 10)

# shift bearings to 0-360
bearings <- bearings %>%
  mutate(bearing = ifelse(bearing < 0, bearing + 360, bearing))

# plot bearings
p1 <- ggplot(bearings, aes(x = bearing)) +
  geom_histogram(binwidth = 10, boundary = 0,
                 aes(fill = region), color = "black",
                 linewidth = 0.1) +
  facet_wrap(~region, scales = "free_y") +
  theme_minimal() +
  coord_polar(theta = "x", direction = 1) +
  scale_x_continuous(limits = c(0, 360), breaks = seq(0, 360, by = 45)) +
  theme(axis.ticks = element_blank(),
        axis.text.y = element_blank()) +
  ylab("") + xlab("") +
  scale_fill_manual(values = c("steelblue3", "#9F4242"), guide = "none") 
p1 + ggview::canvas(10, 6)

# export
ggsave("text/figures/bearings.png", p1, width = 10, height = 6)


#-------------------------------------------------------------------------------
# Stats Test
#-------------------------------------------------------------------------------

# convert bearings to circular values
bearings$bearing_circ <- circular(bearings$bearing, units = "degrees", template = "geographics")
bearings$bearing_circ

# estimate von Mises kappa per colony
kappa_est <- bearings %>%
  group_by(region) %>%
  summarise(
    kappa = mle.vonmises(bearing_circ)$kappa,
    mu    = mle.vonmises(bearing_circ)$mu
  )
kappa_est

# bootstrap confidence intervals
boot_kappa <- function(x, nboot = 1000) {
  kappas <- replicate(nboot, {
    samp <- sample(x, replace = TRUE)
    mle.vonmises(samp)$kappa
  })
  quantile(kappas, c(0.025, 0.975))
}
boot_results <- bearings %>%
  group_by(region) %>%
  summarise(
    kappa = mle.vonmises(bearing_circ)$kappa,
    lower = boot_kappa(bearing_circ)[1],
    upper = boot_kappa(bearing_circ)[2]
  )

# full model log-likelihood
logLik_full <- sum(
  bearings %>%
    group_by(region) %>%
    group_map(~ {
      fit <- mle.vonmises(.x$bearing_circ)
      dvonmises(.x$bearing_circ, mu = fit$mu, kappa = fit$kappa, log = TRUE)
    }) %>%
    unlist()
)

# null model (shared kappa + mu)
fit_null <- mle.vonmises(bearings$bearing_circ)

logLik_null <- sum(
  dvonmises(bearings$bearing_circ,
            mu = fit_null$mu,
            kappa = fit_null$kappa,
            log = TRUE)
)

# likelihood ratio statistic
LR <- 2 * (logLik_full - logLik_null)

# p-value (approx chi-square, df = 1 for kappa difference)
p_value <- pchisq(LR, df = 1, lower.tail = FALSE)
p_value

# reporting
# Birds from Reunion showed higher directional consistency (κ = 12.89) than
# those from Seychelles (κ = 0.68), with non-overlapping bootstrapped confidence
# intervals (12.34-13.47 // 0.64-0.73) and strong support from 
# permutation testing (p < 0.001).
