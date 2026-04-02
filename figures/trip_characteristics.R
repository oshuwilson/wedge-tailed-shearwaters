#-------------------------------------------------------------------------------
# Plot Trip Characteristics
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(cowplot)

# read in data
data <- readRDS("output/trip_chars/trip_characteristics.rds")

# create region labels
data <- data %>%
  mutate(region = case_when(
    island == "RE" ~ "Réunion",
    island != "RE" ~ "Seychelles"))

# calculate mean and sd of trip characteristics by region
avg <- data %>%
  group_by(region) %>%
  summarise(mean_maxdist = mean(max_dist),
            sd_maxdist = sd(max_dist),
            mean_duration = mean(duration),
            sd_duration = sd(duration),
            mean_pathdist = mean(path_dist),
            sd_pathdist = sd(path_dist),
            mean_avgspeed = mean(avg_speed),
            sd_avgspeed = sd(avg_speed))

# plot max distance - add star to signify statistical difference
p1 <- ggplot(data, aes(x = region, col = region)) +
  geom_jitter(aes(y = max_dist), width = 0.1, alpha = 0.3) +
  geom_point(data = avg, aes(y = mean_maxdist), , size = 3) +
  geom_linerange(data = avg, aes(ymin = mean_maxdist - sd_maxdist, 
                                 ymax = mean_maxdist + sd_maxdist)) +
  scale_color_manual(values = c("steelblue3", "#9F4242"), guide = "none") +
  theme_classic() +
  theme(panel.border = element_rect(colour = "black", fill = NA),
        axis.line = element_blank()) +
  ylab("Maximum Distance from Colony (km)") +
  xlab("Origin") + 
  ylim(0, NA) +
  annotate("text", x = 1.5, y = max(data$max_dist) * 0.9, label = "*", size = 8)

# plot duration
p2 <- ggplot(data, aes(x = region, col = region)) +
  geom_jitter(aes(y = duration), width = 0.1, alpha = 0.3) +
  geom_point(data = avg, aes(y = mean_duration), size = 3) +
  geom_linerange(data = avg, aes(ymin = mean_duration - sd_duration, 
                                 ymax = mean_duration + sd_duration)) +
  scale_color_manual(values = c("steelblue3", "#9F4242"), guide = "none") +
  theme_classic() +
  theme(panel.border = element_rect(colour = "black", fill = NA),
        axis.line = element_blank()) +
  ylab("Trip Duration (days)") +
  xlab("Origin") +
  ylim(0, NA) +
  annotate("text", x = 1.5, y = max(data$duration) * 0.9, label = "ns", size = 5)

# plot path distance
p3 <- ggplot(data, aes(x = region, col = region)) +
  geom_jitter(aes(y = path_dist), width = 0.1, alpha = 0.3) +
  geom_point(data = avg, aes(y = mean_pathdist), size = 3) +
  geom_linerange(data = avg, aes(ymin = mean_pathdist - sd_pathdist, 
                                 ymax = mean_pathdist + sd_pathdist)) +
  scale_color_manual(values = c("steelblue3", "#9F4242"), guide = "none") +
  theme_classic() +
  theme(panel.border = element_rect(colour = "black", fill = NA),
        axis.line = element_blank()) +
  ylab("Path Distance (km)") +
  xlab("Origin") +
  ylim(0, NA) +
  annotate("text", x = 1.5, y = max(data$path_dist) * 0.9, label = "ns", size = 5)

# plot average speed
p4 <- ggplot(data, aes(x = region, col = region)) +
  geom_jitter(aes(y = avg_speed), width = 0.1, alpha = 0.3) +
  geom_point(data = avg, aes(y = mean_avgspeed), size = 3) +
  geom_linerange(data = avg, aes(ymin = mean_avgspeed - sd_avgspeed, 
                                 ymax = mean_avgspeed + sd_avgspeed)) +
  scale_color_manual(values = c("steelblue3", "#9F4242"), guide = "none") +
  theme_classic() +
  theme(panel.border = element_rect(colour = "black", fill = NA),
        axis.line = element_blank()) +
  ylab(expression("Average Speed (km "*h^-1*")")) +
  xlab("Origin") +
  ylim(0, NA) +
  annotate("text", x = 1.5, y = max(data$avg_speed) * 0.9, label = "ns", size = 5)

# plot all together
grid <- plot_grid(p1 + xlab(""), p2 + xlab(""), p3, p4, ncol = 2, labels = "AUTO")
grid + ggview::canvas(10, 10)

# export
ggsave("text/figures/trip_characteristics.png", grid, width = 10, height = 10)
