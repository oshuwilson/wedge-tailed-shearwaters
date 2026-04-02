#-------------------------------------------------------------------------------
# Plot Hidden Markov Model State Transition Probabilities
#-------------------------------------------------------------------------------

rm(list=ls())
setwd("~/OneDrive - University of Southampton/Documents/Placement/Writeup 2")

library(tidyverse)
library(hmmTMB)
library(cowplot)

#-------------------------------------------------------------------------------
# Seychelles
#-------------------------------------------------------------------------------

# define region
region <- "seychelles"

# define variables based on model selection
if(region == "seychelles"){
  vars <- c("depth", "sst", "mld", "wind", "sal")
} 
if(region == "reunion"){
  vars <- c("slope", "sst", "wind", "eke", "sstgrad")
}

# load model
model <- readRDS(paste0("output/hmm/hmm_model_", region, "_3.RDS"))

# for each var
for(this_var in vars){
  print(this_var)
  
  # plot transition probabilities of Transit -> ARS
  tpm1 <- model$plot("tpm", var = this_var, i = 2, j = 1)
  
  # extract geom_line data
  tpm1data <- tpm1$data %>%
    select(var, prob)
  
  # add a column for the variable
  tpm1data <- tpm1data %>%
    mutate(variable = this_var)
  
  # rename columns
  tpm1data <- tpm1data %>%
    rename(value = var, probability = prob)
  
  # combine with all variables
  if(this_var == vars[1]){
    all_tpm_data <- tpm1data
  } else {
    all_tpm_data <- bind_rows(all_tpm_data, tpm1data)
  }
}

# substitute variable names with full names
all_tpm_data <- all_tpm_data %>%
  mutate(variable = case_when(
    variable == "depth" ~ "Depth (m)",
    variable == "sst" ~ "Sea Surface Temperature (°C)",
    variable == "mld" ~ "Mixed Layer Depth (m)",
    variable == "wind" ~ "Wind Velocity (m/s)",
    variable == "sal" ~ "Salinity (PSU)",
    variable == "slope" ~ "Slope (°)",
    variable == "eke" ~ "EKE (m²/s²)",
    variable == "sstgrad" ~ "Sea Surface Temperature Gradient (°C/km)"
  ))

# change region to sentence case
region <- str_to_sentence(region)

# plot
p1 <- ggplot() + 
  geom_line(data = all_tpm_data, aes(x = value, y = probability), linewidth = 1,
            col = "#9F4242") +
  facet_wrap(~ variable, scales = "free_x") +
  ylab("Transit to ARS State Transition Probability") +
  xlab("Predictor Value") +
  theme_minimal() +
  scale_y_continuous(limits = c(0 , 1)) +
  theme(panel.border = element_rect(colour = "grey60", fill = NA)) +
  ggtitle(region)
p1 


#-------------------------------------------------------------------------------
# Reunion
#-------------------------------------------------------------------------------

# clean up
rm(list = setdiff(ls(), "p1"))

# define region
region <- "reunion"

# define variables based on model selection
if(region == "seychelles"){
  vars <- c("depth", "sst", "mld", "wind", "sal")
} 
if(region == "reunion"){
  vars <- c("slope", "sst", "wind", "eke", "sstgrad")
}

# load model
model <- readRDS(paste0("output/hmm/hmm_model_", region, "_3.RDS"))

# for each var
for(this_var in vars){
  print(this_var)
  
  # plot transition probabilities of Transit -> ARS
  tpm1 <- model$plot("tpm", var = this_var, i = 2, j = 1)
  
  # extract geom_line data
  tpm1data <- tpm1$data %>%
    select(var, prob)
  
  # add a column for the variable
  tpm1data <- tpm1data %>%
    mutate(variable = this_var)
  
  # rename columns
  tpm1data <- tpm1data %>%
    rename(value = var, probability = prob)
  
  # combine with all variables
  if(this_var == vars[1]){
    all_tpm_data <- tpm1data
  } else {
    all_tpm_data <- bind_rows(all_tpm_data, tpm1data)
  }
}

# substitute variable names with full names
all_tpm_data <- all_tpm_data %>%
  mutate(variable = case_when(
    variable == "depth" ~ "Depth (m)",
    variable == "sst" ~ "Sea Surface Temperature (°C)",
    variable == "mld" ~ "Mixed Layer Depth (m)",
    variable == "wind" ~ "Wind Velocity (m/s)",
    variable == "sal" ~ "Salinity (PSU)",
    variable == "slope" ~ "Slope (°)",
    variable == "eke" ~ "Eddy Kinetic Energy (m²/s²)",
    variable == "sstgrad" ~ "Sea Surface Temperature Gradient (°C/km)"
  ))

# change region to sentence case
region <- str_to_sentence(region)

# add an accent to the e of Reunion
region <- str_replace(region, "e", "é")

# plot
p2 <- ggplot() + 
  geom_line(data = all_tpm_data, aes(x = value, y = probability), linewidth = 1,
            col = "steelblue3") +
  facet_wrap(~ variable, scales = "free_x") +
  ylab("Transit to ARS State Transition Probability") +
  xlab("Predictor Value") +
  theme_minimal() +
  scale_y_continuous(limits = c(0 , 1)) +
  theme(panel.border = element_rect(colour = "grey60", fill = NA)) +
  ggtitle(region)
p2


#-------------------------------------------------------------------------------
# Plot Together
#-------------------------------------------------------------------------------

# change line colours to match regions
p1 + scale_color_manual(values = c("steelblue4")) +
  theme(legend.position = "none")
p1

grid <- plot_grid(p1, p2, ncol = 1, labels = "AUTO")
grid + ggview::canvas(width = 9, height = 13)

# export
ggsave("text/figures/state_transition_probabilities.png", grid, width = 9, height = 13, units = "in", dpi = 300)
