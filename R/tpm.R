##' tpm
##'
##' Plot the transition probability matrix for a given covariate 
##' for each individual and the mean trend line
##'
##' @title tpm
##' 
##' @param model hmm model produced with hmmTMB::hmm$fit()
##' @param var the covariate to be plotted 
##'
##' @import hmmTMB
##' @import tidyverse
##' @import cowplot
##' 
##' @export

tpm <- function(model, var){
  
  #plot transition probabilities of Transit -> ARS
  tpm1 <- model$plot("tpm", var = var, i = 2, j = 1)
  
  # plot transition probability of ARS -> ARS
  tpm2 <- model$plot("tpm", var = var, i = 1, j = 1)
  
  # plot transition probability of ARS -> Transit
  tpm3 <- model$plot("tpm", var = var, i = 1, j = 2)
  
  #extract geom_line data
  tpm1data <- tpm1$data %>%
    select(var, prob)
  tpm2data <- tpm2$data %>%
    select(var, prob)
  tpm3data <- tpm3$data %>%
    select(var, prob)
  
  # combine together
  data <- bind_rows(
    tpm1data %>% mutate(transition = "Transit to ARS"),
    tpm2data %>% mutate(transition = "Remain in ARS"),
    tpm3data %>% mutate(transition = "ARS to Transit")
  )
  
  # plot both transition probabilities together
  p1 <- ggplot(data, aes(x = var, y = prob, colour = transition)) +
    geom_line(linewidth = 1) +
    ylab("Transition Probability") +
    xlab(var) +
    theme_minimal() +
    scale_y_continuous(expand = c(0, 0), limits = c(0 , 1)) +
    theme(panel.border = element_rect(colour = "grey60", fill = NA)) +
    scale_colour_manual(values = c("darkred", "steelblue4", "orange2"),
                        name = "Transition") 
  p1
  
  return(p1)
  
}