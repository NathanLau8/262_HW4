#' Biodiversity
#'
#' This function determines the biodiversity index of sampled species
#' @param sample_1 list of sampled species
#' @param n number of each individual species
#' @param N total number of all species
#' @param D diversity index
#'

#load packages
library(tidyverse)
library(here)
library(ggplot2)

#define biodiversity index function
biodiv_index = function(x) {
  n <- table(x) #create a table of species-counts
  N <- sum(n) #sum all species
  result = sum((n*(n-1))/(N*(N-1))) #Simpson biodiversity index formula
  return(result)
}

#create a vector of the possible species
possible.species <- c("grouse", "kingfisher", "thrush", "pheasant", "egret")

#sample data to test biodiv_index function
sample_1 <- sample(possible.species, size = 60, prob = c(0.3, 0.05, 0.25, 0.2, 0.2), replace = T)

#create a data frame of the sample
species_sampled <- as.data.frame(sample_1) |>
  rename(species = sample_1) |>
  mutate(species = as.factor(species)) #make species a factor

#run the function on the sampled data data frame
biodiv_index(species_sampled$species)