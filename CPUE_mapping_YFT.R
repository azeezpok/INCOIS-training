# plot monthly CPUE distribution maps
rm(list=ls())

# libraries
library(dplyr)
library(ggplot2)

# bob data
bob <- read.csv("G:/MLSDM/Data/YFT/2016_2019_fish_ocg_bay_of_bengal.csv")
# as data
as <- read.csv("G:/MLSDM/Data/YFT/2016_2019_fish_ocg_arabian_sea.csv")

