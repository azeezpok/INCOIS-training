# YFT monthly mean

rm(list=ls())
library(tidyverse)
library(geo)
library(rgdal)
library(sf)
library(maptools)
library(gridExtra)
# for plotting
library(lattice)
library(leafpop)
library(mapview)
#library(vapoRwave)
library(viridis)
library(ggplot2)

nio_data <- read.csv("G:/MLSDM/Data/YFT/2016_2019_fish_as_bob.csv")
str(nio_data)
nio_data$fdate <- as.Date(nio_data$fdate)

nio_data$month <- as.factor(substring(nio_data$fdate,6,7))

nio_data$mean_cpue2 <- nio_data$mean_cpue

summary(nio_data)

count(nio_data$area)

monthly_mean_cpue <- nio_data %>%
  group_by(month,area)%>%
  summarise(mean_cpue = mean(mean_cpue,na.rm =T), 
            sd_cpue=sd(mean_cpue2,na.rm =T), n= n())

str(monthly_mean_cpue) 
head(monthly_mean_cpue)
monthly_mean_cpue$se <- monthly_mean_cpue$sd_cpue/sqrt(monthly_mean_cpue$n)

monthly_mean_cpue$area <- as.factor(monthly_mean_cpue$area)


G <- ggplot(data=monthly_mean_cpue, aes(x=month, y=mean_cpue, fill=area)) +
  geom_bar(stat="identity", position=position_dodge())+
  scale_fill_brewer(palette="Paired")+
  geom_errorbar(aes(ymin=mean_cpue-se, 
                    ymax=mean_cpue+se), 
                width=.2,
                position=position_dodge(.9))+
  theme_minimal()  
  
G

G+facet_grid(~area)
  
# boxplot
GG <-  ggplot(nio_data, aes(x=month, y=mean_cpue, fill=area)) + 
 geom_boxplot()

GG
# separate
GG+facet_grid(~area)

  