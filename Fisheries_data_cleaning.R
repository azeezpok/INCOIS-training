# data subsetting

rm(list=ls())
library(geo)
# install.packages("geo", repos="http://r-forge.r-project.org")
# install.packages("geo", repos="http://r-forge.r-project.org", type="source")
# https://geo.r-forge.r-project.org/
library(rgdal)
library(sf)
library(maptools)
library(gridExtra)
# for plotting
library(lattice)
library(leafpop)
library(mapview)
library(ggplot2)

# read leagal fishing area shapefile
shp <- readOGR("G:/MLSDM/GIS", "Legal_area")
mapview(shp)

# convert shapefile to dataframe
polygon_dataframe = fortify(shp)
#extract lat lon information
poly <- data.frame(lon=polygon_dataframe$long,lat=polygon_dataframe$lat )


raw <- read.csv("G:/MLSDM/Data/YFT/2016_2019_fish_ocg_legal_data.csv")
dim(raw)
str(raw)

data <-geoinside(raw,poly)
summary(data)
str(data)
#coordinates(data) <- ~ lon + lat
#proj4string(data) <- "epsg:4326"
#mapview(data, cex = 1)

# define subset area
area <- data.frame(lat=c(0,25),lon=c(50,90) )
names(data)
data1 <-geoinside(data,area, col.names=c("lat", "lon"))
summary(data1)

nio_data <- data.frame(lat=data1$lat,lon=data1$lon,fdate=data1$fdate,mean_cpue=data1$mcpue,sum_KG=data1$sumKG)

coordinates(nio_data) <- ~ lon + lat
proj4string(nio_data) <- "epsg:4326"
mapview(nio_data, cex = 1)


dim(nio_data)
write.csv(nio_data, "G:/MLSDM/Data/YFT/2016_2019_NIO.csv", row.names = F)

dim(nio_data)

#



# define subset area
area <- data.frame(lat=c(0,20),lon=c(50,70) )

data_as <-geoinside(data1,area, col.names=c("lat", "lon"))
summary(data_as)

mcdata_as <- data.frame(lat=data_as$lat,lon=data_as$lon,fdate=data_as$fdate,mean_cpue=data_as$mcpue,sum_KG=data_as$sumKG, area="as")
#mcdata_as <- data_as
dim(mcdata_as)
str(mcdata_as)
write.csv(mcdata_as, "G:/MLSDM/Data/YFT/2016_2019_fish_ocg_arabian_sea_full.csv", row.names = F)

# define subset area
area2 <- data.frame(lat=c(0,25),lon=c(82,92) )

data2 <-geoinside(data,area2, col.names=c("lat", "lon"))
summary(data2)

mcdata2 <- data.frame(lat=data2$lat,lon=data2$lon,fdate=data2$fdate,mean_cpue=data2$mcpue,sum_KG=data2$sumKG,area="bob")


dim(mcdata2)
str(mcdata2)
write.csv(mcdata2, "G:/MLSDM/Data/YFT/2016_2019_fish_ocg_bay_of_bengal.csv", row.names = F)


coordinates(data_as) <- ~ lon + lat
proj4string(data_as) <- "epsg:4326"
mapview(data_as)

coordinates(mcdata2) <- ~ lon + lat
proj4string(mcdata2) <- "epsg:4326"
mapview(mcdata2)


bdata <- rbind(mcdata_as,mcdata2)
write.csv(bdata, "G:/MLSDM/Data/YFT/2016_2019_fish_as_bob.csv", row.names = F)

coordinates(bdata) <- ~ lon + lat
proj4string(bdata) <- "epsg:4326"
mapview(bdata)





