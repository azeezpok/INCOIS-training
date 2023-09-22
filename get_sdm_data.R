## Copy to your project/repo/folder
## Copy this script into that your project/repo
## Create a folder called data (if you don't have) it in that repo
here::i_am("get_sdm_data.R")

library(ggplot2)
library(sf)
library("rnaturalearth")
library("rnaturalearthdata")
library(raster)
library(tidyverse)
library(robis)
library(mapview)
dir_data <- here::here("data")

# bounding box and geometry string
bbox <- sf::st_bbox(c(xmin = 41.875, xmax = 65.125, ymax = -0.125, ymin = 32.125), 
                    crs = sf::st_crs(4326))
extent_polygon <-  bbox %>% sf::st_as_sfc() %>% st_sf()
wkt_geometry <- extent_polygon$geometry %>% st_as_text()

# Get some turtle data
spp <- c("Chelonia mydas", "Caretta caretta", "Eretmochelys imbricata", "Lepidochelys olivacea", "Natator depressus", "Dermochelys coriacea")
# obs <- robis::occurrence(spp, startdate = as.Date("2000-01-01"), geometry = wkt_geometry)
fil <- here::here("data", "io-sea-turtles.csv")
# write.csv(obs, file=fil, row.names = FALSE)
obs <- read.csv(fil)

# Some clean up
cols.to.use <- c("occurrenceID", "scientificName",
                 "dateIdentified", "eventDate",
                 "decimalLatitude", "decimalLongitude", "coordinateUncertaintyInMeters",
                 "individualCount","lifeStage", "sex",
                 "bathymetry",  "shoredistance", "sst", "sss")
obs <- obs[,cols.to.use]
obs$date <- as.Date(obs$eventDate)

# Clean up
obs <- obs %>% 
  subset(bathymetry > 0 & shoredistance > 0 & coordinateUncertaintyInMeters < 200)
spp2 <- c("Chelonia mydas", "Caretta caretta")
obs <- obs %>% dplyr::filter(obs$scientificName %in% spp2)

# Save the data
fil <- here::here("data", "io-sea-turtles.csv")
readr::write_csv(obs, file=fil)

# Create a sf points object. coords in the x and y columns
sf.occ <- sf::st_as_sf(obs, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326)
mapview(sf.occ)

# Get the environmental
dir_env <- here::here("data", "env")
options(sdmpredictors_datadir = dir_env)
env_datasets <- sdmpredictors::list_datasets(terrestrial = FALSE, marine = TRUE)
layercodes <- c("BO_sstmean", "BO_bathymean", "BO22_ph", "BO2_dissoxmean_bdmean", "BO2_salinitymean_ss", "BO2_chlomean_ss", "BO21_nitratemean_ss")
env <- sdmpredictors::load_layers(layercodes, rasterstack = TRUE)
env.crop <- raster::crop(env, raster::extent(extent_polygon))
plot(env.crop)

# Convert to a stars object
env.stars <- stars::st_as_stars(env.crop) # convert to stars object
env.stars <- terra::split(env.stars)

# Get the env values at points
env.occ <- stars::st_extract(env.stars, sf::st_coordinates(sf.occ)) %>% 
  dplyr::as_tibble() %>% 
  na.omit()

fil <- here::here("data", "env_occurrence.csv")
write.csv(env.occ, file = fil, row.names = FALSE)

#get absence data

