#load into R library
library(tidyverse)
library(sf) # simple features
library (terra) # for raster
library(tmap) # Thematic maps are geographical maps in which spatial data distributions are visualized

#load the copepod data into R studio
dat <- read_csv("data/data-for-course/copepods_raw.csv")
dat

ggplot(dat) + 
  aes(x = longitude, y = latitude, color = richness_raw) +
  geom_point()

ggplot(dat, aes(x = latitude, y = richness_raw)) + 
  stat_smooth() + 
  geom_point()

sdat <- st_as_sf(
  dat,
  coords = c("longitude", "latitude"),
  crs = 4326
)

crs4326 <- st_crs(4326)
crs4326 # look at the whole CRS
crs4326$Name # pull out just the name of the crs
crs4326$wkt

# Check the corrected label.
sf::st_crs(sdat)
sdat

plot(sdat["richness_raw"])

plot(sdat)

# using tmap
tm_shape(sdat) +
  tm_dots(col = "richness_raw")

tmap_save(tm1, filename = "Richness-map.png", 
          width = 600, height = 600)

aus <- st_read("data/data-for-course/spatial-data/Aussie/Aussie.shp")

shelf <- st_read("data/data-for-course/spatial-data/aus_shelf/aus_shelf.shp")

aus

tm_shape(shelf) + 
  tm_polygons()

tm1 <- tm_shape(shelf, bbox = sdat) +
  tm_polygons() +
  tm_shape(aus) +
  tm_polygons() +
  tm_shape(sdat) +
  tm_dots()
