rm(list=ls())

library(tidyverse)
library(sf)
library(lubridate)
library(readxl)

## define data directory
datadir <- '/Users/dhardy/Library/CloudStorage/OneDrive-UniversityofSouthCarolina/r_data/sapelo/'

## import parcel owner data and trans
parcels <- st_read(file.path(datadir, 'spatial-data/parcel_data_export/parcel_data.geojson'), stringsAsFactors = F) %>%
  st_transform(4326) %>%
  mutate(owner = ifelse(is.na(owner), 'unknown', owner)) %>%
  filter(gis_acres != 'NA') %>%
  mutate(own3cat = if_else(own3cat == 'Outsider', 'Non-traditional', 
                           if_else(own3cat == 'Other', 'County', own3cat))) %>%
  mutate(own3cat = fct_relevel(own3cat, c('Descendant', 'Heritage Authority', 'Non-traditional', 'County'))) %>%
  arrange(own3cat) %>%
  st_transform(crs = 26917)

## import water level data
hobo <- st_read(file.path(datadir, 'spatial-data/hobo_sites/hobo_sites2.shp'), stringsAsFactors = F) %>%
  st_transform(4326) |>
  dplyr::select(site) |>
  rename(site_old = site)

wls.info <- read.csv(file.path(datadir, 'water-level/wls-info.csv')) %>%
  mutate(site = transect_site,
         site_old = as.character(site_old))

hobo2 <- left_join(hobo, wls.info, by = 'site_old') %>%
  st_transform(crs = 26917)

## prep background imagery
## https://tmieno2.github.io/R-as-GIS-for-Economists/create-maps.html

# Define rotation angle (in degrees) and center coordinates (lon_0, lat_0)
angle <- -56 
lon_center <- -81.26
lat_center <- 31.43

# Create custom Oblique Mercator PROJ string
crs_rotated <- sprintf(
  "+proj=omerc +lat_0=%f +lonc=%f +alpha=%f +gamma=0 +k=1 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs",
  lat_center, lon_center, angle
)

bbox <- st_bbox(-81.262, 31.39, -81.245, 31.4)

ggplot() + 
  geom_sf(data = parcels) + 
  geom_sf(data = hobo2,
          color = 'blue') +
  # coord_sf(crs = crs_rotated,
  #          xlim = c(bbox["xmin"], bbox["xmax"]),
  #          ylim = c(bbox["ymin"], bbox["ymax"]),
  #          expand = TRUE # Set to TRUE if you want a small margin around the target layer
  #          ) + 
  theme_bw()

