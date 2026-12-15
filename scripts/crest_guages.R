rm(list=ls())

library(tidyverse)
library(lubridate)
library(data.table)
library(readxl)

## define data directory
datadir <- '/Users/dhardy/Library/CloudStorage/OneDrive-UniversityofSouthCarolina/r_data/sapelo/water-level/'

# set dates for daily high tide graphs
date1 <- as.Date('2026-06-01') 
date2 <- as.Date('2026-06-30')

#=======================
## import & tidy data
#=======================

## define column classes
## import cleaned water level data
wls <- read_csv(paste0(datadir, 'wls_data.csv'))[,-1] %>%
  mutate(date_time_gmt = as.POSIXct(date_time_gmt, format = "%Y/%m/%d %H:%M:%S", tz = 'GMT')) %>%
  mutate(date = as.Date(date_time_gmt, format = '%m/%d/%y', tz = 'GMT')) %>%
  filter(!(transect %in% c('T5', 'T6')))

## import field measurement data
cg <- read_xlsx("/Users/dhardy/Library/CloudStorage/OneDrive-UniversityofSouthCarolina/research/sapelo/Sapelo_NSF/water_level_survey/data/sapelo-water-level-survey.xlsx",
                      sheet = 'crest_gauges',
                      skip = 0)

temp <- wls |>
  filter(site == 'T1-03' & date >= date1 & date <= date2)
