#========================================================================
# script for disparities in predicted vs measured spring tides
# by: dean hardy
#========================================================================

rm(list=ls())

library(httr2)
library(jsonlite)
library(dplyr)
library(tidyverse)
library(lubridate)
library(data.table)

## define data directory
datadir <- '/Users/dhardy/Library/CloudStorage/OneDrive-UniversityofSouthCarolina/r_data/sapelo/water-level/'

# set parameters
begin_date = as.Date("2025-12-01")
end_date = as.Date("2026-11-30")

#========================================
# import lunar data & join with tidal
#========================================
lnr <- read.csv(file.path(datadir, 'lunar.csv')) %>%
  mutate(
    lnr_ut = as.POSIXct(date_time_gmt, format = '%Y-%m-%d %H:%M', tz = "UTC"),
    lnr_lt = with_tz(lnr_ut, tzone = Sys.timezone()),
    # phase = ifelse(phase == 'New Moon', 'New', 'Full'),
    event_date = as.Date(lnr_lt, format = '%m/%d/%y', Sys.timezone())
  ) |>
  select(event_date, lnr_lt, phase)

#===================================================================================================================
# import & tidy data
# call one quarter of data for year
# station: Fort Pulaski, GA (8670870)
# api info: https://api.tidesandcurrents.noaa.gov/api/prod/
#===================================================================================================================

req <- request("https://api.tidesandcurrents.noaa.gov/api/prod/datagetter") |>
  req_url_query(
    station = "8670870",
    product = "predictions",   # or "water_level", "predictions"
    interval = "hilo",
    begin_date = begin_date,
    end_date = end_date,
    datum = "MLLW",
    time_zone = "lst_ldt",
    units = "english",           # or "metric"
    format = "json"              # or "csv"
  )

resp <- req_perform(req)
raw_json <- resp_body_json(resp, simplifyVector = TRUE)

tide_prd <- as_tibble(raw_json$predictions) |>
  mutate(
    tide_lt = as.POSIXct(t, format = "%Y-%m-%d %H:%M"),
    height = as.numeric(v)
  ) |>
  filter(type == "H") |>
  select(tide_lt, height)

#========================================
# convert data to subordinate station(s)
# & filter to highest daily tide
# station: Old Tower Sapelo, GA (8675622)
# station: Hudson Creek entrance (8675245)
#========================================
tide_otprd_dly <- tide_prd |>
  mutate(
    prd_lt = tide_lt + minutes(15),
    prd = height*0.99,
    event_date = as.Date(prd_lt, tz = Sys.timezone())
    ) |>
  group_by(event_date) |>
  slice_max(height) |>
  select(event_date, prd_lt, prd) %>%
  filter(between(event_date, as.Date(begin_date), as.Date(end_date))) |>
  left_join(lnr) |>
  ungroup()

tide_hcprd_dly <- tide_prd |>
  mutate(
    prd_lt = tide_lt + minutes(37),
    prd = height*1.05,
    event_date = as.Date(prd_lt, tz = Sys.timezone())
  ) |>
  group_by(event_date) |>
  slice_max(height) |>
  select(event_date, prd_lt, prd) %>%
  filter(between(event_date, as.Date(begin_date), as.Date(end_date))) |>
  left_join(lnr) |>
  ungroup()

#===============================================
# import and tidy tidal measurements
# station: GCE ML_WaterLevel at Marsh Landing
#===============================================
filz <- list.files(path = file.path(datadir, 'gce-data'),
                   pattern= '*.csv',
                   full.names = TRUE,
                   recursive = F)

tide_msd <- NULL
for(i in 1:length(filz)) {
  OUT <- fread(filz[i],
               skip = 4,
               select = c(1,7),
               col.names = c('msd_ut', 'measured'),
               stringsAsFactors = FALSE)
  tide_msd <- rbind(OUT, tide_msd)
}

tide_msd_dly <- tide_msd |>
  mutate(msd_lt = with_tz(msd_ut, tzone = Sys.timezone()),
    event_date = as.Date(msd_lt, tz = Sys.timezone())
  ) |>
  group_by(event_date) |>
  slice_max(measured) |>
  select(event_date, msd_lt, measured) |>
  mutate(measured = (measured+1.256) * 3.28084) |>
  filter(between(event_date, as.Date(begin_date), as.Date(end_date))) |>
  left_join(lnr) |>
  ungroup()

#====================================================
# filter tidal data to spring tides using lag method
#====================================================
library(slider)
library(tidyr)

tide_prd_sp <- tide_prd_dly %>%
  # 1. Find the max tide within 3 rows before and 3 rows after each row
  mutate(
    spring_prd = slide(
      .x = pick(prd_lt, predicted),
      .f = ~ slice_max(.x, order_by = predicted, n = 1, with_ties = FALSE),
      .before = 3,
      .after = 3
    )
  ) %>%
  # 2. Keep only the rows that actually have a moon phase recorded
  filter(!is.na(phase) & phase %in% c('Full Moon', 'New Moon')) %>%
  # 3. Unpack the nested peak_event data frame into normal columns
  unnest(spring_prd, names_sep = "_") %>%
  # 5. Clean up data frame for export
  select(event_date, prd_lt, predicted)

tide_msd_sp <- tide_msd_dly %>%
  # 1. Find the max tide within 3 rows before and 3 rows after each row
  mutate(
    spring_msd = slide(
      .x = pick(msd_lt, measured),
      .f = ~ slice_max(.x, order_by = measured, n = 1, with_ties = FALSE),
      .before = 3,
      .after = 3
    )
  ) %>%
  # 2. Keep only the rows that actually have a moon phase recorded
  filter(!is.na(phase) & phase %in% c('Full Moon', 'New Moon')) %>%
  # 3. Unpack the nested peak_event data frame into normal columns
  unnest(spring_msd, names_sep = "_") %>%
  # 5. Clean up data frame for export
  select(event_date, msd_lt, measured)

tide_sp <- left_join(tide_prd_sp, tide_msd_sp) |>
  mutate(tide_diff = measured - predicted)
  
tide_sp_l <- tide_sp |>
  select(event_date, predicted, measured) |>
  pivot_longer(cols = 2:3, names_to = 'tide', values_to = 'height')

#====================================================
# plot predicted v meeasured spring tides
#====================================================
# plot values as points
tides <- 
  ggplot(tide_sp_l) + 
  geom_point(aes(event_date, height, color = tide), size = 2) + 
  scale_x_date(name = "Month", date_breaks = "1 month", date_labels = "%b", 
               limits = c(as.Date('2025-12-01'), as.Date('2026-11-30')), 
               expand = c(0,0)) +
  scale_y_continuous(name = "Height in feet (MLLW)", breaks = seq(6.5, 10, by=0.5),
                     limits = c(6.5, 10), expand = c(0,0)) +
  scale_color_manual(name='Spring Tide',
                     breaks=c('predicted', 'measured'),
                     values=c('predicted'='black', 'measured'='red')) +
  theme_bw()
tides

png(paste0(datadir, 'figures/tides_predicted_v_measured_slide.png'), unit = 'in', height = 6.5, width = 13.33, res = 150)
tides
dev.off()

# plot diff as bar graph
fig_bar <- 
  ggplot(tide_sp) + 
  geom_col(aes(event_date, tide_diff*12), width = 5) + 
  scale_x_date(name = "Month", date_breaks = "1 month", date_labels = "%b/%y", 
               limits = c(as.Date('2025-12-01'), as.Date('2026-11-30')), 
               expand = c(0,0)) +
  scale_y_continuous(name = "Height Difference (Inches)", breaks = seq(-4, 15, by=1),
                     limits = c(-4, 15), expand = c(0,0)) +
  # scale_color_manual(name='Spring Tide',
  #                    breaks=c('predicted', 'measured'),
  #                    values=c('predicted'='black', 'measured'='red')) +
  theme_bw() + 
  ggtitle('Spring Tides: Marsh Landing Measurement - Old Tower Prediction')
fig_bar

png(paste0(datadir, 'figures/tides_predicted_v_measured_bargraph_slide.png'), unit = 'in', height = 6.5, width = 13.33, res = 150)
fig_bar
dev.off()
