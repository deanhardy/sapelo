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

#===================================================================================================================
# import & tidy NOAA tidal predictions data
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

harmonic_tides <- as_tibble(raw_json$predictions) |>
  mutate(
    station = "Fort_Pulaski",
    datetime = as.POSIXct(t, format = "%Y-%m-%d %H:%M"),
    height = as.numeric(v),
    event_date = as.Date(datetime, tz = Sys.timezone()), 
  ) |>
  filter(type == "H") |>
  select(event_date, station, datetime, height)

#====================================================
# transform NOAA tidal data to subordinate station(s)
# station: Old Tower Sapelo, GA (8675622)
# station: Hudson Creek entrance (8675245)
#====================================================

# 2. Define parameters for your two substations
substations <- tibble(
  sub_name = c("Old_Tower", "Hudson_Creek"),
  height_mult = c(0.99, 1.05),  # Height multipliers
  time_add_mins = c(15, 37)    # Time adjustments in minutes
)

# 3. Initialize a list to store results and run the loop
results_list <- list()

for (i in seq_len(nrow(substations))) {
  current_sub <- substations[i, ]
  
  results_list[[i]] <- harmonic_tides %>%
    mutate(
      event_date = as.Date(datetime, tz = Sys.timezone()), 
      station = current_sub$sub_name,
      datetime = datetime + minutes(current_sub$time_add_mins),
      height = height * current_sub$height_mult
    )
}

# 4. Combine the results into a single dataframe
all_substations <- bind_rows(results_list)
predicted_tides <- bind_rows(all_substations, harmonic_tides) |>
  mutate(type = 'Predicted',
         region = if_else(station == 'Old_Tower', 'Sapelo', 'Meridian')) |>
  select(event_date, region, type, height) |>
  group_by(region, event_date) |>
  slice_max(height) |>
  ungroup()

#====================================================================
# import and tidy empirical tidal measurements data
# station: GCE ML_WaterLevel at Marsh Landing
# station Hudson Creek at Meridian Landing USGS station (022035975)
#====================================================================
filz <- list.files(path = file.path(datadir, 'gce-data'),
                   pattern= '*.csv',
                   full.names = TRUE,
                   recursive = F)

observed_tides <- NULL
for(i in 1:length(filz)) {
  OUT <- fread(filz[i],
               skip = 4,
               select = c(1,7),
               col.names = c('datetime', 'height'),
               stringsAsFactors = FALSE) |>
    mutate(datetime = as.POSIXct(datetime, tz = Sys.timezone()),
           event_date = as.Date(datetime),
           station = 'Marsh_Landing',
           region = 'Sapelo',
           height = (height+1.256) * 3.28084, #VDATUM conversion to MLLW and to feet
           type = 'Observed') |>
    filter(between(event_date, as.Date(begin_date), as.Date(end_date))) |>
    select(event_date, region, station, datetime, height, type) |>
    group_by(event_date) |>
    slice_max(height)
  
  observed_tides <- rbind(OUT, observed_tides)
}

library(dataRetrieval)

# Hudson River, Meridian, GA
siteNo <- "USGS-022035975"
pCode <- "00065" ## gage height data
statCode <- "00021" ## tidal high-high values

observed_tides2 <- read_waterdata_daily(
  monitoring_location_id = siteNo,
  parameter_code = pCode,
  statistic_id = statCode,
  time = c(begin_date, end_date),
  skipGeometry = T) |>
  rename(event_date = time) |>
  mutate(station = 'Meridian_Landing',
         region = 'Meridian',
         datetime = NA,
         height = value + 4.177, # VDATUM says Hudson Creek entrance NAVD88 0 ft is 4.177 ft in MLLW
         type = 'Observed') |>
  select(event_date, region, station, datetime, height, type)

all_observed_tides <- bind_rows(observed_tides, observed_tides2)

#=============================================
# import lunar data to filter to spring tide
# filter to max height each day for each station
#=============================================
lnr <- read.csv(file.path(datadir, 'lunar.csv')) %>%
  mutate(
    lnr_ut = as.POSIXct(date_time_gmt, format = '%Y-%m-%d %H:%M', tz = "UTC"),
    datetime = with_tz(lnr_ut, tzone = Sys.timezone()),
    event_date = as.Date(datetime, format = '%m/%d/%y', Sys.timezone()),
    station = 'Lunar'
  ) |>
  select(event_date, phase)

all_observed_tides2 <- all_observed_tides |>
  left_join(lnr) |>
  ungroup()

observed_dly_max <- all_observed_tides2 |>
  group_by(station, event_date) |>
  slice_max(height) |>
  ungroup()

#====================================================
# filter tidal data to spring tides using lag method
#====================================================
library(slider)

peak_spring_observed <- observed_dly_max %>%
  arrange(station, event_date) %>%
  group_by(station) %>%
  mutate(
    is_syzygy = !is.na(phase) & phase %in% c("Full Moon", "New Moon"),
    # Increment ID each time a new/full moon occurs
    moon_event_id = cumsum(is_syzygy),
    is_spring_window = slide_index_lgl(
      .x = is_syzygy,
      .i = event_date,
      .f = any,
      .before = lubridate::days(3)
    )
  ) %>%
  filter(is_spring_window) %>%
  # Group by station and specific lunar event to grab the max height
  group_by(station, moon_event_id) %>%
  slice_max(order_by = height, n = 1, with_ties = FALSE) %>%
  ungroup() |>
  select(event_date, region, type, height)

all_tides <- peak_spring_observed |>
  group_by(region) |>
  inner_join(predicted_tides, by = join_by(event_date, region)) |>
  select(event_date, region, height.x, height.y) |>
  rename(observed = height.x, predicted = height.y) |>
  mutate(tide_diff = observed - predicted)

#====================================================
# plot predicted v measured spring tides
#====================================================
# plot diff as bar graph
fig_bar <-
  ggplot(filter(all_tides, region == "Meridian"), aes(x = event_date, y = tide_diff*12)) +
  geom_col() + 
  scale_x_date(name = "Month/YR", date_breaks = "1 month", date_labels = "%b/%y", 
               limits = c(as.Date('2025-12-01'), as.Date('2026-12-01'))
               ) +
  scale_y_continuous(name = "Height Difference (Inches)", breaks = seq(-5, 40, by=5),
                     limits = c(-5, 40), expand = c(0,0)) +
  labs(
    title = "Meridian Spring Tide Difference (Observed - Predicted)",
    caption = 
      # "Marsh Landing Observed minus Old Tower Predicted."
      "Meridian Landing Observed minus Hudson Creek Entrance Predicted."
  ) +
  theme_bw() +
  theme(
    plot.caption = element_text(hjust = 0, size = 14),
    axis.title = element_text(size = 20), # Axis titles (e.g., "wt", "mpg")
    axis.text = element_text(size = 18),   # Tick labels (e.g., 2, 3, 4),
    plot.title = element_text(size = 20),
    legend.text = element_text(size = 18),   # Changes legend item labels
    legend.title = element_text(size = 18),   # Changes legend title
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.9),
    legend.justification.inside = c("right", "top"), # Anchors the top-right corner of the legend box
    panel.grid.major.x = element_blank(), # Removes vertical gridlines
    panel.grid.minor = element_blank(),   # Removes minor gridlines
    panel.grid.major.y = element_line(color = "#e0e0e0", linewidth = 0.4)
  )
fig_bar

# 

png(paste0(datadir, 'figures/tides_meridian_predicted_v_observed_bargraph_slide.png'), unit = 'in', height = 7.5, width = 13.33, res = 150)
fig_bar
dev.off()

# spread data for plotting actual data points
all_tides_sp <- all_tides |>
  pivot_longer(cols = 3:4, names_to = 'Tide', values_to = 'height') |>
  select(!tide_diff) |>
  mutate(Tide = str_to_sentence(Tide)) |>
  rename(Region = region)
  
# plot values as points
tides <-
  ggplot(filter(all_tides_sp, Region == 'Sapelo')) +
  geom_point(aes(event_date, height, color = Tide), size = 5) +
  scale_x_date(name = "Month/YR", date_breaks = "1 month", date_labels = "%b/%y",
               limits = c(as.Date('2025-12-01'), as.Date('2026-11-30')),
               expand = c(0,0)) +
  scale_y_continuous(name = "Height in feet (MLLW)", breaks = seq(4, 14, by=0.5),
                     limits = c(6.5, 12), expand = c(0,0)) +
  labs(title = "Sapelo Spring Tides",) + 
  theme_bw() +
  theme(
    plot.caption = element_text(hjust = 0, size = 14),
    axis.title = element_text(size = 20), # Axis titles (e.g., "wt", "mpg")
    axis.text = element_text(size = 18),   # Tick labels (e.g., 2, 3, 4),
    plot.title = element_text(size = 20),
    legend.text = element_text(size = 18),   # Changes legend item labels
    legend.title = element_text(size = 18),   # Changes legend title
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.9),
    legend.justification.inside = c("right", "top"), # Anchors the top-right corner of the legend box
    panel.grid.major.x = element_blank(), # Removes vertical gridlines
    panel.grid.minor = element_blank(),   # Removes minor gridlines
    panel.grid.major.y = element_line(color = "#e0e0e0", linewidth = 0.4)
  )
tides

png(paste0(datadir, 'figures/tides_sapelo_predicted_v_observed_slide.png'), unit = 'in', height = 7.5, width = 13.33, res = 150)
tides
dev.off()


# plot values as points
regions <-
  ggplot(filter(all_tides_sp)) +
  geom_point(aes(event_date, height, color = Region, shape = Tide), size = 5) +
  scale_x_date(name = "Month/YR", date_breaks = "1 month", date_labels = "%b/%y",
               limits = c(as.Date('2025-12-01'), as.Date('2026-11-30')),
               expand = c(0,0)) +
  scale_y_continuous(name = "Height in feet (MLLW)", breaks = seq(4, 14, by=0.5),
                     limits = c(6.5, 12), expand = c(0,0)) +
  labs(title = "Spring Tides",) + 
  theme_bw() +
  theme(
    plot.caption = element_text(hjust = 0, size = 14),
    axis.title = element_text(size = 20), # Axis titles (e.g., "wt", "mpg")
    axis.text = element_text(size = 18),   # Tick labels (e.g., 2, 3, 4),
    plot.title = element_text(size = 20),
    legend.text = element_text(size = 18),   # Changes legend item labels
    legend.title = element_text(size = 18),   # Changes legend title
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.9),
    legend.justification.inside = c("right", "top"), # Anchors the top-right corner of the legend box
    panel.grid.major.x = element_blank(), # Removes vertical gridlines
    panel.grid.minor = element_blank(),   # Removes minor gridlines
    panel.grid.major.y = element_line(color = "#e0e0e0", linewidth = 0.4)
  )
regions

png(paste0(datadir, 'figures/tides_compare_regions_predicted_v_observed_slide.png'), unit = 'in', height = 7.5, width = 13.33, res = 150)
regions
dev.off()
