#----------------------------------------

# Script Name: summary_figures.R

# Purpose: Maps and Figures for visualizing minke whale results for occurrence paper

# Author: N. Colbourne (based on scripts by J. Stanistreet)

# Date created: 2025-10

#----------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf, ggrepel, viridis, forcats)

#load data
all_data <- readRDS(here('data', 'processed', 'minke_results.RDS'))
depl_summary <- read.csv(here('data', 'processed', 'deployment_data_full.csv'))
stn_summary <- read.csv(here('data', 'metadata', 'station_summary.csv'))

#land
land <- read_sf("Shapes/worldcountries/ne_50m_admin_0_countries.shp")%>%
  dplyr::filter(CONTINENT == "North America" )

coast <- read_sf("Shapes/clipped/Coastcrop.shp")

#bathymetry
bath <- readRDS("Shapes/bathymetry/bathymetry.RDS")

#------------------------------------------

#Map 1 - Stations Map----

#calculate number of recording days and percent presence per station
stations <- all_data%>%
  group_by(station, group, site_no)%>%
  summarise(rec_effort = sum(rec_effort))%>%
  ungroup()

#add station summary info to station presence
stations <- stations %>%
  left_join(stn_summary, by = c('station' = 'Code'))

group.order <- c('Cape Breton',
                 'Eastern Shelf',
                 'Eastern Slope',
                 'Western Shelf',
                 'Western Slope')

stations$group <- factor(stations$group, levels = group.order)

group.pal <- c('Cape Breton' = '#31D8A6',
               'Western Shelf' = '#A477BB',
               'Western Slope' = '#8ABD61',
               'Eastern Shelf' = '#F96E46',
               'Eastern Slope' = '#F8D93B')

Map1 <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
  
  #add coastline
  #geom_sf(data = coast, colour = "grey40") +
  
  #new scale for fill
  new_scale_fill() +
  
  #stations
  geom_point(data = stations, aes(x = Longitude, y = Latitude, fill = group),
            colour = "black", shape = 21, stroke = 0.5, size = 5, alpha = 0.7)+
  
  #labels
  geom_text_repel(data = stations, aes(x = Longitude, y = Latitude, label = site_no),
                  box.padding = 0.2, point.padding = 0.2, size = 4)+
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  scale_fill_manual(values = group.pal) +
  
  theme(legend.position = "none",
        axis.text = element_text(size = 10))+
  
  labs(title = "", x = "", y = "")

print(Map1)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map1_stations", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Map1, path = fig_folder, dpi = 400)

#----------------------------------------------

#Map 2 - Deployment Presence----
#Daily Presence - all deployments
#Percent days with minke presence by deployment

#calculate number of recording days and percent presence per deployment
depl_presence <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(deployment)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

depl_presence <- depl_presence%>%
  left_join(depl_summary, by = c("deployment" = "Deployment"))%>%
  select(deployment, p_days, r_days, perc_days, Latitude, Longitude )

total_rec_days <- depl_presence%>%
  summarize(total_r_days = sum(r_days))

Map2 <- ggplot() +

  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +

  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +

  #presence
  new_scale_fill()+
  geom_point(data = depl_presence, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5, alpha = 0.5)+

  scale_size(name = '% Days',
             limits = c(0, 40),
             breaks = c(0, 10, 20, 30, 40))+
  
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#81BD61', '#243A18'),
                       values = scales::rescale(c(0, 0.0000001, 0.0000002, 50, 50.001, 100)),
                       limits = c(0, 40),
                       breaks = c(0, 10, 20, 30, 40),
                       guide = 'legend') +

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "Presence by deployment", x = "", y = "")

print(Map2)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map2_deployment_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Map2, path = fig_folder, dpi = 400)

#-----------------------------------------------

#Map 3 - Station Presence----
#Percent days with minke presence by station across all years

#calculate number of recording days and percent presence per station
station_presence <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

#add station summary info to station presence
stations <- station_presence %>%
  left_join(stn_summary, by = c('station' = 'Code'))

Map3 <- ggplot() +

  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +

  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +

  #presence
  new_scale_fill()+
  geom_point(data = stations, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5)+
  
  scale_size(name = '% Days',
             limits = c(0, 40),
             breaks = c(0, 10, 20, 30, 40))+
  
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#81BD61', '#243A18'),
                       values = scales::rescale(c(0, 0.0000001, 0.0000002, 50, 50.001, 100)),
                       limits = c(0, 40),
                       breaks = c(0, 10, 20, 30, 40),
                       guide = 'legend') +
  

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "Presence by station", x = "", y = "", size = "")

print(Map3)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map3_station_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Map3, path = fig_folder, dpi = 400)

#-----------------------------------------

# #Map 4 - Seasonal Presence----

#add seasons and calculate seasonal presence by station
seasonal <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  mutate(season = case_when(
    month == "12" ~ "Winter",
    month == "1" ~ "Winter",
    month == "2" ~ "Winter",
    month == "3" ~ "Spring",
    month == "4" ~ "Spring",
    month == "5" ~ "Spring",
    month == "6" ~ "Summer",
    month == "7" ~ "Summer",
    month == "8" ~ "Summer",
    month == "9" ~ "Fall",
    month == "10" ~ "Fall",
    month == "11" ~ "Fall"
  ))%>%
  group_by(station, season)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()%>%
  left_join(stn_summary, by = c('station' = 'Code'))
              

season.order <- c("Spring", "Summer", "Fall", "Winter")
seasonal$season <- factor(seasonal$season, levels = season.order)

Map4 <- ggplot() +

  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +

  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +

  #presence

  new_scale_fill()+
  geom_point(data = seasonal, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5)+

  facet_wrap(~season, ncol = 2, nrow = 2)+
  
  scale_size(name = '% Days',
             limits = c(0, 80),
             breaks = c(0, 20, 40, 60, 80))+
  
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#81BD61', '#243A18'),
                       values = scales::rescale(c(0, 0.0000001, 0.0000002, 50, 50.001, 100)),
                       limits = c(0, 80),
                       breaks = c(0, 20, 40, 60, 80),
                       guide = 'legend') +
  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "Seasonal presence by station", x = "", y = "", size = "")

print(Map4)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map4_seasonal_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Map4, path = fig_folder, dpi = 400)

#-----------------------------------------

#Fig 5 - Heat Map/Tile Plot Monthly----
# % presence by station and month
# seasonal trends by station
# all years at a single station totaled together by month

#calculate monthly % presence by station
monthly <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station, group, month, depth)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

#station order
station.order <- c('CSE', 'CS3', 'CS2', 'CS1', 'CSW', 'CBN', 'INGO', 'SBD', 'SAB', 'SBS', 'SABW', 'SCAT', 'MLC',
                   'ChedB', 'MBK', 'MDB1', 'ESI',
                   'ELC', 'STF', 'SFD', 'SCD', 'GLNE', 'GLSW', 'MGL', 'MGE', 'GLD', 'GDSE', 'LOC', 'DAC',
                   'SBVC1', 'SBVC2', 'SBVC3', 'EMBD', 'EMBS', 'ROBP', 'ROBV', 'ROB', 
                   'WSS', 'EFC', 'FCH', 'FCM', 'GBK', 'FCD', 'CCU', 'COC',
                   'JOBW', 'GMB')
rev.stn.order <- rev(station.order)

#grouping order
group.order <- c('Western Slope', 'Bay of Fundy', 'Western Shelf', 'Eastern Slope', 'Eastern Shelf', 'Cape Breton')
rev.grp.order <- rev(group.order)

#apply orders
monthly$station <- factor(monthly$station, levels = rev.stn.order)
monthly$group <- factor(monthly$group, levels = rev.grp.order)

#relabel groups
group.label <- c('Bay of Fundy' = 'Bay of\nFundy', 
                 'Western Slope' =  'Western\nSlope', 
                 'Western Shelf' =  'Western\nShelf', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Eastern Shelf' = 'Eastern\nShelf', 
                 'Cape Breton' = 'Cape\nBreton')
monthly <- monthly%>%
  mutate(group = recode(group, !!!group.label))

#relabel months
month.label <- c('1' = 'JAN',
                 '2' = 'FEB',
                 '3' = 'MAR',
                 '4' = 'APR',
                 '5' = 'MAY',
                 '6' = 'JUN',
                 '7' = 'JUL',
                 '8' = 'AUG',
                 '9' = 'SEP',
                 '10' = 'OCT',
                 '11' = 'NOV',
                 '12' = 'DEC')
monthly <- monthly%>%
  mutate(month = recode(month, !!!month.label))

monthly.order <- c('JAN', 'FEB', 'MAR', 'APR', 'MAY', 'JUN', 'JUL', 'AUG', 'SEP', 'OCT', 'NOV', 'DEC')
monthly$month <- factor(monthly$month, levels = monthly.order)

heatmap <- ggplot() +
  
  geom_tile(data = monthly, aes(x = month, y = #fct_reorder(
                                  station, #depth, .fun = min), 
                                fill = perc_days)) +
  
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  theme_bw() +
  
  scale_fill_gradient(low = "#E8F3E2", high = "#243A18", limits = c(0, 100)) +
  
  labs(x = "", y = "", fill = "% Days") +
  
  theme(
    strip.background = element_blank(), # Removes the gray box
    
    # Remove all background grid lines
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    
    strip.text.y = element_text(angle = 0,  # Makes text horizontal
                                face = "bold"), 
    panel.spacing = unit(0.2, "lines")      # Adjusts gap between groups
  )


print(heatmap)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("TilePlot_", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = heatmap, path = fig_folder, dpi = 400)

#-----------------------------------------------

 #Fig 6 - Heat Map/Tile Plot Weekly----

#calculate weekly presence by deployment
weekly <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)),
         week = week(rec_date))%>%
  group_by(station, group, month, week)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

#station order
station.order <- c('CSE', 'CS3', 'CS2', 'CS1', 'CSW', 'CBN', 'INGO', 'SBD', 'SAB', 'SBS', 'SABW', 'SCAT', 'MLC',
                   'ChedB', 'MBK', 'MDB1', 'ESI',
                   'ELC', 'STF', 'SFD', 'SCD', 'GLNE', 'GLSW', 'MGL', 'MGE', 'GLD', 'GDSE', 'LOC', 'DAC',
                   'SBVC1', 'SBVC2', 'SBVC3', 'EMBD', 'EMBS', 'ROBP', 'ROBV', 'ROB', 
                   'WSS', 'EFC', 'FCH', 'FCM', 'GBK', 'FCD', 'CCU', 'COC',
                   'JOBW', 'GMB')
rev.stn.order <- rev(station.order)

#grouping order
group.order <- c( 'Western Slope','Bay of Fundy', 'Western Shelf', 'Eastern Slope', 'Eastern Shelf', 'Cape Breton')
rev.grp.order <- rev(group.order)

#apply orders
weekly$station <- factor(weekly$station, levels = rev.stn.order)
weekly$group <- factor(weekly$group, levels = rev.grp.order)

#relabel groups
group.label <- c('Bay of Fundy' = 'Bay of\nFundy', 
                 'Western Slope' =  'Western\nSlope', 
                 'Western Shelf' =  'Western\nShelf', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Eastern Shelf' = 'Eastern\nShelf', 
                 'Cape Breton' = 'Cape\nBreton')
weekly <- weekly%>%
  mutate(group = recode(group, !!!group.label))

#relabel months
month.label <- c('1' = 'JAN',
                 '2' = 'FEB',
                 '3' = 'MAR',
                 '4' = 'APR',
                 '5' = 'MAY',
                 '6' = 'JUN',
                 '7' = 'JUL',
                 '8' = 'AUG',
                 '9' = 'SEP',
                 '10' = 'OCT',
                 '11' = 'NOV',
                 '12' = 'DEC')
weekly <- weekly%>%
  mutate(month = recode(month, !!!month.label))

weekly.order <- c('JAN', 'FEB', 'MAR', 'APR', 'MAY', 'JUN', 'JUL', 'AUG', 'SEP', 'OCT', 'NOV', 'DEC')
weekly$month <- factor(weekly$month, levels = weekly.order)

month_breaks <- weekly%>%
  group_by(month)%>%
  summarise(first_week = min(week))%>%
  arrange(first_week)

# Define custom breaks and labels for the x-axis
custom_breaks <- month_breaks$first_week
custom_labels <- month_breaks$month

ht_weekly <- ggplot() +
  
  geom_tile(data = weekly, aes(x = week, y = station, fill = perc_days)) +
  
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  theme_bw() +
  
  scale_x_continuous(breaks = custom_breaks, labels = custom_labels,
                     expand = c(0,0)) +
  
  scale_fill_gradient(low = "#E8F3E2", high = "#243A18", limits = c(0, 100)) +
  
  labs(x = "", y = "", fill = "% Days") +
  
  theme(
    strip.background = element_blank(), # Removes the gray box
    
    # Remove all background grid lines
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    strip.text.y = element_text(angle = 0,  # Makes text horizontal
                                face = "bold"), 
    panel.spacing = unit(0.2, "lines")      # Adjusts gap between groups
  )


print(ht_weekly)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("TilePlot_weekly", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = ht_weekly, path = fig_folder, dpi = 400)

#------------------------------------------------

# Fig 6 - Monthly Bar Plot----

monthly.bar <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station, group, year, month)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

#create groups for filtering (when needed)
CB <- c('CSE', 'CS3', 'CS2', 'CS1', 'CSW', 'CBN', 'INGO', 'SBD', 'SAB', 'SBS', 'SABW', 'SCAT', 'MLC')
ShelfE <- c('ChedB', 'MBK', 'MDB1', 'ESI')
SlopeE <- c('ELC', 'STF', 'SFD', 'SCD', 'GLNE', 'GLSW', 'MGL', 'MGE', 'GLD', 'GDSE', 'LOC', 'DAC')
ShelfW <- c('SBVC1', 'SBVC2', 'SBVC3', 'EMBD', 'EMBS', 'ROBP', 'ROBV', 'ROB', 'JOBW', 'GMB')
SlopeW <- c('WSS', 'EFC', 'FCH', 'FCM', 'GBK', 'FCD', 'CCU', 'COC')

#filter for groups
month.bar <- monthly.bar %>%
filter(station %in% ShelfE)

monthly_bar <- ggplot() +

  geom_col(data = month.bar, aes(x = month, y = perc_days)) +

  facet_wrap(~station, ncol = 1, strip.position = 'left') +

  scale_y_continuous(limits = c(0, 100),
                     expand = c(0.1,0.1),
                     breaks = c(0, 50, 100)) +

  scale_x_continuous(breaks = 1:12,
                     labels = c('J', 'F', 'M', 'A', 'M', 'J', 'J', 'A', 'S', 'O', 'N', 'D'),
                     expand = c(0, 0)) +

  labs(y = 'Days present (%)',
       x = 'Month',
       title = '') +

  theme(strip.text.x = element_text(size = 8, face = 'bold'),
        panel.grid.minor.y = element_blank())

print(monthly_bar)

#------------------------------------------

#Fig 7 - Depth----

depth.point <- all_data%>%
  group_by(station, depth)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

depth_plot <- ggplot()+ 
  
  geom_point(data = depth.point, aes(x = depth, y = perc_days), size = 3, alpha = 0.7) +
  geom_text_repel() +
  geom_smooth(data = depth.point, aes(x = depth, y = perc_days), method = "lm", se = FALSE) +
  labs(
    x = "Depth (m)",
    y = "% Days"
  ) +
  
  theme_minimal()

print(depth_plot)

#-------------------------------------------

#Fig 8 - Distance to Shore----

#stations dataframe

stations_sf <-st_as_sf(stations,
                       coords = c("Longitude", "Latitude"),
                       crs = 4326)

# project to meters (important!)
stations_sf <- st_transform(stations_sf, 3857)
coast <- st_transform(coast, 3857)

# distance to shore (meters)
stations_sf$dist_to_shore_m <- st_distance(stations_sf, coast)

dist_matrix <- st_distance(stations_sf, coast)

stations_sf$dist_to_shore_m <- apply(dist_matrix, 1, min)

#convert to km
stations_sf$dist_to_shore_km <- as.numeric(stations_sf$dist_to_shore_m) / 1000

stations_sf <- stations_sf %>%
  left_join(station_presence, by = c('station' = 'station'))

ggplot(stations_sf, aes(dist_to_shore_km, perc_days)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Distance from Shore (km)",
    y = "Percent Presence"
  ) +
  theme_minimal()

