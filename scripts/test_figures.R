#----------------------------------------

# Script Name: test_figures.R

# Purpose: Test maps and Figures for visualizing minke whale results for occurrence paper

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

# path to shapefiles folder
shapefiles <- 'R:/Science/CetaceanOPPNoise/CetaceanOPPNoise_2/shapefiles'
# load land areas shapefile
north_america <- read_sf(here(shapefiles, 'coastline', 'north_america','north_america.shp')) %>%
  st_transform(crs = 4326)

coast <- read_sf("Shapes/clipped/Coastcrop.shp")

#bathymetry
bath <- readRDS("Shapes/bathymetry/bathymetry.RDS")

#------------------------------------------

#Test Map 1 - Deployment Presence----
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

TMap1 <- ggplot() +

  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = north_america, color= NA, fill="grey60") +
  #presence
  new_scale_fill()+
  geom_point(data = depl_presence, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5, alpha = 0.5)+

  scale_size(name = '% Days',
             limits = c(0, 50),
             breaks = c(0, 10, 20, 30, 40, 50))+
  
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#81BD61', '#243A18'),
                       values = scales::rescale(c(0, 0.0000001, 0.0000002, 50, 50.001, 100)),
                       limits = c(0, 50),
                       breaks = c(0, 10, 20, 30, 40, 50),
                       guide = 'legend') +

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "", x = "", y = "")

print(TMap1)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map2_deployment_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = TMap1, path = fig_folder, dpi = 400)

#-----------------------------------------------

#Test Map 2 - Station Presence----
#Percent days with minke presence by station across all years

#calculate number of recording days and percent presence per station
station_presence <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station, site_no, year)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

write.csv(station_presence, here('data', 'processed', 'station_presence.csv'))

#add station summary info to station presence
stations <- station_presence %>%
  left_join(stn_summary, by = c('station' = 'Code'))

TMap3 <- ggplot() +

  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = north_america, color= NA, fill="grey60") +

  #presence
  new_scale_fill()+
  geom_point(data = stations, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5)+
  
  scale_size(name = '% Days',
             limits = c(0, 50),
             breaks = c(0, 10, 20, 30, 40, 50))+
  
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#81BD61', '#243A18'),
                       values = scales::rescale(c(0, 0.0000001, 0.0000002, 50, 50.001, 100)),
                       limits = c(0, 50),
                       breaks = c(0, 10, 20, 30, 40, 50),
                       guide = 'legend') +
  

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "", x = "", y = "", size = "")

print(TMap3)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map3_station_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = TMap3, path = fig_folder, dpi = 400)

# Test Fig 3 - Monthly Bar Plot----

monthly.bar <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station, group, year, month)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

monthly.stn <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station, group, month)%>%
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

#-----------------------------------------------

# Figure 3 Patchwork test - Seasonal Sightings Map----
#to adjust positions of axes labels

#load sightings data
wsdb_og <- read_csv(here('data','sightings', 'WSDB_Ba_Sightings.csv'))

#format coordinates
wsdb_og$LATITUDE <- as.numeric(wsdb_og$LATITUDE)
wsdb_og$LONGITUDE <- as.numeric(wsdb_og$LONGITUDE)

#format date
wsdb_og$WS_DATE <- as.POSIXct(wsdb_og$"WS_DATE", tz = "UTC", format = "%m/%d/%Y")

#create columns for year, month and day
wsdb <- wsdb_og%>%
  mutate(year=year(WS_DATE), month = month(WS_DATE), day = yday(WS_DATE)) #so we can check seasonality

#add column for seasons
wsdb <- wsdb%>%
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
  ))

#filter for sightings between 2015 and 2025, get rid of dead/stranding records
sightings <- wsdb%>%
  filter(year >= 2015 & year <= 2025)%>%
  filter(ANIMAL_CONDITION != 'DEAD')%>%
  filter(WS_ID != '429751')

#apply order of facet plots (season order)
season.order <- c("Spring", "Summer", "Fall", "Winter")
sightings$season <- factor(sightings$season, levels = season.order)

#dataframe for season labels
seasons <- data.frame(
  season = c('Spring', 'Summer', 'Fall', 'Winter'),
  label = c('Spring', 'Summer', 'Fall', 'Winter')
)

seasons$season <- factor(seasons$season, levels = season.order)

#map seasons separately to adjust axes label positions

#SPRING

spring <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
  
  #sightings
  new_scale_fill()+
  
  geom_star(data = sightings %>% filter(season == 'Spring'), aes(x = LONGITUDE, y = LATITUDE),
            starshape = 1, colour = "black", fill = "black", size = 2, alpha = 0.7)+
  
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  
  scale_x_continuous(breaks = seq(-68, -55, by = 4),
                     guide = guide_axis(position = "top"))+
  
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  labs(title = "", x = "", y = "")+
  
  theme(axis.text.y = element_text(angle = 90, size = 8),
        axis.text.x.top = element_text(size = 8),
        axis.ticks.x.top = element_line(),
        axis.text.x.bottom = element_blank(),
        axis.ticks.x.bottom = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.title.x = element_blank(),
        plot.margin = margin(t = 5.5, r = 5.5, b = 5.5, l = 5.5)
  ) +
  
  geom_text(data = seasons %>% filter(season == 'Spring'),
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4)

#SUMMER

summer <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
  
  #sightings
  new_scale_fill()+
  
  geom_star(data = sightings %>% filter(season == 'Summer'), aes(x = LONGITUDE, y = LATITUDE),
            starshape = 1, colour = "black", fill = "black", size = 2, alpha = 0.7)+
  
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2),
                     guide = guide_axis(position = 'right')) +
  
  scale_x_continuous(breaks = seq(-68, -55, by = 4),
                     guide = guide_axis(position = "top"))+
  
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  labs(title = "", x = "", y = "")+
  
  theme(axis.text.y.right = element_text(angle = 270, size = 8),
        axis.text.x.top = element_text(size = 8),
        axis.ticks.x.top = element_line(),
        axis.text.x.bottom = element_blank(),
        axis.ticks.x.bottom = element_blank(),
        axis.text.y.left = element_blank(),
        axis.ticks.y.left = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.title.x = element_blank(),
        plot.margin = margin(t = 5.5, r = 5.5, b = 5.5, l = 5.5)
  ) +
  
  geom_text(data = seasons %>% filter(season == 'Summer'),
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4)

#FALL

fall <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
  
  #sightings
  new_scale_fill()+
  
  geom_star(data = sightings %>% filter(season == 'Fall'), aes(x = LONGITUDE, y = LATITUDE),
            starshape = 1, colour = "black", fill = "black", size = 2, alpha = 0.7)+
  
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  
  scale_x_continuous(breaks = seq(-68, -55, by = 4))+
  
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  labs(title = "", x = "", y = "")+
  
  theme(axis.text.y = element_text(angle = 90),
        axis.text = element_text(size = 8),
        plot.margin = margin(t = 5.5, r = 5.5, b = 5.5, l = 5.5)
  ) +
  
  geom_text(data = seasons %>% filter(season == 'Fall'),
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4)

#WINTER

winter <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
  
  #sightings
  new_scale_fill()+
  
  geom_star(data = sightings %>% filter(season == 'Winter'), aes(x = LONGITUDE, y = LATITUDE),
            starshape = 1, colour = "black", fill = "black", size = 2, alpha = 0.7)+
  
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2),
                     guide = guide_axis(position = 'right')) +
  
  scale_x_continuous(breaks = seq(-68, -55, by = 4))+
  
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  labs(title = "", x = "", y = "")+
  
  theme(axis.text.y.right = element_text(angle = 270, size = 8),
        axis.text.x = element_text(size = 8),
        axis.text.y.left = element_blank(),
        axis.ticks.y.left = element_blank(),
        plot.margin = margin(t = 5.5, r = 5.5, b = 5.5, l = 5.5)
  ) +
  
  geom_text(data = seasons %>% filter(season == 'Winter'),
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4)

Fig1 <- (spring | summer) /
  (fall | winter)

print(Fig1)

#-----------------------------------------------

#Extra Figure 5 - Heat Map/Tile Plot Monthly----
# % presence by station and month
# seasonal trends by station
# all years at a single station totaled together by month


#calculate monthly % presence by station
monthly <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(station, site_no, group, month)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

monthly <- monthly%>%
  complete(
    nesting(station, site_no, group),
    month = 1:12)

#grouping order
group.order <- c('Western Slope', 'Western Shelf', 'Eastern Slope', 'Eastern Shelf', 'Cabot Strait')
rev.grp.order <- rev(group.order)

#apply orders
monthly$group <- factor(monthly$group, levels = rev.grp.order)
monthly$site_no <- factor(monthly$site_no, levels = rev(1:47))

#relabel groups
group.label <- c('Western Slope' =  'Western\nSlope', 
                 'Western Shelf' =  'Western\nShelf', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Eastern Shelf' = 'Eastern\nShelf', 
                 'Cabot Strait' = 'Cabot\nStrait')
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
  
  geom_tile(data = monthly, aes(x = month, y = factor(site_no),
                                fill = perc_days)) +
  geom_text(data = monthly,
            aes(x = month,
                y = factor(site_no),
                label = ifelse(perc_days == 0, "-", "")),
            size = 2, colour = "black") +
  
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  theme_bw() +
  # 
  # scale_pattern_manual(values = c("TRUE" = "circle", "FALSE" = "none")) +
  
  scale_fill_gradientn(colours = c("white", "#C6E1B7", "#243A18"), 
                       values = scales::rescale(c(0, 5, 100)),
                       limits = c(0, 100), 
                       na.value = "grey") +
  
  labs(x = "", y = "", fill = "% Days") +
  
  theme(
    strip.background = element_blank(), 
    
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


#------------------------------------------

#Test Fig 4 - Depth----

depth.point <- all_data%>%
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
    month == "11" ~ "Fall"))%>%
  group_by(station, depth, season)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()


# szn <- depth.szn%>%
#   filter(season == "Summer")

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

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("DepthPlot_Summer", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = depth_plot, path = fig_folder, dpi = 400)


#-------------------------------------------

#Test Fig 5 - Distance from shore----

#stations dataframe
station_presence <- all_data%>%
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
      month == "11" ~ "Fall"))%>%
  group_by(station, season)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()


#add station summary info to station presence
stations <- station_presence %>%
  left_join(stn_summary, by = c('station' = 'Code'))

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

# szn <- stations_sf%>%
#   filter(season == "Summer")

distance <- ggplot(stations_sf, aes(dist_to_shore_km, perc_days)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Distance from Shore (km)",
    y = "% Days"
  ) +
  theme_minimal()

 print(distance)

 date_stamp <- format(Sys.Date(), "%Y-%m-%d")
 fig_name <- paste0("DistFromShore_Summer", date_stamp, ".png")
 fig_folder <- "figures/"
 ggsave(filename = fig_name, plot = distance, path = fig_folder, dpi = 400)
 