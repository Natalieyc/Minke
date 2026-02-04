#----------------------------------------

# Script Name: minke_sightings.R

# Purpose: WSDB Minke Sightings to compare to PAM for minke occurrence paper

# Author: N. Colbourne 

# Date created: 2026-01

#----------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf, ggrepel)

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

#add seasons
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

#filter for sightings between 2015 and 2025
sightings <- wsdb%>%
  filter(year >= 2015 & year <= 2025)

#filter out GSL and NFLD sightings
# sightings <- sightings%>%
#   filter(!(LATITUDE >= 46 & LATITUDE <= 69.97 & LONGITUDE >= -70 & LONGITUDE <= -61))%>%
#   filter(!(LATITUDE >= 47.4 & LATITUDE <= 69.97 & LONGITUDE >= -70 & LONGITUDE <= -59.7))%>%
#   filter(!(LATITUDE >= 48 & LATITUDE <= 69.97 & LONGITUDE >= -70 & LONGITUDE <= -50))%>%
#   filter(!(LATITUDE >= 44 & LATITUDE <= 69.97 & LONGITUDE >= -56 & LONGITUDE <= -50))%>%
#   filter(!( LONGITUDE <= -69))%>%
#   #remove sighting on land
#   filter(!(LATITUDE == 45.96770 & LONGITUDE == -66.90800))

#Map sightings

#land
land <- read_sf("Shapes/worldcountries/ne_50m_admin_0_countries.shp")%>%
  dplyr::filter(CONTINENT == "North America" )

#bathymetry
bath <- readRDS("Shapes/bathymetry/bathymetry.RDS")

Map_sightings <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
  
  #stations
  geom_point(data = sightings, aes(x = LONGITUDE, y = LATITUDE),
             colour = "black",fill = "white", shape = 21, stroke = 0.5, size = 2)+
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,52, by = 5)) +
  scale_x_continuous(breaks = seq(-72, -50, by = 5))+
  coord_sf(xlim = c(-72, -50), ylim = c(52, 40), expand = FALSE)+
  
  labs(title = "WSDB Sightings (2015 - 2024)", x = "", y = "")

print(Map_sightings)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map_sightings_", date_stamp, ".png")
fig_folder <- "Figures/"
ggsave(filename = fig_name, plot = Map_sightings, path = fig_folder, dpi = 400)

#--------------------------------------------

# Seasonal Sightings Map
season.order <- c("Spring", "Summer", "Fall", "Winter")
sightings$season <- factor(sightings$season, levels = season.order)

sightings_seasonal <- ggplot() +

  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +

  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +

  #presence

  new_scale_fill()+
  geom_point(data = sightings, aes(x = LONGITUDE, y = LATITUDE),
             colour = "black", fill = "white", shape = 21, stroke = 0.5)+

  facet_wrap(~season, ncol = 2, nrow = 2)+
  
  theme_bw()+

  scale_y_continuous(breaks = seq(40,52, by = 5)) +
  scale_x_continuous(breaks = seq(-72, -50, by = 5))+
  coord_sf(xlim = c(-72, -50), ylim = c(52, 40), expand = FALSE)+

  labs(title = "WSDB Sightings - Seasonal (2015 - 2024)", x = "", y = "")

print(sightings_seasonal)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("sightings_seasonal_", date_stamp, ".png")
fig_folder <- "Figures/"
ggsave(filename = fig_name, plot = sightings_seasonal, path = fig_folder, dpi = 400)
