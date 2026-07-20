# #----------------------------------------
# 
# # Script Name: minke_sightings.R
# 
# # Purpose: WSDB Minke Sightings to compare to PAM for minke occurrence paper
# 
# # Author: N. Colbourne 
# 
# # Date created: 2026-01
# 
# #----------------------------------------
# 
# # load packages
# library(pacman)
# p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, 
#        ggplot2, sf, ggrepel, ggstar)
# 
# #load sightings data
# wsdb_og <- read_csv(here('data','sightings', 'WSDB_Ba_Sightings.csv'))
# 
# #format coordinates
# wsdb_og$LATITUDE <- as.numeric(wsdb_og$LATITUDE)
# wsdb_og$LONGITUDE <- as.numeric(wsdb_og$LONGITUDE)
# 
# #format date
# wsdb_og$WS_DATE <- as.POSIXct(wsdb_og$"WS_DATE", tz = "UTC", format = "%m/%d/%Y")
# 
# #create columns for year, month and day
# wsdb <- wsdb_og%>%
#   mutate(year=year(WS_DATE), month = month(WS_DATE), day = yday(WS_DATE)) #so we can check seasonality
# 
# #add seasons
# wsdb <- wsdb%>%
#   mutate(season = case_when(
#     month == "12" ~ "Winter",
#     month == "1" ~ "Winter",
#     month == "2" ~ "Winter",
#     month == "3" ~ "Spring",
#     month == "4" ~ "Spring",
#     month == "5" ~ "Spring",
#     month == "6" ~ "Summer",
#     month == "7" ~ "Summer",
#     month == "8" ~ "Summer",
#     month == "9" ~ "Fall",
#     month == "10" ~ "Fall",
#     month == "11" ~ "Fall"
#   ))
# 
# #filter for sightings between 2015 and 2025
# sightings <- wsdb%>%
#   filter(year >= 2015 & year <= 2025)%>%
#   filter(ANIMAL_CONDITION != 'DEAD')%>%
#   filter(WS_ID != '429751')
# 
# #Map sightings
# 
# #land
# # path to shapefiles folder
# shapefiles <- 'R:/Science/CetaceanOPPNoise/CetaceanOPPNoise_2/shapefiles'
# # load land areas shapefile
# north_america <- read_sf(here(shapefiles, 'coastline', 'north_america','north_america.shp')) %>%
#   st_transform(crs = 4326)
# 
# #bathymetry
# bath <- readRDS("Shapes/bathymetry/bathymetry.RDS")
# 
# Map_sightings <- ggplot() +
#   
#   # add bathymetry
#   geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
#   scale_fill_distiller(palette="Blues",guide = 'none') +
#   
#   #land
#   geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
#   
#   geom_star(data = sightings, aes(x = LONGITUDE, y = LATITUDE),
#               starshape = 1, colour = "#874108", fill = "#F4903E", size = 2, alpha = 0.8)+
#   
#   theme_bw()+
#  
#   scale_y_continuous(breaks = seq(40,50, by = 2)) +
#   scale_x_continuous(breaks = seq(-70, -55, by = 2))+
#   coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
#   
#   labs(title = "", x = "", y = "") +
#   theme(axis.text.y = element_text(angle = 90))
# 
# print(Map_sightings)
# 
# date_stamp <- format(Sys.Date(), "%Y-%m-%d")
# fig_name <- paste0("sightings_", date_stamp, ".png")
# fig_folder <- "Figures/"
# ggsave(filename = fig_name, plot = Map_sightings, path = fig_folder, dpi = 400)
# 
# #--------------------------------------------
# 
# # Seasonal Sightings Map
# season.order <- c("Spring", "Summer", "Fall", "Winter")
# sightings$season <- factor(sightings$season, levels = season.order)
# 
# sightings_seasonal <- ggplot() +
# 
#   # add bathymetry
#   geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
#   scale_fill_distiller(palette="Blues",guide = 'none') +
# 
#   #land
#   geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
# 
#   #presence
# 
#   new_scale_fill()+
#   geom_star(data = sightings, aes(x = LONGITUDE, y = LATITUDE),
#             starshape = 1, colour = "black", fill = "white", size = 2, alpha = 0.8)+
#   
# 
#   facet_wrap(~season, ncol = 2, nrow = 2)+
#   
#   theme_bw()+
# 
#   scale_y_continuous(breaks = seq(40,50, by = 2),
#                      sec.axis = dup_axis()) +
#   scale_x_continuous(breaks = seq(-70, -55, by = 2))+
#   coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
# 
#   labs(title = "", x = "", y = "")+
#   theme(axis.text.y = element_text(angle = 90))
# 
# print(sightings_seasonal)
# 
# date_stamp <- format(Sys.Date(), "%Y-%m-%d")
# fig_name <- paste0("sightings_seasonal_", date_stamp, ".png")
# fig_folder <- "Figures/"
# ggsave(filename = fig_name, plot = sightings_seasonal, path = fig_folder, dpi = 400)
