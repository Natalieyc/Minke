#Minke Occurrence Figures
#N. Colbourne Nov. 2025

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf)

#load data
all_data <- readRDS(here('data', 'processed', 'minke_results.RDS'))

#land
land <- read_sf("Shapes/worldcountries/ne_50m_admin_0_countries.shp")%>%
  dplyr::filter(CONTINENT == "North America" )

#bathymetry
bath <- readRDS("Shapes/bathymetry/bathymetry.RDS")

# 
# #Map 1 - Deployment Presence----
# #Daily Presence - all deployments
# #Percent days with minke presence by deployment
# 
# Map1 <- ggplot() +
#   
#   # add bathymetry
#   geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
#   scale_fill_distiller(palette="Blues",guide = 'none') +
#   
#   #land
#   geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
#   
#   #presence
#   new_scale_fill()+
#   geom_point(data = daily_presence, aes(x = Lon, y = Lat, size = percent_days, fill = percent_days == 0), 
#              colour = "black", shape = 21, stroke = 0.5)+
#   
#   scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "#62924d"),
#                     guide = "none") +
#   
#   theme_bw()+
#   
#   scale_y_continuous(breaks = seq(40,50, by = 2)) +
#   scale_x_continuous(breaks = seq(-70, -55, by = 2))+
#   scale_colour_manual(values = "black")+
#   coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+
#   
#   labs(title = "Presence by deployment", x = "", y = "", size = "% days with Ba")
# 
# print(Map1)
# 
# date_stamp <- format(Sys.Date(), "%Y-%m-%d")
# fig_name <- paste0("Map1_", date_stamp, ".png")
# fig_folder <- "Figures/"
# ggsave(filename = fig_name, plot = Map1, path = fig_folder, dpi = 400)
# 
# 
# #Map 2 - Station Presence----
# #Percent days with minke presence by station across all years
# 
# Map2 <- ggplot() +
#   
#   # add bathymetry
#   geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
#   scale_fill_distiller(palette="Blues",guide = 'none') +
#   
#   #land
#   geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
#   
#   #presence
#   new_scale_fill()+
#   geom_point(data = station_presence, aes(x = Lon, y = Lat, size = total_percent_days, fill = total_percent_days == 0), 
#              colour = "black", shape = 21, stroke = 0.5)+
#   
#   scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "#62924d"),
#                     guide = "none") +
#   
#   theme_bw()+
#   
#   scale_y_continuous(breaks = seq(40,50, by = 2)) +
#   scale_x_continuous(breaks = seq(-70, -55, by = 2))+
#   scale_colour_manual(values = "black")+
#   coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+
#   
#   labs(title = "Presence by station (all years)", x = "", y = "", size = "% days with Ba")
# 
# print(Map2)
# 
# date_stamp <- format(Sys.Date(), "%Y-%m-%d")
# fig_name <- paste0("Map2_", date_stamp, ".png")
# fig_folder <- "Figures/"
# ggsave(filename = fig_name, plot = Map2, path = fig_folder, dpi = 400)
# 
# 
# #Map 3 - Seasonal Presence----
# 
# season.order <- c("Winter", "Spring", "Summer", "Fall")
# seasonal_presence$season <- factor(seasonal_presence$season, levels = season.order)
# 
# Map3 <- ggplot() +
#   
#   # add bathymetry
#   geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
#   scale_fill_distiller(palette="Blues",guide = 'none') +
#   
#   #land
#   geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
#   
#   #presence
#   
#   new_scale_fill()+
#   geom_point(data = seasonal_presence, aes(x = Lon, y = Lat, size = seasonal_percent, fill = seasonal_percent == 0), 
#              colour = "black", shape = 21, stroke = 0.5)+
#   
#   facet_wrap(~season, ncol = 2, nrow = 2)+
#   
#   scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "darkgreen"),
#                     guide = "none") +
#   
#   theme_bw()+
#   
#   scale_y_continuous(breaks = seq(40,50, by = 2)) +
#   scale_x_continuous(breaks = seq(-70, -55, by = 2))+
#   scale_colour_manual(values = "black")+
#   coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+
#   
#   labs(title = "Seasonal presence by station", x = "", y = "", size = "% days with Ba")
# 
# print(Map3)
# 
# date_stamp <- format(Sys.Date(), "%Y-%m-%d")
# fig_name <- paste0("Map3_", date_stamp, ".png")
# fig_folder <- "Figures/"
# ggsave(filename = fig_name, plot = Map3, path = fig_folder, dpi = 400)
