#----------------------------------------

# Script Name: summary_figures.R

# Purpose: Maps and Figures for minke occurrence paper

# Author: N. Colbourne (based on scripts by J. Stanistreet)

# Date created: 2025-10

#----------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf, ggrepel, viridis)

#load data
all_data <- readRDS(here('data', 'processed', 'minke_results.RDS'))
depl_summary <- read.csv(here('data', 'processed', 'deployment_data_full.csv'))
stn_summary <- read.csv(here('data', 'metadata', 'station_summary.csv'))

#land
land <- read_sf("Shapes/worldcountries/ne_50m_admin_0_countries.shp")%>%
  dplyr::filter(CONTINENT == "North America" )

#bathymetry
bath <- readRDS("Shapes/bathymetry/bathymetry.RDS")

#------------------------------------------

#Map 1 - Stations Map----

#calculate number of recording days and percent presence per station
stations <- all_data%>%
  group_by(station)%>%
  summarise(rec_effort = sum(rec_effort))%>%
  ungroup()

#add station summary info to station presence
stations <- stations %>%
  left_join(stn_summary, by = c('station' = 'Code'))

Map1 <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
  
  #stations
  geom_point(data = stations, aes(x = Longitude, y = Latitude),
             colour = "black",fill = "white", shape = 21, stroke = 0.5, size = 2)+
  
  #labels
  geom_text_repel(data = stations, aes(x = Longitude, y = Latitude, label = station),
                  box.padding = 0.2, point.padding = 0.2, segment.color = 'grey50', size = 2.2)+
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+
  
  labs(title = "", x = "", y = "")

print(Map1)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map1_", date_stamp, ".png")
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
             colour = "black", shape = 21, stroke = 0.5)+

  scale_size(name = 'Days present (%)',
             limits = c(0, 40),
             breaks = c(0, 10, 20, 30, 40))+
  
  scale_fill_gradientn(name = 'Days present (%)',
                       colours = c('white', '#fed976', '#cc4c02'),
                       values = scales::rescale(c(0, 0.0000001, 0.0000002, 50, 50.001, 100)),
                       limits = c(0, 40),
                       breaks = c(0, 10, 20, 30, 40),
                       guide = 'legend') +

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "Presence by deployment", x = "", y = "", size = "% days with Ba")

print(Map2)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map2_", date_stamp, ".png")
fig_folder <- "Figures/"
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
  geom_point(data = stations, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days == 0),
             colour = "black", shape = 21, stroke = 0.5)+

  scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "#62924d"),
                    guide = "none") +

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "Presence by station (all years)", x = "", y = "", size = "% days with Ba")

print(Map3)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map3_", date_stamp, ".png")
fig_folder <- "Figures/"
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
  geom_point(data = seasonal, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days == 0),
             colour = "black", shape = 21, stroke = 0.5)+

  facet_wrap(~season, ncol = 2, nrow = 2)+

  scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "darkgreen"),
                    guide = "none") +

  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+

  labs(title = "Seasonal presence by station", x = "", y = "", size = "% days with Ba")

print(Map4)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Map4_", date_stamp, ".png")
fig_folder <- "Figures/"
ggsave(filename = fig_name, plot = Map4, path = fig_folder, dpi = 400)

#-----------------------------------------
# 
# #Fig 5 - Deployment monthly presence (bar)----
# 
# #calculate monthly presence by deployment
# monthly <- all_data%>%
#   mutate(month = month(rec_date),
#          year = as_factor(year(rec_date)))%>%
#   group_by(deployment, year, month)%>%
#   summarize(p_days = sum(presence, na.rm = TRUE),
#             r_days = sum(rec_effort),
#             perc_days = p_days/r_days*100)%>%
#   ungroup()
# 
# monthly_effort <- all_data%>%
#   mutate(month = month(rec_date),
#          year = as_factor(year(rec_date)))%>%
#   group_by(deployment, year, month)%>%
#   select(-presence)%>%
#   ungroup()%>%
#   unique()%>%
#   filter(rec_effort == 0)
#   mutate(non_effort = 1)
# 
# 
# monthly_plot <- ggplot() +
#   
#   geom_col(data = monthly, aes(x = month, y = perc_days)) +
#   
#   facet_wrap(~station, ncol = 1, strip.position = 'left') +
#   
#   geom_tile(data = monthly_effort, 
#             aes(x = rec_date, y = rec_effort),
#             fill = 'lightgrey') +
#   
#   scale_y_continuous(limits = c(0, 100),
#                      expand = c(0.1,0.1),
#                      breaks = c(0, 50, 100)) +
#   
#   scale_x_continuous(breaks = 1:12, 
#                      labels = c('J', 'F', 'M', 'A', 'M', 'J', 'J', 'A', 'S', 'O', 'N', 'D'),
#                      expand = c(0, 0)) +
#   
#   labs(y = 'Days present (%)',
#        x = 'Month',
#        title = '') +
#   
#   theme(strip.text.x = element_text(size = 8, face = 'bold'),
#         panel.grid.minor.y = element_blank())
#              
# print(monthly_plot)
# 
