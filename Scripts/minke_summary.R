#summarize minke daily presence

# load packages
library(pacman)

p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf)

minke_presence <- read.csv("Output/minke_presence.csv")

metadata <- read.csv("Output/minke_metadata.csv")

stations <- read.csv(r"(R:\Science\CetaceanOPPNoise\CetaceanOPPNoise_2\PAM_metadata\mooring_stations.csv)")
stations <- stations%>%
  rename(Dep_Code = Station)

trackingsheet <- read_csv("Input/MinkeAnalysis_TrackingSheet.csv")

start <- as.POSIXct(trackingsheet$"start", tz = "UTC", format = "%m/%d/%Y")
end <- as.POSIXct(trackingsheet$"end", tz = "UTC", format = "%m/%d/%Y")

trackingsheet <- trackingsheet%>%
  filter(Minke_Complete == "Y")%>%
  mutate(
    start = as.Date(start, format = "%m/%d/%Y"),
    end   = as.Date(end,   format = "%m/%d/%Y"),
    recording_days = as.integer(end - start + 1)
  )

#percentage of recording days with minke presence
dep_sum <- minke_presence%>%
  group_by(deployment, Dep_Code, Latitude, Longitude, recording_days)%>%
  dplyr::summarise(count=n())%>%
  mutate(percentdays = count/recording_days *100)

 dailypresence <- trackingsheet%>%
  left_join(dep_sum, by = "deployment")%>%
   select(deployment, Dep_Code.x, Year, Minke_Complete, Latitude.x, Longitude.x, 
          start, end, recording_days.x, count, percentdays)%>%
   mutate(across(c(count, percentdays), ~replace_na(., 0)))

 write_csv(dailypresence, "Output/dep_presence.csv")
 
#add total counts by Dep_Code (station not deployment) - sum across years
 daily <- dailypresence%>%
   group_by(Dep_Code.x)%>%
   summarise(
     total_count = sum(count, na.rm = TRUE),
     total_rec_days = sum(recording_days.x, na.rm = TRUE),
     overall_percentdays = total_count / total_rec_days * 100
   )%>%
   rename(Dep_Code = Dep_Code.x)%>%
   left_join(stations, by = "Dep_Code")
 
 write_csv(daily, "Output/station_presence.csv")
 
 stations <- stations%>%
   left_join(x = stations,
             y = daily %>% select(Dep_Code, total_rec_days), 
             by = "Dep_Code")
 
 #land
 land <- read_sf("Shapes/worldcountries/ne_50m_admin_0_countries.shp")%>%
   dplyr::filter(CONTINENT == "North America" )
 
 #bathymetry
 bf <- readRDS("Shapes/bathymetry/bathymetry.RDS")
 
#Map - total percent days----
 
daily_map <- ggplot() +
   
  # add bathymetry
  geom_raster(data=bf, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
   
  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
  
  #presence
   
  new_scale_fill()+
  geom_point(data = daily, aes(x = Lon, y = Lat, size = overall_percentdays, fill = overall_percentdays == 0), 
             colour = "black", shape = 21, stroke = 0.5)+
   
  scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "darkgreen"),
                      guide = "none") +
  
  theme_bw()+
   
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+
   
   labs(title = "", x = "", y = "", size = "% days with Ba")

print(daily_map)
ggsave(here::here("Figures/DailyPresence.png"), daily_map,  dpi = 400 )


#monthly percentage with minke presence
month_sum <- minke_presence%>%
  group_by(deployment, detectionmonth)%>%
  dplyr::summarise(count=n())

month <- month_sum%>%
  group_by(deployment, detectionmonth)%>%
  summarise(monthly_count = sum(count, na.rm = TRUE), .groups = "drop")%>%
  complete(deployment, detectionmonth, fill = list(monthly_count = 0))

monthly <- trackingsheet%>%
  left_join(month, by = "deployment")%>%
  select(deployment, Dep_Code, Year, Latitude, Longitude, 
         start, end, recording_days, detectionmonth, monthly_count)%>%
  mutate(monthlypercent = monthly_count/recording_days *100) #percent of days with Ba by deployment per month

write_csv(monthly, "Output/dep_monthly.csv")

#add seasons
seasonal <- monthly%>%
  mutate(season = case_when(
    detectionmonth == "12" ~ "Winter",
    detectionmonth == "1" ~ "Winter",
    detectionmonth == "2" ~ "Winter",
    detectionmonth == "3" ~ "Spring",
    detectionmonth == "4" ~ "Spring",
    detectionmonth == "5" ~ "Spring",
    detectionmonth == "6" ~ "Summer",
    detectionmonth == "7" ~ "Summer",
    detectionmonth == "8" ~ "Summer",
    detectionmonth == "9" ~ "Fall",
    detectionmonth == "10" ~ "Fall",
    detectionmonth == "11" ~ "Fall"
  ))

write_csv(seasonal, "Output/dep_seasonal.csv")

##add total counts by Dep_Code (station not deployment) - sum by season across years
seasons <- seasonal%>%
  group_by(deployment, Dep_Code, recording_days, season)%>%
  summarise(
    season_count = sum(monthly_count, na.rm = TRUE))%>%
  mutate(season_percent = season_count / recording_days *100)
  
write_csv(seasons, "Output/dep_seasonal.csv")

site_seasonal <- seasons%>%
  group_by(Dep_Code, season)%>%
  summarise(
    site_count = sum(season_count, na.rm = TRUE))%>%
  left_join(stations, by = "Dep_Code")%>%
  mutate(season_percent = site_count / total_rec_days *100)%>%
  filter(!is.na(season))

#Make seasonal map

season.order <- c("Winter", "Spring", "Summer", "Fall")
site_seasonal$season <- factor(site_seasonal$season, levels = season.order)

seasonal_map <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bf, aes(x=x, y=y, fill=z)) +
  scale_fill_distiller(palette="Blues",guide = 'none') +
  
  #land
  geom_sf(data = land, color= "darkgrey", fill="darkgrey") +
  
  #presence
  
  new_scale_fill()+
  geom_point(data = site_seasonal, aes(x = Lon, y = Lat, size = season_percent, fill = season_percent == 0), 
             colour = "black", shape = 21, stroke = 0.5)+
  
  facet_wrap(~season, ncol = 2, nrow = 2)+
  
  scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "darkgreen"),
                    guide = "none") +
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-69, -55), ylim = c(49, 40), expand = FALSE)+
  
  labs(title = "", x = "", y = "", size = "% days with Ba")

print(seasonal_map)
ggsave(here::here("Figures/SeasonalPresence.png"), seasonal_map,  dpi = 400 )

    #SITES WITH NO DETECTIONS MISSING FROM SEASONAL MAP

