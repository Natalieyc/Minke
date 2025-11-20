#Summarize minke daily presence
#N. Colbourne Oct. 2025

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr, sf)

#load data
minke_presence <- readRDS("Output/minke_presence.rds")
minke_metadata <- readRDS("Output/minke_metadata.rds")
stations

#Calculate deployment presence----
#take all analyzed deployments and total number of days with minke presence
daily_presence <- minke_presence%>%
  group_by(deployment)%>%
  dplyr::summarise(presence_days=n())

#join daily presence data with metadata
daily_presence <- minke_metadata%>%
  left_join(daily_presence, by = c("Deployment" = "deployment"))

#fill in zeros for deployments with 0 days of minke presence
daily_presence <- daily_presence%>%
  mutate(presence_days = replace_na(presence_days, 0))

#Calculate percentage (%) of recording days with minke presence
daily_presence <- daily_presence%>%
  mutate(percent_days = presence_days/total_rec_days *100)

write_rds(daily_presence, "Output/daily_presence.rds")


#Calculate station presence----
#sum number of days with presence for each station across all years
#and calculate percentage using total recording days from a station across all years
station_presence <- daily_presence%>%
  group_by(Dep_Code)%>%
  summarise(
    total_rec_days = sum(total_rec_days),
    total_pres_days = sum(presence_days)
  )%>%
  mutate(total_percent_days = total_pres_days/total_rec_days *100)

#read in station metadata
stations <- read.csv("Input/metadata/mooring_stations.csv")

#combine station metadata with station presence to get general station coordinates
station_presence <- station_presence%>%
  left_join(stations, by = c("Dep_Code" = "Station"))

write_rds(station_presence, "Output/station_presence.rds")


#Calculate Monthly/Seasonal Presence----
#sum number of days with presence by month
monthly <- minke_presence%>%
  group_by(deployment, detectionmonth)%>%
  dplyr::summarise(count=n())

#add missing months (months with no minke detections) per deployment and fill with 0
trackingsheet <- read_csv("Input/metadata/minkeanalysis_trackingsheet.csv", show_col_types = FALSE)
all_deployments <- unique(trackingsheet$deployment)
all_months <- 1:12

monthly <- monthly%>%
  group_by(deployment, detectionmonth)%>%
  summarise(monthly_count = sum(count), .groups = "drop")%>%
  complete(deployment = all_deployments, 
           detectionmonth = all_months, 
           fill = list(monthly_count = 0))

#join monthly presence data with metadata and calculate percent days
monthly_presence <- minke_metadata%>%
  left_join(monthly, by = c("Deployment" = "deployment"))%>%
  mutate(monthly_percent = monthly_count/total_rec_days *100) #percent of days with Ba by deployment per month

write_rds(monthly_presence, "Output/monthly_presence.rds")

#add seasons
seasonal <- monthly_presence%>%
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

##add total counts by Dep_Code (station not deployment) - sum by season across years
seasonal <- seasonal%>%
  group_by(Dep_Code, season)%>%
  summarise(seasonal_presence = sum(monthly_count))

#pull the total number of recording days for a station over all years from station_presence
seasonal_presence <- seasonal%>%
  left_join(
    station_presence%>%
      select(Dep_Code, total_rec_days),
    by = "Dep_Code")%>%
  mutate(seasonal_percent = seasonal_presence / total_rec_days *100) #calculate percent of days with Ba per season per station

#combine station metadata
seasonal_presence <- seasonal_presence%>%
  left_join(stations, by = c("Dep_Code" = "Station"))

write_rds(seasonal_presence, "Output/seasonal_presence.rds")
