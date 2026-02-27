#----------------------------------------

# Script Name: effort_dailypresence.R

# Purpose: Populate periods of no effort between 2015 and 2025 for all stations

# Author: N. Colbourne 

# Date created: 2026-02

#----------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf, ggrepel, viridis)

#----------------------------------------
#load data
all_data <- readRDS(here('data', 'processed', 'minke_results.RDS'))

#create dataframe with all dates of study timeframe
dates <- tibble(
  rec_date = seq(as.Date("2015-01-01"), as.Date("2025-12-31"), by = "day")
)

#list of stations
stations <- all_data %>%
  distinct(station)

#creates one line for every date for every station
station_dates <- stations%>%
  crossing(dates)

#combine all_data (already has one line per recording date per deployment)
daily_effort <- station_dates%>%
  left_join(all_data, by = c("station", "rec_date")) %>%
  mutate(rec_effort = ifelse(is.na(rec_effort), 0, 1))

daily_effort <- daily_effort %>%
  mutate(
    rec_date = as.Date(rec_date),
    rec_effort = as.factor(rec_effort),
    presence = as.factor(presence)
  )
#create groups for filtering (when needed)
CB <- c('CSE', 'CS3', 'CS2', 'CS1', 'CSW', 'CBN', 'INGO', 'SBD', 'SAB', 'SBS', 'SABW', 'SCAT', 'MLC')
ShelfE <- c('ChedB', 'MBK', 'MDB1', 'ESI')
SlopeE <- c('ELC', 'STF', 'SFD', 'SCD', 'GLNE', 'GLSW', 'MGL', 'MGE', 'GLD', 'GDSE', 'LOC', 'DAC')
ShelfW <- c('SBVC1', 'SBVC2', 'SBVC3', 'EMBD', 'EMBS', 'ROBP', 'ROBV', 'ROB', 'JOBW', 'GMB')
SlopeW <- c('WSS', 'EFC', 'FCH', 'FCM', 'GBK', 'FCD', 'CCU', 'COC')

#filter for groups
group_effort <- daily_effort #%>%
  #filter(station %in% SlopeW)

#--------------------------------------------

daily_presence <- ggplot() +
  
  geom_tile(data = group_effort, aes(x = rec_date, y = 1, fill = rec_effort)) +
  
  geom_tile(data = group_effort %>% filter(presence == '1'), 
            aes(x = rec_date, y = 1), height = 0.75, width = 1, fill = "#62924d") +
  
  facet_wrap(~station, ncol = 1, strip.position = "left")+
  
  scale_fill_manual(
    values = c("0" = "grey85", "1" = "white"),
    guide = "none"
  )+
  
  scale_x_date(
    date_breaks = "1 year", 
    date_labels = "%Y",
    expand = c(0, 0)) +
  
  labs(x = "", y = NULL) +
  
  theme_bw() +
  
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_blank(),
    strip.text = element_text(face = "bold")
  )
              
print(daily_presence)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("DailyPresence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = daily_presence, path = fig_folder, dpi = 400)

#----------------------------------------------
