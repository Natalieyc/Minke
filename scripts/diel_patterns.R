# --------------------------------------

# Script name: diel_patterns.R

# Purpose: create figures of diel patterns for minke pulse trains from October 2021 at MBK

# Author: N. Colbourne

# Date created: 02-2026

# --------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, ggplot2, sf, ggrepel, viridis, suncalc)

# ----------------------------------------
mbk <- read.csv(here('data', 'dielpattern', 'MBK_2021_09_OCT_Ba_log.csv'))

# format start.time column in UTC
mbk$Start.time <- as.POSIXct(mbk$"Start.time", tz = "UTC", format = "%m/%d/%Y %H:%M:%S")

#format for ADT and rename/add column for UTC
mbk <- mbk%>%
  mutate(dt_adt = format(Start.time, tz = 'America/Halifax'))%>%
  rename(dt_utc = Start.time)%>%
  select(Species.Code, Call, dt_utc, dt_adt)

#add columns for month, day, and hour in adt, filter for october only and minke pulse trains
# only October because this is only month will full analysis
mbk.oct <- mbk%>%
  mutate(month = month(dt_adt), day = day(dt_adt), hour = hour(dt_adt))%>%
  filter(month == 10)%>%
  filter(Species.Code == 'Ba')%>%
  filter(Call != 'Unspecified')

#calculate number of calls by hour
hourly <- mbk.oct%>%
  group_by(hour)%>%
  summarise(call_count = n())

# -------------------------------------

#Get sunrise and sunset start and end times for Missaine Bank in October 
sunrise_sunset <-
  getSunlightTimes(
    date = seq.Date(as.Date("2021-10-01"), as.Date("2021-10-31"), by = 1),
    keep = c("sunrise", "sunriseEnd", "sunsetStart", "sunset"),
    lat = 45.143200,
    lon = -59.715100,
    tz = "America/Halifax"
  )

#Get the min and max sunrise/sunset times in ADT
min_sunrise <- as.numeric(difftime(min(sunrise_sunset$sunrise), as.POSIXct("2021-10-01", tz = "America/Halifax"), units = "hours")) 
max_sunriseEnd <- as.numeric(difftime(max(sunrise_sunset$sunriseEnd), as.POSIXct("2021-10-31", tz = "America/Halifax"), units = "hours")) 
min_sunsetStart <- as.numeric(difftime(min(sunrise_sunset$sunsetStart), as.POSIXct("2021-10-01", tz = "America/Halifax"), units = "hours")) 
max_sunset <- as.numeric(difftime(max(sunrise_sunset$sunset), as.POSIXct("2021-10-31", tz = "America/Halifax"), units = "hours"))

#pull sunrise and sunset hours for each calendar day
sunrise_sunset <- sunrise_sunset%>%
  mutate(sunrise_hour = 
           hour(sunrise) +
           minute(sunrise)/60 +
           second(sunrise)/3600)

sunrise_sunset <- sunrise_sunset%>%
  mutate(sunset_hour = 
           hour(sunset) +
           minute(sunset)/60 +
           second(sunset)/3600)

#pull day out of date column
sunrise_sunset <- sunrise_sunset%>%
  mutate(day = day(date))

#Create a data frame for plotting the duration of nighttime, sunrise, daylight, and sunset
duration_sunrise_sunset <- data.frame(
  time = c("Nighttime", "Sunrise", "Daylight", "Sunset", "Nighttime"),
  min_value = c(0, min_sunrise, max_sunriseEnd, max_sunset, min_sunsetStart),
  max_value = c(min_sunrise, max_sunriseEnd, max_sunset, min_sunsetStart, 24)
)

duration_sunrise_sunset[1, "min_value"] <- -0.5
duration_sunrise_sunset[5, "max_value"] <- 23.5


# -------------------------------------

# Hourly Bar Plot ----

# create bar plot for number of pulse trains by hour of day
hourly.plot <- ggplot() +
  
  geom_bar(data = hourly, aes(x = hour, y = call_count), stat = "identity", fill = "#81BD61") +

  geom_segment(data = duration_sunrise_sunset, aes(x = min_value, xend = max_value, y = 0, yend = 0, colour = time), linewidth = 2) +

  scale_color_manual(values = c("Nighttime" = "#264653", "Sunrise" = "#F77F00", "Daylight" = "#FCBF49", "Sunset" = "#D62828", "Nighttime" = "#264653"))+
  
  scale_x_continuous(limits = c(-1, 24),
                     expand = c(0,0),
                     breaks = c(0:23)) +
  scale_y_continuous(expand = c(0,0.8)) +
  
   labs(title = "# pulse trains per hour of day",
       subtitle = "Misaine Bank - October 2021",
       x = "Hour (ADT)",
       y = "Number of pulse trains",
       colour = "Time of Day") +
  
  theme_minimal() +
  
  theme(panel.grid = element_blank(),
        axis.line.x = element_line(linewidth = 0.5, linetype = "solid", colour = "black"), 
        axis.line.y = element_line(linewidth = 0.5, linetype = "solid", colour = "black"),
        axis.ticks = element_line(linewidth = 0.5),  # Add tick marks
        axis.ticks.length = unit(0.2, "cm"))
  
  print(hourly.plot)
  
  date_stamp <- format(Sys.Date(), "%Y-%m-%d")
  fig_name <- paste0("BarPlot_hourly", date_stamp, ".png")
  fig_folder <- "figures/"
  ggsave(filename = fig_name, plot = hourly.plot, path = fig_folder, dpi = 400)
  
# -------------------------------------

  # Heat Map ----

  # Generate a complete set of combinations for day and hour
  all_day_hour_combinations <- expand.grid(day = 1:31,
                                           hour = 0:23)
  
  # merge with october data to fill missing days/hours with zeros
  hm <- mbk.oct%>%
    group_by(day, hour)%>%
    summarise(call_count = n()) %>%
    right_join(all_day_hour_combinations, by = c('day', 'hour'))%>%
    mutate(call_count = ifelse(is.na(call_count), 0, call_count))
  
  #night shading dataframe
  night1 <- sunrise_sunset%>%
    mutate(xmin = 0,
           xmax = sunrise_hour,
           ymin = day - 0.5,
           ymax = day + 0.5)
  night2 <- sunrise_sunset%>%
    mutate(xmin = sunset_hour,
           xmax = 24,
           ymin = day - 0.5,
           ymax = day + 0.5)
  night_df <- bind_rows(night1, night2)
  
  # make heat map
  
  hm_fig <- ggplot() +
    
    
    geom_tile(data = hm, aes(x=hour, fill=call_count, y=day))+
    #nighttime shading
    # geom_rect(data = night_df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    #           fill = "grey40", alpha = 0.25) +
    
    # #sunrise line
    # geom_line(data = sunrise_sunset, aes(x = sunrise_hour, y = day),
    #           inherit.aes = FALSE, color = "orange", linewidth = 0.8)+
    # 
    # #sunset line
    # geom_line(data = sunrise_sunset, aes(x = sunset_hour, y = day),
    #           inherit.aes = FALSE, color = "orange", linewidth = 0.8) +

    coord_fixed()+
    scale_fill_gradient(low= "#EDF6F9", high = "darkblue")+
    scale_y_reverse(expand = c(0,0), breaks = c(1, 5, 10, 15, 20, 25, 30), labels = c('Oct. 1', 'Oct. 5', 'Oct. 10', 'Oct. 15', 'Oct. 20', 'Oct. 25', 'Oct. 30')) +
    scale_x_continuous(expand = c(0,0), breaks = c(1, 3, 5, 7, 9, 11, 13, 15, 17, 19, 21, 23), labels = c('01:00', '03:00', '05:00', '07:00', '09:00', '11:00', '13:00', '15:00', '17:00', '19:00', '21:00', '23:00'))+
    labs(title = "Minke Whale Pulse Trains Per Hour of Day",
         subtitle = "Misaine Bank - October 2021",
         x = "Time (ADT)",
         y = "") +
    guides(fill = guide_colorbar(title = "# of\nPulse\nTrains", ticks = FALSE, barwidth = 0.5, barheight = 10))+
    theme_minimal() +
    theme(panel.grid = element_blank(),
          # panel.background = element_rect(fill='transparent'),
          # plot.background = element_rect(fill='transparent', color=NA),
          panel.border = element_rect(colour = "black", fill = NA),
          axis.ticks = element_line(linewidth = 0.5),  # Add tick marks
          axis.ticks.length = unit(0.2, "cm"))
  
  print(hm_fig)
  
  date_stamp <- format(Sys.Date(), "%Y-%m-%d")
  fig_name <- paste0("HM_day_hourly", date_stamp, ".png")
  fig_folder <- "figures/"
  ggsave(filename = fig_name, plot = hm_fig, path = fig_folder, dpi = 400)
  
  # -------------------------------
  
  # Pulse Train Types----
  
  #total number of each pulse train type
  types <- mbk.oct%>%
    group_by(Call)%>%
    summarise(count = n())
  
  #number of each pulse train type by hour
  types_hour <- mbk.oct%>%
    group_by(hour, Call)%>%
    summarise(count = n())
  
  #number of each pulse train type by date in October
  types_day <- mbk.oct%>%
    group_by(day, Call)%>%
    summarise(count = n())

  
  
  #plot call types by hour
  types <- ggplot() +
    geom_col(data = types_hour, aes(x = factor(hour), y = count, fill = Call), position = "dodge") +
    labs(title = "Total # of each pulse train type - Misaine Bank October 2021",
      x = "Hour (ADT)",
         y = "Total Calls",
         fill = "") +
    theme_minimal() +
    theme(legend.position = "none")
  
  print(types)
  
  date_stamp <- format(Sys.Date(), "%Y-%m-%d")
  fig_name <- paste0("PT_typeshourly", date_stamp, ".png")
  fig_folder <- "figures/"
  ggsave(filename = fig_name, plot = types, path = fig_folder, dpi = 400)
  