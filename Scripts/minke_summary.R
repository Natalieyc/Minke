#----------------------------------------

# Script Name: minke_summary.R

# Purpose: Summary stats for minke occurrence paper

# Author: N. Colbourne (based on script by J. Stanistreet)

# Date created: 2025-10

#----------------------------------------
# load packages
  library(pacman)
  p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr, sf)

# read in data
  all_data <- readRDS(here('data', 'processed', 'minke_all_data.RDS'))
  summary_table <- read.csv(here('data', 'processed', 'depl_summary.csv'))
#METHODS---------------------------------

  #number of deployments
        depl_sum <- n_distinct(all_data$deployment)

  #number of stations
        station_sum <- n_distinct(all_data$station)

  #number of recording days
        recording_days <- sum(all_data$rec_effort)
        
  #number of presence days
        presence_days <- sum(all_data$presence)
        
  #total # recording days per deployment
        rec_day_dep <- all_data%>%
        group_by(deployment, site_no)%>%
        summarize(stn_rec_days = sum(rec_effort))%>%
        ungroup()      
  
  #total # recording days per station
        rec_days_stn <- all_data%>%
          group_by(station, site_no)%>%
          summarize(stn_rec_days = sum(rec_effort))%>%
          ungroup()
  
  #years with presence
        years <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(year)%>%
          summarize(year_pres = sum(presence))%>%
          ungroup()
        
  #percent days per year with presence
        year_perc <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(year)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                  r_days = sum(rec_effort),
                  perc_days = p_days/r_days*100)%>%
          ungroup()
        
  #percent days per year with presence at each site
        year_stn <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(year, station)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
    
  # number of years within each region
        year_reg <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(year, group)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
        
  #months with presence
        months <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(month)%>%
          summarize(month_pres = sum(presence))%>%
          ungroup()
        
  #deployment presence
        depl_presence <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(deployment)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
  
  #number of deployments with presence
        depl_pres <- depl_presence%>%
          filter(p_days != 0)
        
  #recording effort by year
        year_effort <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(year)%>%
          summarize(year_effort = sum(rec_effort))%>%
          ungroup()
        
  #percent days per region
        presence_reg <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(group)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
        
  #percent days per site
        presence_site <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(site_no, group)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
        
  # #percent of all presence days per region
  #       perc_of_reg <- all_data%>%
  #         mutate(month = month(rec_date),
  #                year = as_factor(year(rec_date)))%>%
  #         group_by(group)%>%
  #         summarize(p_days = sum(presence, na.rm = TRUE),
  #                   perc_days = p_days/1487*100)%>%
  #         ungroup()
        
  #seasonal percent days per region
        pres_reg_szn <- all_data%>%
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
          group_by(group, season)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
      
  #seasonal percent days per station
        pres_stn_szn <- all_data%>%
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
          group_by(site_no, group, season)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
    
        #monthly percent days by station
        pres_stn_month <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(site_no, group, month)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
        
  #total seasonal percentage
        season_sum <- all_data%>%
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
          group_by(season)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    perc_days = p_days/presence_days*100)%>%
          ungroup()
          
  #seasonal percent presence
        sum_seasonal <- all_data%>%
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
          group_by(season)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    r_days = sum(rec_effort),
                    perc_days = p_days/r_days*100)%>%
          ungroup()
        
        #total monthly percentage
        monthly_sum <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(month)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    perc_days = p_days/presence_days*100)%>%
          ungroup()
        
        #total monthly percentage by geographic region
        monthly_region <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(month, group)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    perc_days = p_days/presence_days*100)%>%
          ungroup()

        
        #TEST
        # compare and plot sightings that happened on days when there was no acoustic presence in the whole study area
      #   library(dplyr)
      #   library(tidyr)
      #   
      #   # Dataframe 1: summarize presence by date
      #   acoustics <- all_data %>%
      #     group_by(rec_date) %>%
      #     summarize(
      #       acoustic_presence = as.integer(any(presence == 1, na.rm = TRUE)),
      #       .groups = "drop"
      #     )%>%
      #     rename(date = rec_date)
      #   
      #   # Dataframe 2: each date represents presence
      #   sightings2 <- sightings %>%
      #     distinct(WS_DATE) %>%
      #     mutate(sighting_presence = 1)%>%
      #     rename(date = WS_DATE)
      #   
      #   comparison <- full_join(
      #     acoustics,
      #     sightings2,
      #     by = "date"
      #   ) %>%
      #     mutate(
      #       acoustic_presence = replace_na(acoustic_presence, 0L),
      #       sighting_presence = replace_na(sighting_presence, 0L),
      #       comparison = case_when(
      #         acoustic_presence == 1 & sighting_presence == 1 ~ "Both",
      #         acoustic_presence == 1 & sighting_presence == 0 ~ "Acoustic only",
      #         acoustic_presence == 0 & sighting_presence == 1 ~ "Sighting only",
      #         TRUE ~ "Neither"
      #       )
      #     ) %>%
      #     arrange(date)
      #   
      #   #total # recording days per deployment
      #   compare_totals <- comparison%>%
      #     group_by(comparison)%>%
      #     dplyr::summarise(count=n())
      #   
      # sightings <- sightings%>%
      #   rename(date = WS_DATE)
      #   
      # sightings_filtered <- sightings%>%
      #   left_join(comparison, by = "date")%>%
      #   filter(comparison == "Sighting only")
      # 
      # year_pal <- c('2015' = 'red',
      #                '2016' = '#F96E46',
      #                '2017' = '#F8D93B',
      #                '2018' = '#6C9E42',
      #                '2019' = 'blue',
      #                '2020' = '#00D1E0',
      #               '2021' = '#BFA0CF',
      #               '2022' = 'pink',
      #               '2023' = 'white',
      #               '2024' = 'grey',
      #               '2025' = 'black')
      # sightings_filtered$year <- as.factor(sightings_filtered$year)
      # 
      # sightings_only_plot <- ggplot() +
      #   
      #   # add bathymetry
      #   geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
      #   scale_fill_gradientn(
      #     colours = c("white", "#ECF7FD", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
      #     values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
      #     na.value = "transparent",
      #     guide = "none"
      #   ) +
      #   
      #   #land
      #   geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
      #   
      #   #sightings
      #   new_scale_fill()+
      #   
      #   geom_point(data = sightings_filtered, aes(x = LONGITUDE, y = LATITUDE, fill = year),
      #              shape = 23, colour = "black", size = 1.8, alpha = 0.8)+
      #   
      #   #by season
      #   facet_wrap(~season, ncol = 2) +
      #   
      #   theme_bw()+
      #   
      #   scale_y_continuous(breaks = seq(40,50, by = 2)) +
      #   
      #   scale_x_continuous(breaks = seq(-68, -55, by = 4))+
      #   
      #   scale_fill_manual(values = year_pal)+
      #   
      #   coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
      #   
      #   labs(title = "", x = "", y = "")+
      #   
      #   theme(axis.text.y = element_text(angle = 90),
      #         axis.text = element_text(size = 8.5),
      #         strip.background = element_blank(),
      #         strip.text = element_blank(),
      #         panel.spacing = unit(1, "lines") 
      #   ) +
      #   
      #   geom_text(data = seasons,
      #             aes(x = -Inf, y = Inf, label = label),
      #             hjust = -0.1, vjust = 1.5, colour = "black", size = 4.5)
      # 
      # print(sightings_only_plot)
      # 