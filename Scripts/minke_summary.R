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
  summary_table <- read.csv(here('data', 'processed', 'deployment_data.csv'))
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
                    perc_days = p_days/1487*100)%>%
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
                    perc_days = p_days/1487*100)%>%
          ungroup()
        
        #total monthly percentage by geographic region
        monthly_region <- all_data%>%
          mutate(month = month(rec_date),
                 year = as_factor(year(rec_date)))%>%
          group_by(month, group)%>%
          summarize(p_days = sum(presence, na.rm = TRUE),
                    perc_days = p_days/1487*100)%>%
          ungroup()
        