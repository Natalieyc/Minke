#----------------------------------------

# Script Name: combine_dailypresence.R

# Purpose: Clean and compile minke whale daily presence results for minke whale occurrence paper 
# (from daily presence csv's to usable 'all data' dataframe)

# Author: N. Colbourne (based on script by J. Stanistreet)

# Date created: 2025-10

#----------------------------------------

# load packages----
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr, readxl)

# read in data----
# path to input data
input_folder_baleen <- here('data', 'dailypresence')

# create list of presence table files and extract deployment names
data_list_baleen = list.files(path = input_folder_baleen, pattern = "*.csv", full.names=T) 
depl_list_baleen = list.files(path = input_folder_baleen, pattern = "*.csv", full.names=F)
names(data_list_baleen)<-str_extract(depl_list_baleen, "^(?:[^_]+_){2}([^_]+)")

# read in all presence tables and make detecdate format match for all presence tables
baleen_data <- data_list_baleen %>% 
  map_df(
    ~ read_csv(.x) %>%
      mutate(detecdate = as.Date(detecdate)),
    .id = "deployment"
  )

# organize data----
minke_daily_presence <- baleen_data  %>%
  
  # format deployment names
  mutate(deployment = str_replace_all(deployment, "_", "-")) %>%
  
  # parse dates, drop callcat and calltype, format presence column
  transmute(deployment, 
            rec_date = as_date(detecdate),
            species = as_factor(species),
            presence) %>% 
  filter(species == 'Ba')%>%
  filter(presence == 'D') %>% 
  group_by(deployment, rec_date, species) %>% 
  summarize(presence = 1) %>% 
  ungroup()


#COMPILE EFFORT DATA----

#path to input data
metadata_folder <- here('data','metadata')

# load missing data and expand missing dates for each deployment
missing_data <- read_csv(here(metadata_folder, 'missing_dates.csv')) %>% 
  group_by(deployment) %>% 
  mutate(start_missing = as_date(as.character(start_missing), format = '%Y%m%d'),
         end_missing = as_date(as.character(end_missing), format = '%Y%m%d')) %>% 
  rowwise() %>% 
  mutate(rec_date = list(seq(start_missing, 
                             end_missing, 
                             by = "1 day"))) %>% 
  unnest(cols = rec_date) %>% 
  ungroup()%>%
  mutate(rec_effort = 0)

# load metadata and compile full table
depl_sum <- read_csv(here(metadata_folder,'deployment_summary_edits.csv'))

#load tracking sheet to remove deployments not being used in analysis
trackingsheet <- read_csv("data/metadata/minkeanalysis_trackingsheet.csv", show_col_types = FALSE)%>%
  select(group, site_no, deployment, minke_complete, analyst, dailypresence.csv, comments)%>%
      # format deployment names in tracking sheet
      mutate(deployment = str_replace_all(deployment, "_", "-"))

#combine tracking sheet data with depl_summary
depl_summary <- depl_sum%>%
  left_join(trackingsheet, by = c("Deployment" = "deployment"))

#filter for only deployments with completed minke analysis
depl_summary <- depl_summary%>%
  filter(minke_complete == "Y")

# compile recording effort
effort <- depl_summary %>% 
  
  # remove deployment with no dataset
  drop_na('In-water_start') %>% 
  # remove deployment with no dataset
  drop_na('In-water_end')%>%
  
  # parse dates
  transmute(group = group,
            site_no = site_no,
            deployment = Deployment,
            depth = Depth_m,
            firstday = as_date(`In-water_start`)+1,
            lastday = as_date(`In-water_end`)-1)%>%
  
  # expand to all recording dates
  group_by(deployment) %>% 
  rowwise() %>% 
  mutate(rec_date = list(seq(firstday, lastday, by = '1 day'))) %>% 
  unnest(cols = rec_date) %>% 
  ungroup %>%
  
  # add column to indicate missing data (recording effort = 0)
  left_join(missing_data, by = c('deployment', 'rec_date')) %>% 
  mutate(rec_effort = coalesce(rec_effort, 1)) %>% 
  
  # drop unneeded columns
  select(group, site_no, deployment, depth, rec_date, rec_effort)

# DEPLOYMENT INFO----
#combine recording schedule data with deployment summary info
rec_schedule <- read.csv(here('data', 'metadata', 'recording_schedules.csv'))

depl_summary <- depl_summary%>%
  separate(
    col = `Recording schedule`,
    into = c("recording_schedule", "duty_cycle"),
    sep = ":"
  )
depl_summary <- depl_summary%>%
  mutate(across(where(is.character), str_trim))%>%
  left_join(rec_schedule, by = c('recording_schedule' = 'recording_schedule'))

write.csv(depl_summary, here('data', 'processed', 'deployment_data_full.csv'))

#COMBINE EFFORT AND PRESENCE RESULTS (FINAL ALL DATA)----

# combine effort and presence data to create full dataset
all_data <- effort%>%
  full_join(minke_daily_presence, by = c('deployment', 'rec_date'))%>%
  mutate(presence = case_when(rec_effort == 0 ~ 0,
                              rec_effort == 1 & is.na(presence) ~ 0,
                              TRUE ~ presence))%>%
  
  #add station column and re-organize
  transmute(station = factor(str_extract(deployment, '[^-]+')),
            group,
            site_no,
            deployment = as.factor(deployment),
            depth,
            rec_date,
            rec_effort,
            presence)

saveRDS(all_data, here('data', 'processed', 'minke_all_data.RDS'))

# Table 1 for Manuscript----
# #add station column and re-organize
# effort <- effort%>%
#   transmute(station = factor(str_extract(deployment, '[^-]+')),
#             group,
#             site_no,
#             deployment = as.factor(deployment),
#             depth,
#             rec_date,
#             rec_effort)
# 
# effort <- effort%>%
#   mutate(month = month(rec_date),
#          year = as_factor(year(rec_date)))%>%
#   group_by(deployment)%>%
#   summarize(dep_rec_days = sum(rec_effort))%>%
#   ungroup()
#
# Table1 <- depl_summary%>%
#   transmute(station = factor(str_extract(Deployment, '[^-]+')),
#             group,
#             site_no,
#             Deployment = as.factor(Deployment),
#             Latitude, 
#             Longitude, 
#             Depth_m, 
#             `Equipment make_model_serial`, 
#             `Hydrophone make_model_serial`,
#             recording_schedule, 
#             duty_cycle, 
#             `In-water_start`, 
#             `In-water_end`, 
#             `Dataset notes`,
#             period_minutes, 
#             recording_stage_details)
# 
# Table1 <- Table1%>%
#   left_join(effort, by = c('Deployment' = 'deployment'))
#
# write.csv(Table1, here('data', 'processed', 'deployment_data.csv'))
