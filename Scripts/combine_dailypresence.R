#----------------------------------------

# Script Name: combine_dailypresence.R

# Purpose: Clean and compile minke whale daily presence results for minke whale occurrence paper

# Author: N. Colbourne (based on script by J. Stanistreet)

# Date created: 2025-10

#----------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr, readxl)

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

# organize data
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


#COMPILE EFFORT DATA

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
  ungroup() %>% 
  mutate(rec_effort = 0)

# load metadata and compile full table
depl_summary <- read_csv(here(metadata_folder,'deployment_summary.csv'))

#load tracking sheet to remove deployments not being used in analysis
trackingsheet <- read_csv("data/metadata/minkeanalysis_trackingsheet.csv", show_col_types = FALSE)%>%
  select(deployment, minke_complete, analyst, dailypresence.csv, comments)%>%
      # format deployment names in tracking sheet
      mutate(deployment = str_replace_all(deployment, "_", "-"))

#combine tracking sheet data with depl_summary
depl_summary <- depl_summary%>%
  left_join(trackingsheet, by = c("Deployment" = "deployment"))

#filter for only deployments with completed minke analysis
depl_summary <- depl_summary%>%
  filter(minke_complete == "Y")

# create full species table
all_species <- tibble(species = as_factor(c(levels(minke_daily_presence$species))))%>%
  filter(species == 'Ba')

# compile recording effort
effort <- depl_summary %>% 
  
  # remove deployment with no dataset
  drop_na('In-water_start') %>% 
  # remove deployment with no dataset
  drop_na('In-water_end') %>% 
  
  # parse dates
  transmute(deployment = Deployment,
            depth = Depth_m,
            firstday = as_date(`In-water_start`)+1,
            lastday = as_date(`In-water_end`)-1)%>%
  
  # add species & groups
  merge(all_species, all = T) %>%
  
  # expand to all recording dates
  group_by(deployment, species) %>% 
  rowwise() %>% 
  mutate(rec_date = list(seq(firstday, lastday, by = '1 day'))) %>% 
  unnest(cols = rec_date) %>% 
  ungroup %>%
  
  # add column to indicate missing data (recording effort = 0)
  left_join(missing_data, by = c('deployment', 'rec_date')) %>% 
  mutate(rec_effort = coalesce(rec_effort, 1)) %>% 
  
  # drop unneeded columns
  select(deployment, depth, species, rec_date, rec_effort)


#COMBINE EFFORT AND PRESENCE RESULTS

# combine effort and presence data to create full dataset
all_data <- effort%>%
  full_join(minke_daily_presence, by = c('deployment', 'species', 'rec_date'))%>%
  mutate(presence = case_when(rec_effort == 0 ~ NA,
                              rec_effort == 1 & is.na(presence) ~ 0,
                              .default = presence))%>%
  
  #add station column and re-organize
  transmute(station = factor(str_extract(deployment, '[^-]+')),
            deployment = as.factor(deployment),
            depth,
            species,
            rec_date,
            rec_effort,
            presence)
  
  saveRDS(all_data, here('data', 'processed', 'minke_results.RDS'))
write.csv(depl_summary, here('data', 'processed', 'deployment_data.csv'))
