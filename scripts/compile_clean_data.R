#----------------------------------------

# Script Name: compile_clean_data.R

# Purpose: Clean and compile minke whale daily presence results for minke whale occurrence paper 
# (from daily presence csv's to usable 'all data' data frame) and clean WSDB sightings data

# Author: N. Colbourne (based on script by J. Stanistreet)

# Date created: 2025-10

#----------------------------------------------------------------------------

# Load packages----
library(pacman)
p_load(tidyverse, here, readxl)

# Read in data----
# path to input data
input_folder_baleen <- here('data', 'dailypresence')

# Create list of presence table files and extract deployment names
data_list_baleen = list.files(path = input_folder_baleen, pattern = "*.csv", full.names=T) 
depl_list_baleen = list.files(path = input_folder_baleen, pattern = "*.csv", full.names=F)
names(data_list_baleen)<-str_extract(depl_list_baleen, "^(?:[^_]+_){2}([^_]+)")

# Read in all presence tables and make detecdate format match for all presence tables
baleen_data <- data_list_baleen %>% 
  map_dfr(~ read_csv(.) %>%
      mutate(detecdate = as.Date(detecdate)),
    .id = "deployment"
  )

#----------------------------------------------------------------------------

# Organize data----
minke_daily_presence <- baleen_data  %>%
  
  # format deployment names
  mutate(deployment = str_replace_all(deployment, "_", "-")) %>%
  
  # parse dates, drop callcat and calltype, format presence column, keep definite annotations only
  transmute(deployment, 
            rec_date = as_date(detecdate),
            species = as_factor(species),
            presence) %>% 
  filter(species == 'Ba')%>% 
  filter(presence == 'D') %>% 
  group_by(deployment, rec_date, species) %>% 
  summarize(presence = 1) %>% 
  ungroup()

#----------------------------------------------------------------------------

# Read in metadata----

# path to metadata folder
metadata_folder <- here('data','metadata')

missing_data <- read_csv(here(metadata_folder, 'missing_dates.csv')) 
deployments_all <- read_csv(here(metadata_folder,'deployment_summary_edits.csv'))
trackingsheet <- read_csv('data/metadata/minkeanalysis_trackingsheet.csv', show_col_types = FALSE)
rec_schedule <- read.csv(here('data', 'metadata', 'recording_schedules.csv'))

#----------------------------------------------------------------------------

# Clean up metadata----
# Combine all deployment summary info for deployments included in manuscript

# remove deployments not being used in analysis from tracking sheet (if applicable)
trackingsheet <- trackingsheet%>%
  select(group, site_no, deployment, minke_complete, analyst, dailypresence.csv, comments)%>%
  mutate(deployment = str_replace_all(deployment, "_", "-")) # format deployment names in tracking sheet

# combine tracking sheet data with depl_sum
depl_summary <- deployments_all%>%
  left_join(trackingsheet, by = c("Deployment" = "deployment"))%>%
  
  # filter for deployments with completed minke analysis
  filter(minke_complete == "Y")%>%
  
  # pull duty cycle from recording schedule column
  separate(
    col = `Recording schedule`,
    into = c("recording_schedule", "duty_cycle"),
    sep = ":"
  )

# combine recording schedule data with deployment summary info
depl_summary <- depl_summary%>%
  mutate(across(where(is.character), str_trim))%>%
  left_join(rec_schedule, by = c('recording_schedule' = 'recording_schedule'))%>%
  select(Year, Month, Deployment, Latitude, Longitude, Depth_m, `Equipment make_model_serial`, 'Hydrophone make_model_serial', recording_schedule, duty_cycle, `In-water_start`, `In-water_end`, `Dataset notes`, group, site_no, period_seconds, period_minutes, recording_stage_details )

write.csv(depl_summary, here('data', 'processed', 'depl_summary.csv'))

#----------------------------------------------------------------------------

# Summarize effort data----

# expand missing dates for each deployment
missing_data <- missing_data%>% 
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

# compile recording effort
effort <- depl_summary %>% 
  
  # format variables and adjust in water start and end dates to remove partial days from analysis
  transmute(group = group,
            site_no = site_no,
            deployment = Deployment,
            depth = Depth_m,
            firstday = as_date(`In-water_start`)+1,
            lastday = as_date(`In-water_end`)-1)%>%
  
  # expand to all recording dates for each deployment
  group_by(deployment) %>% 
  rowwise() %>% 
  mutate(rec_date = list(seq(firstday, lastday, by = '1 day'))) %>% 
  unnest(cols = rec_date) %>% 
  ungroup %>%
  
  # combine missing data 
  left_join(missing_data, by = c('deployment', 'rec_date')) %>% 
  # add column to indicate missing data (recording effort = 0)
  mutate(rec_effort = coalesce(rec_effort, 1)) %>% 
  
  # drop unneeded columns
  select(group, site_no, deployment, depth, rec_date, rec_effort)

#----------------------------------------------------------------------------

# Combine effort and presence data----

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

#----------------------------------------------------------------------------

#Table 1 for Manuscript----
# Summarize station info and sum recording days per station

station_summary <- read.csv(here('data', 'metadata', 'station_summary.csv'))

stn_summary <- all_data%>%
  group_by(station, group, site_no)%>%
  summarise(rec_effort = sum(rec_effort))%>%
  ungroup()%>%
  left_join(station_summary, by = c('station' = 'Code'))

write.csv(stn_summary, here('data', 'processed', 'stn_summary.csv'))

#----------------------------------------------------------------------------

# Table S1 for Manuscript Supplementary Materials----

# sum number of recording days per deployment
effort_sum <- effort%>%
  transmute(station = factor(str_extract(deployment, '[^-]+')),
            group,
            site_no,
            deployment = as.factor(deployment),
            depth,
            rec_date,
            rec_effort)%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  group_by(deployment)%>%
  summarize(dep_rec_days = sum(rec_effort))%>%
  ungroup()

TableS1 <- depl_summary%>%
  transmute(station = factor(str_extract(Deployment, '[^-]+')),
            group,
            site_no,
            Deployment = as.factor(Deployment),
            Latitude,
            Longitude,
            Depth_m,
            `Equipment make_model_serial`,
            `Hydrophone make_model_serial`,
            recording_schedule,
            duty_cycle,
            `In-water_start`,
            `In-water_end`,
            `Dataset notes`,
            period_minutes,
            recording_stage_details)%>%
  left_join(effort_sum, by = c('Deployment' = 'deployment'))

write.csv(TableS1, here('data', 'processed', 'TableS1_Deployment_Summary.csv'))

#----------------------------------------------------------------------------

# Clean WSDB sightings data----

# load sightings data
wsdb_og <- read_csv(here('data','sightings', 'WSDB_Ba_Sightings.csv'))

# format coordinates
wsdb_og$LATITUDE <- as.numeric(wsdb_og$LATITUDE)
wsdb_og$LONGITUDE <- as.numeric(wsdb_og$LONGITUDE)

# format date
wsdb_og$WS_DATE <- as.POSIXct(wsdb_og$"WS_DATE", tz = "UTC", format = "%m/%d/%Y")

# create columns for year, month, and day for seasonality
wsdb <- wsdb_og%>%
  mutate(year=year(WS_DATE), month = month(WS_DATE), day = yday(WS_DATE))

# filter for sightings between 2015 and 2025, get rid of dead/stranding records
sightings <- wsdb%>%
  filter(year >= 2015 & year <= 2025)%>%
  filter(ANIMAL_CONDITION != 'DEAD' | is.na(ANIMAL_CONDITION))%>%
  filter(WS_ID != '429751'| is.na(WS_ID))%>%
  filter(LATITUDE > 41 & LATITUDE < 48 & LONGITUDE > -68 & LONGITUDE < -55)

#make new data type column to account for both trip type and data type columns
sightings <- sightings%>%
  mutate(DESC = case_when(
    TRIPTYPE == "Research (non-marine mammal target species)" & DATATYPE %in% c("MMO without effort", "Opportunistic", "") ~ "Non-effort, non-MM research",
    TRIPTYPE == "Research (non-marine mammal target species)" & DATATYPE == "MMO with effort" ~ "Effort-based, non-MM research",
    TRIPTYPE == "Survey (non-marine mammal target species)" ~ "Non-effort, non-MM research",
    TRIPTYPE == "Fisheries Surveillance" & DATATYPE %in% c("MMO without effort", "Opportunistic", "") ~ "Non-effort fisheries surveillance",
    TRIPTYPE == "Fisheries Surveillance" & DATATYPE %in% c("C&P Marine Mammal Survey Flights") ~ "Effort-based fisheries surveillance",
    TRIPTYPE == "CCG activities" ~ "Opportunistic CCG",
    TRIPTYPE == "Commercial shipping" ~ "Opportunistic Commercial shipping",
    TRIPTYPE == "Fishing" ~ "Opportunistic fishing",
    TRIPTYPE == "General public activities" ~ "Opportunistic general public",
    TRIPTYPE == "Marine Mammal Research" & DATATYPE %in% c("Unknown effort/legacy records", "MMO without effort", "Opportunistic", "") ~ "Non-effort, MM research",
    TRIPTYPE == "Marine Mammal Research" & DATATYPE == "Targeted cetacean survey" ~ "Effort-based MM research",
    TRIPTYPE == "Marine Mammal Survey" ~ "Effort-based MM research",
    TRIPTYPE == "Military" ~ "Opportunistic military",
    TRIPTYPE == "Multibeam survey" & DATATYPE == "MMO with effort" ~ "Effort-based multibeam survey",
    TRIPTYPE == "Multibeam survey" & DATATYPE == "MMO without effort" ~ "Opportunistic multibeam survey",
    TRIPTYPE == "Oil and Gas" ~ "Opportunistic oil & gas",
    TRIPTYPE == "Passenger vessels" ~ "Opportunistic passenger vessels",
    TRIPTYPE == "Transport Canada Surveillance" ~ "Effort-based, transport canada survey",
    TRIPTYPE == "Whale Rescue" ~ "Non-effort, MM research",
    TRIPTYPE == "Whalewatch" & DATATYPE %in% c("Whalewatch", "Opportunistic", "") ~ "Non-effort whalewatch",
    TRIPTYPE == "Whalewatch" & DATATYPE == "Targeted cetacean survey" ~ "Effort-based MM research",
    TRUE ~ TRIPTYPE))

sightings <- sightings%>%
  mutate(TYPE = case_when(
    TRIPTYPE %in% c("Research (non-marine mammal target species)", "Survey (non-marine mammal target species)") & DATATYPE %in% c("MMO without effort", "Opportunistic", "") ~ "Non-effort, non-MM biological research",
    TRIPTYPE %in% c("Research (non-marine mammal target species)", "Survey (non-marine mammal target species)") & DATATYPE == "MMO with effort" ~ "Effort-based, non-MM biological research",
    TRIPTYPE %in% c("Fisheries Surveillance", "Multibeam survey", "Transport Canada Surveillance") & DATATYPE %in% c("C&P Marine Mammal Survey Flights", "MMO with effort", "Transport Canada Survey Flights") ~ "Effort-based, non-biological survey",
    TRIPTYPE %in% c("Fisheries Surveillance", "Multibeam survey") & DATATYPE %in% c("MMO without effort", "Opportunistic", "") ~ "Non-effort, non-biological activities",
    TRIPTYPE %in% c("CCG activities", "Fishing", "Commercial shipping", "General public activities", "Military", "Oil and Gas", "Passenger vessels") ~ "Non-effort, non-biological activities",
    TRIPTYPE %in% c("Marine Mammal Research", "Marine Mammal Survey", "Whale Rescue", "Whalewatch") & DATATYPE %in% c("Unknown effort/legacy records", "MMO without effort", "Opportunistic", "", "Whalewatch") ~ "Non-effort, MM-focused activities",
    TRIPTYPE %in% c("Marine Mammal Research", "Marine Mammal Survey", "Whalewatch") & DATATYPE %in% c("Targeted cetacean survey", "MMO with effort", "Stratified random megafauna survey") ~ "Effort-based, MM-focused activities",
    TRUE ~ TRIPTYPE))

write.csv(sightings, here('data', 'processed', 'minke_sightings.csv'))

# prep WSDB sightings for zenodo

sightings_cleaned <- sightings%>%
  select(WS_DATE, LATITUDE, LONGITUDE, COMMONNAME, SCIENTIF, MIN_COUNT, BEST_COUNT, MAX_COUNT, TRIPTYPE)%>%
  rename(Date = WS_DATE,
         Latitude = LATITUDE,
         Longitude = LONGITUDE,
         Common_Name = COMMONNAME,
         Scientific_Name = SCIENTIF,
         Min_Count = MIN_COUNT,
         Best_Count = BEST_COUNT,
         Max_Count = MAX_COUNT,
         Trip_Type = TRIPTYPE)%>%
  mutate(Common_Name = case_when(
    Common_Name == 'WHALE-MINKE' ~ 'Minke Whale'
  ))

write.csv(sightings_cleaned, here('data', 'processed', 'minke_sightings_for_submission.csv'))

# prep acoustic data for zenodo----

all_data <- readRDS(here('data', 'processed', 'minke_all_data.RDS'))

data_clean <- all_data%>%
  filter(rec_effort == 1)%>%
  select(group, site_no, rec_date, presence)%>%
  arrange(group, site_no, rec_date)

write.csv(data_clean, here('data', 'processed', 'data_cleaned_for_submission.csv'))
