#Clean Minke Whale Data
#N. Colbourne Oct. 2025
#read in and combine all daily presence csvs for minke results only

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr)

main_folder <-  r"(C:\Users\ColbourneNA\Documents\GitHub\Minke\Input\dailypresence)"

#make list of csvs----
csv_files <- list.files(
  path = main_folder, 
  pattern = "_dailypresence\\.csv$",
  full.names = TRUE
  )

#function to pull csv filenames for each detection, filter for Ba, pull deployment codes
read_and_filter_csv <- function(file_path) {
  # Extract filename
  filename <- basename(file_path)
  #Extract deployment code: everything before "_YYYY_MM_dailypresence"
  deployment_code <- str_extract(filename, "^[^_]+_\\d{4}_\\d{2}")
  
  # Read and filter
  df <- read_csv(file_path, show_col_types = FALSE) %>%
    filter(species == "Ba") %>%
    mutate(
      deployment = deployment_code,
      filename = filename
      )
  
  return(df)
}

#combine all daily presence csvs----
combined_data <- map_dfr(csv_files, read_and_filter_csv)

combined_data <- combined_data %>%
  select(deployment, detecdate, species, callcat, calltype, presence, filename)

detectdate <- as.POSIXct(combined_data$"detecdate", tz = "UTC", format = "%m/%d/%Y")

combined_data <- combined_data%>%
  mutate(detectionyear=year(detectdate), detectionmonth = month(detectdate), detectionday = yday(detectdate)) #so we can check seasonality


#definite presence----
#filter for definite annotations only
minke_presence <- combined_data%>%
  filter(presence %in% c("D", "Definite"))

#remove duplicates viewed above (keeps first instance of any duplicated days/sites)
minke_presence <- minke_presence%>%
  distinct(detecdate, deployment, .keep_all = TRUE)

write_rds(minke_presence, "Output/minke_presence.rds")


#add in deployment metadata (i.e. coordinates)
#bring in metadata----
metadata.in<- read_csv("Input/metadata/deployment_summary.csv")

#will get warning for deployment codes with more than three parts (ie. DEP CODE, YEAR, MONTH, eg. SABV_2019_06_VLA)
#calculate number of recording days per deployment
metadata <- metadata.in %>% 
  mutate(Deployment = str_replace_all(Deployment,"-","_")) %>% 
  transmute(Deployment, start = as_date(`In-water_start`)+1, 
            end = as_date(`In-water_end`)-1)%>%
mutate(
  recording_days = as.integer(as.Date(end) - as.Date(start) + 1))%>%
  separate(Deployment, into = c("Dep_Code", "Year", "Month"), sep = "_", remove = FALSE, convert = FALSE)

#read in missing dates
missing_dates <- read_csv("Input/metadata/missing_dates.csv", show_col_types = FALSE)
missing_dates$start_missing <- ymd(missing_dates$start_missing)
missing_dates$end_missing <- ymd(missing_dates$end_missing)

missing_dates <- missing_dates%>%
  filter(deployment != "GMB-2022-10")%>%
  mutate(deployment = str_replace_all(deployment,"-","_"))%>%
  transmute(deployment, start_missing = as_date(`start_missing`), 
            end_missing = as_date(`end_missing`))%>%
  mutate(
    missing_days = as.Date(end_missing) - as.Date(start_missing) + 1)

missing_dates$missing_days <- as.numeric(missing_dates$missing_days)

missing_dates <- missing_dates%>%
  group_by(deployment)%>%
  summarise(missing_days = sum(missing_days, na.rm = TRUE))

#combine metadata and missing dates
metadata <- metadata%>%
  left_join(missing_dates, by = c("Deployment" = "deployment"))

#calculate total days (recording days - missing days)
metadata <- metadata%>%
  mutate(total_rec_days = recording_days - missing_days)%>%
  mutate(total_rec_days = coalesce(total_rec_days, recording_days))

#tracking sheet----
trackingsheet <- read_csv("Input/metadata/minkeanalysis_trackingsheet.csv", show_col_types = FALSE)%>%
  select(deployment, minke_complete, analyst, dailypresence.csv, comments)

#combine tracking sheet data with metadata
metadata <- metadata%>%
  left_join(trackingsheet, by = c("Deployment" = "deployment"))

metadata <- metadata%>%
  filter(minke_complete == "Y")

#read in station metadata
#read in station metadata
stations <- read.csv("Input/metadata/mooring_stations.csv")

#combine station metadata with station presence to get general station coordinates
metadata <- metadata%>%
  left_join(stations, by = c("Dep_Code" = "Station"))

write_rds(metadata, "Output/minke_metadata.rds")
