#Minke Whale Data
#read in and combine all daily presence csvs for minke results only

# load packages
library(pacman)

p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr)

main_folder <-  r"(C:\Users\ColbourneNA\Documents\GitHub\Minke\Input\)"

#make list of csvs----
csv_files <- list.files(
  path = main_folder, 
  pattern = "_dailypresence\\.csv$",
  full.names = TRUE
  )

#function to pull csv filenames for each detection, filter for Ba, pull deploymenet codes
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

#add in deployment metadata (i.e. coordinates)
#bring in metadata----
metadata.in<- read_csv(r"(R:\Science\CetaceanOPPNoise\CetaceanOPPNoise_2\PAM_metadata\deployment_summary.csv)")

metadata <- metadata.in %>% 
  mutate(Deployment = str_replace_all(Deployment,"-","_")) %>% 
  transmute(Deployment, Latitude, Longitude, start = as_date(`In-water_start`)+1, 
            end = as_date(`In-water_end`)-1)%>%
mutate(
  recording_days = as.integer(as.Date(end) - as.Date(start) + 1))%>%
  separate(Deployment, into = c("Dep_Code", "Year", "Month"), sep = "_", remove = FALSE, convert = FALSE)


metadata$Latitude <- as.numeric(metadata$Latitude)
metadata$Longitude <- as.numeric(metadata$Longitude)

write_csv(metadata, "Output/minke_metadata.csv")

#combine metadata with presence data----
all_data <- combined_data %>%
  left_join(metadata, by = c("deployment" = "Deployment"))

write_csv(all_data, "Output/all_data.csv")


#filter for definite annotations only----
minke_presence <- all_data%>%
  filter(presence %in% c("D", "Definite"))

#remove duplicates viewed above (keeps first instance of any duplicated days/sites)
minke_presence <- minke_presence%>%
  distinct(detecdate, deployment, .keep_all = TRUE)

#count number of recording days
minke_presence <- minke_presence%>%
  mutate(
    recording_days = as.integer(as.Date(end) - as.Date(start) + 1))%>%
  separate(deployment, into = c("Dep_Code", "Year", "Month"), sep = "_", remove = FALSE, convert = FALSE)

write_csv(minke_presence, "Output/minke_presence.csv")
