# Create minke whale specific daily presence csvs

library(pacman)
p_load(tidyverse, lubridate, readxl, here)

deployment_codes <- read_csv(here('data', 'metadata', 'deployment_codes.csv')) %>%
  pull(deployment_code)

## Bring in metadata ----
metadata.in<- read_csv(r"(R:\Science\CetaceanOPPNoise\CetaceanOPPNoise_2\PAM_metadata\deployment_summary.csv)") %>% 
  mutate(Deployment = str_replace_all(Deployment,"-","_"))

# Create daily presence csvs from minke LTSA excel files
# RUN LOOP ----

for (deployment_code in deployment_codes) {
  
  # initialize data frames ----
  big4 <- NULL
  minke <- NULL
  
  message("Processing: ", deployment_code)
  
  # Specify deployment folder ----
  
  folder_path <- paste0(
    r"(R:\Science\CetaceanOPPNoise\CetaceanOPPNoise_5\BaleenWhale_AcousticAnalysis\Deployments\MAR\)",
    deployment_code,
    r"(\Results\)"
  )
  
  # Bring in metadata ----
  
  metadata <- metadata.in %>%
    filter(Deployment == deployment_code) %>%
    transmute(
      Deployment,
      start = as_date(`In-water_start`) + 1,
      end = as_date(`In-water_end`) - 1
    )
  
  # Check that metadata exists ----
  
  if (nrow(metadata) == 0) {
    message("No metadata found for: ", deployment_code)
    next
  }
  
  # Big4----
  
  big4.files <- list.files(folder_path, pattern = "FINAL.csv", full.names = TRUE)
  
  if (length(big4.files) > 0) {
  
  big4.in <- read_csv(big4.files[1])
  
  big4 <- big4.in %>% 
    select(`Start date and time (UTC)`, Species, `Call type`, V25) %>%
    filter(grepl(paste0("^(UN\\|)?(?:",paste(c('BW',"FW","SW","HB", "MW","RW"), collapse = "|"),")$"),Species)) %>% 
    mutate(detecdate=as_date(`Start date and time (UTC)`),
           calltype = `Call type`,
           callcat = V25) %>% 
    mutate(definite= ifelse(!grepl("^(UN\\|)", Species),1,0),
           possible= ifelse(grepl("^(UN\\|)", Species),1,0)) %>% 
    mutate(species = case_when((Species=="BW"|Species=="UN|BW")~ "Bm",
                               (Species=="FW"|Species=="UN|FW")~ "Bp",
                               (Species=="SW"|Species=="UN|SW")~ "Bb",
                               (Species=="HB"|Species=="UN|HB")~ "Mn",
                               (Species=="RW"|Species=="UN|RW")~ "Eg",
                               (Species=="MW"|Species=="UN|MW")~ "Ba")) %>% 
    group_by(detecdate, species,callcat, calltype) %>% 
    summarise(definite= ifelse(1 %in% definite, 1,0),
              possible = ifelse(1 %in% possible, 1,0)) %>%
    ungroup() %>% 
    mutate(presence = case_when(definite>0 ~ 'D',
                                definite==0 & possible>0 ~ 'P',
                                definite==0 & possible==0 ~ 'N')) %>% 
    select(!c(definite, possible))
  
  # Remove days not included in effort ----
  big4 <- big4 %>%
    filter(detecdate >= metadata$start) %>%
    filter(detecdate <= metadata$end)
  } else {
    message("No Big4 file found for: ", deployment_code)
  }
  
  # Import Minke results ----
  
  minke_files <- list.files(
    folder_path,
    pattern = "Ba_LTSA.xls",
    full.names = TRUE
  )
  
  if (length(minke_files) > 0) {
  
  minke.in <- read_excel(minke_files[1], sheet = 1)
  
  # Remove incorrects, non-animal detections, format ----
  
  minke <- minke.in %>%
    select(`Species Code`, `Start time`, Call) %>%
    filter(`Species Code` == "Ba") %>%
    mutate(
      detecdate = as_date(`Start time`),
      calltype = case_when(
        str_detect(Call, "Slow-Down") ~ "SD",
        str_detect(Call, "Speed-Up") ~ "SU",
        str_detect(Call, "Constant") ~ "CT"
      ),
      callcat = "PT"
    ) %>%
    mutate(
      definite = case_when(
        Call != "Unspecified" ~ 1,
        TRUE ~ 0
      ),
      possible = case_when(
        Call == "Unspecified" ~ 1,
        TRUE ~ 0
      )
    ) %>%
    group_by(detecdate, callcat, calltype) %>%
    summarise(
      definite = ifelse(1 %in% definite, 1, 0),
      possible = ifelse(1 %in% possible, 1, 0),
      .groups = "drop"
    ) %>%
    mutate(species = "Ba", .after = detecdate) %>%
    mutate(
      presence = case_when(
        definite > 0 ~ "D",
        definite == 0 & possible > 0 ~ "P",
        definite == 0 & possible == 0 ~ "N"
      )
    ) %>%
    select(!c(definite, possible))
  
  # Remove days not included in effort ----
  minke <- minke %>%
    filter(detecdate >= metadata$start) %>%
    filter(detecdate <= metadata$end)
  
  } else { 
    message("No Minke file found for: ", deployment_code)
  }
  
  #combine big4 and minkes
  
  if (is.null(big4) && is.null(minke)) {
    
    # Create empty dataframe with expected columns
    baleen.daily <- tibble(
      detecdate = as.Date(character()),
      species = character(),
      callcat = character(),
      calltype = character(),
      presence = character()
    )
    
  } else {
    
    baleen.daily <- bind_rows(big4, minke) %>%
      distinct() %>%
      arrange(detecdate, species)
  }
  
  # Write to CSV ----
  
  csv_name <- paste0(
    deployment_code,
    "_minkewhale_dailypresence.csv"
  )
  
  write.csv(
    baleen.daily,
    here("data", "dailypresence", csv_name),
    row.names = FALSE
  )
  
  message("Finished: ", deployment_code)
  
}

message("All deployments processed!")
