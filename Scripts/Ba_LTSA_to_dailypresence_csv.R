# Create minke whale specific daily presence csvs

library(pacman)
p_load(tidyverse, lubridate,readxl)

# CHANGE THESE ----

deployment_code <- "EMBD_2016_09" # input deployment code

#Specify if Minke log exists
include.minke <- TRUE

# RUN THESE ----

folder_path <-  paste0(r"(R:\Science\CetaceanOPPNoise\CetaceanOPPNoise_5\BaleenWhale_AcousticAnalysis\Deployments\MAR\)",deployment_code,
                       r"(\Results\)")

## Bring in metadata ----
metadata.in<- read_csv(r"(R:\Science\CetaceanOPPNoise\CetaceanOPPNoise_2\PAM_metadata\deployment_summary.csv)")

metadata <- metadata.in %>% 
  mutate(Deployment = str_replace_all(Deployment,"-","_")) %>% 
  filter(Deployment==deployment_code) %>% 
  transmute(Deployment, start = as_date(`In-water_start`)+1, 
            end = as_date(`In-water_end`)-1)


##Import all results----

if(include.minke == TRUE){
  
  minke.in <- list.files(folder_path, pattern = "Ba_LTSA.xls", full.names = TRUE) %>% 
    read_excel(sheet=1)
  
}

## Remove incorrects, non-animal detections, format----

## Minke ----
if (include.minke == TRUE){
  
  minke <-minke.in %>%
    select(`Species Code`,`Start time`,Call) %>% 
    filter(`Species Code` == "Ba") %>% 
    mutate(detecdate = as_date(`Start time`)) %>% 
    mutate(calltype= case_when(str_detect(Call, "Slow-Down")~ "SD",
                               str_detect(Call, "Speed-Up")~ "SU",
                               str_detect(Call, "Constant")~"CT"),
           callcat= "PT") %>% 
    mutate(definite= case_when(Call != "Unspecified"~1,
                               TRUE~0),
           possible=case_when(Call =="Unspecified"~1,
                              TRUE~0)) %>%
    group_by(detecdate,callcat,calltype) %>%
    summarise(definite= ifelse(1 %in% definite, 1,0),
              possible = ifelse(1 %in% possible, 1,0)) %>%
    ungroup() %>% 
    mutate(species="Ba", .after= detecdate)%>% 
    mutate(presence = case_when(definite>0 ~ 'D',
                                definite==0 & possible>0 ~ 'P',
                                definite==0 & possible==0 ~ 'N')) %>% 
    select(!c(definite, possible))
  
}


# remove days not included in effort (based on full 24-hour recordings)
minke <- minke %>% 
  filter(detecdate>=metadata$start) %>% 
  filter(detecdate<=metadata$end)

# write to csv ----
csv_name <- paste0(deployment_code, "_minkewhale_dailypresence.csv")
write.csv(minke, here('data', 'dailypresence', csv_name))

