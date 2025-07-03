#summarize minke daily presence

# load packages
library(pacman)

p_load(purrr, dplyr, lubridate, tidyverse, here, stringr, readr)

minke_presence <- read.csv("Output/minke_presence.csv")

#percentage of recording days with minke presence
dep_sum <- minke_presence%>%
  group_by(deployment, recording_days)%>%
  dplyr::summarise(count=n())%>%
  mutate(percentdays = count/recording_days *100)

#monthly percentage with minke presence
month_sum <- minke_presence%>%
  group_by(deployment, detectionmonth, recording_days)%>%
  dplyr::summarise(count=n())%>%
  mutate(monthlypercent = count/recording_days *100)

