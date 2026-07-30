#Calculating standardized metrics of species occurrence based on Transue et al. (2026)

library(pacman)

p_load(tidyverse,here,lubridate,sf,mapdata,marmap,ggspatial,ggnewscale,ggpattern,ggrepel,zoo)

all_data <- readRDS(here('data', 'processed', 'minke_results.RDS'))
all.data <- all_data%>%
  filter(rec_effort != 0)

stn_summary <- read.csv(here('data', 'metadata', 'station_summary.csv'))

#calculate number of recording days and percent presence per station
stations <- all.data%>%
  group_by(station, group, site_no)%>%
  summarise(rec_effort = sum(rec_effort))%>%
  ungroup()

#add station summary info to station presence
stations <- stations %>%
  left_join(stn_summary, by = c('station' = 'Code'))

all.data.occurrence<-all.data %>%
  mutate(iso_week = isoweek(rec_date),
         year = year(rec_date),
         month = month.abb[month(rec_date)],
         season = case_when(month %in% c("Dec","Jan","Feb")~"WINTER",
                            month %in% c("Mar","Apr","May")~"SPRING",
                            month %in% c("Jun","Jul","Aug")~"SUMMER",
                            month %in% c("Sep","Oct","Nov")~"FALL")) %>%
  replace(is.na(.),0) %>%
  complete(station, season = season, fill = list(rec_effort = 0, presence = 0)) %>%
  left_join(stations %>% select(station, Latitude, Longitude), by = "station") %>% 
  drop_na(deployment)

#Recurrence----
#is a binary score where:
#1=at least one presence day within the 7 days following each presence day
#0=no presence days within the 7 days following this detection day
#NA=not a day with presence
recurrence <- all.data.occurrence %>%
  group_by(group) %>%
  mutate(recurrence = map_int(1:n(), ~ {
          if (presence[.x]==1 && .x<=n()-7) {as.integer(any(presence[(.x+1):(.x+7)]==1))}
          else {NA_integer_}}))%>%
  ungroup()

#Weekly average proportions of recurrence are the sum of recurrence scores divided by the number of presence days per week
recurrence_1week_avg <- recurrence %>%
  group_by(group, iso_week) %>%
  summarize(recurrence_1week_avg = round((sum(recurrence,na.rm=TRUE)/sum(presence)),2)) %>%
  mutate(recurrence_1week_avg = replace(recurrence_1week_avg,is.nan(recurrence_1week_avg),NA))

#Five-week rolling averages ----
#(two weeks before to two weeks after the focal week with at least one presence day)
#are used to smooth short-term variability
recurrence_5week_avg <- recurrence_1week_avg %>%
  group_by(group) %>%
  mutate(recurrence_5week_avg = rollapply(recurrence_1week_avg,width=5,mean,align="center",na.rm=TRUE,fill=NA)) %>%
  ungroup() %>%
  mutate_all(~ifelse(is.nan(.),NA,.))

#Persistence----
#is the consecutive number of presence days
#persistence events are required to last for more than one day
persistence <- all.data.occurrence %>%
  group_by(deployment, group) %>%
  mutate(consecutive = cumsum(lag(presence,default=0)==0 & presence==1),
         persistence = ifelse((lag(presence,default=0)==0 & presence==1 & lead(presence,default=0)==1),
                                     ave(presence,consecutive,FUN=sum),NA)) %>%
  ungroup() %>%
  select(-consecutive)


#Average persistence length by region (sum of persistence lengths divided by the number of persistence events by region)
persistence_avg_region <- persistence %>%
  group_by(deployment, group) %>%
  summarize(persistence_avg = round((sum(persistence,na.rm=TRUE)/sum(persistence>0,na.rm=TRUE)),2)) %>%
  ungroup() %>%
  mutate(persistence_avg = replace(persistence_avg,is.nan(persistence_avg),NA))

# #Mean and SD----
# stats_recurrence_1week <- recurrence_1week_avg_metadata %>%
#   group_by(season) %>%
#   summarize(mean_recurrence_1week = round(mean(recurrence_1week_avg,na.rm=TRUE),2),
#             sd_recurrence_1week = round(sd(recurrence_1week_avg,na.rm=TRUE),2)) %>%
#   mutate_all(~ifelse(is.nan(.),NA,.))
# 
# stats_recurrence_5week <- recurrence_5week_avg_metadata %>%
#   group_by(season) %>%
#   summarize(mean_recurrence_5week = round(mean(recurrence_5week_avg,na.rm=TRUE),2),
#             sd_recurrence_5week = round(sd(recurrence_5week_avg,na.rm=TRUE),2)) %>%
#   mutate_all(~ifelse(is.nan(.),NA,.))
# 
# stats_persistence <- persistence_avg %>%
#   summarize(mean_persistence_avg = round(mean(persistence_avg,na.rm=TRUE),2),
#             sd_persistence_avg = round(sd(persistence_avg,na.rm=TRUE),2)) %>%
#   ungroup() %>%
#   mutate_all(~ifelse(is.nan(.),NA,.))

#Plots----
##Boxplots----
###recurrence_1week_avg----
recurrence_1week_plot <- ggplot() +
  geom_point(data=recurrence_1week_avg,aes(x=factor(iso_week), y=recurrence_1week_avg),alpha=0.7)+
  facet_wrap(~group, ncol = 1)+
  # add labels
  labs(x="",y="Proportion of recurrence within 7 days after an initial detection")+
  
  scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
                   labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
                              'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
  # format plot 
  theme(panel.grid.minor = element_blank(), 
        panel.grid.major.x= element_blank(), 
        panel.grid.major.y = element_line(colour = "grey"), #to see grid lines
        panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
        axis.text.x = element_text(size = 12), # format x axis font 
        axis.title = element_text(size = 14, face = "bold"),
        strip.text.x = element_text(size = 10), # format facet heading/ year text 
        strip.background =element_blank(), # format facet strip background and border
        panel.border = element_rect(fill = NA, colour = "grey"),
        plot.margin = margin(0.1,0.5,0.1,0.1,"cm")) # format plot border
recurrence_1week_plot


###recurrence_5week_avg----
recurrence_5week_plot <- ggplot() +
  geom_line(data=recurrence_5week_avg,aes(x=factor(iso_week),y=recurrence_5week_avg, group = 1), linewidth = 1, colour = "blue")+
  facet_wrap(~group, ncol = 1)+
  # add labels
  labs(x="",y="Average 5 week recurrence")+
  
  scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
                   labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
                              'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
  # format plot 
  theme(panel.grid.minor = element_blank(), 
        panel.grid.major.x= element_blank(), 
        panel.grid.major.y = element_line(colour = "grey"), #to see grid lines
        panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
        axis.text.x = element_text(size = 12), # format x axis font 
        axis.title = element_text(size = 14, face = "bold"),
        strip.text.x = element_text(size = 10), # format facet heading/ year text 
        strip.background =element_blank(), # format facet strip background and border
        panel.border = element_rect(fill = NA, colour = "grey"),
        plot.margin = margin(0.1,0.5,0.1,0.1,"cm")) # format plot border
recurrence_5week_plot

#all reccurrence plot
recurrence_plot <- ggplot() +
  geom_point(data=recurrence_1week_avg,aes(x=factor(iso_week), y=recurrence_1week_avg),alpha=0.7)+
  geom_line(data=recurrence_5week_avg,aes(x=factor(iso_week),y=recurrence_5week_avg, group = 1), linewidth = 1, colour = "blue")+
  facet_wrap(~group, ncol = 1)+
  # add labels
  labs(x="",y="Average 5 week recurrence")+
  
  scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
                   labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
                              'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
  # format plot 
  theme(panel.grid.minor = element_blank(), 
        panel.grid.major.x= element_blank(), 
        panel.grid.major.y = element_line(colour = "grey"), #to see grid lines
        panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
        axis.text.x = element_text(size = 12), # format x axis font 
        axis.title = element_text(size = 14, face = "bold"),
        strip.text.x = element_text(size = 10), # format facet heading/ year text 
        strip.background =element_blank(), # format facet strip background and border
        panel.border = element_rect(fill = NA, colour = "grey"),
        plot.margin = margin(0.1,0.5,0.1,0.1,"cm")) # format plot border
recurrence_plot

###persistence----
persistence_boxplot <- ggplot() +
  geom_boxplot(data=persistence_avg_region,aes(x= group,y=persistence_avg, fill = group),alpha=0.7)+
  # add labels
  labs(x="",y="Average Persistence", title = "Average persistance of each deployment within each region")+
  # format plot 
  theme_bw()+
  theme(panel.grid.minor = element_blank(), 
        panel.grid.major.y= element_blank(), 
        panel.grid.major.x = element_blank(), # use element_line(size = 0.5, colour = "grey") to see grid lines
        panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
        axis.text.x = element_text(size = 12), # format x axis font 
        axis.ticks.x = element_blank(),
        axis.title = element_text(size = 14, face = "bold"),
        legend.position = "none",
        strip.background =element_rect(fill="white", colour = "black"), # format facet strip background and border
        panel.border = element_rect(fill = NA, colour = "black"))

persistence_boxplot

persistence_events_boxplot <- ggplot() +
  geom_boxplot(data=persistence_events,aes(x= group,y=persistence, fill = group))+
  # add labels
  labs(x="",y="Average Persistence", title = "Individual persistence events within each region")+
  # format plot 
  theme_bw()+
  theme(panel.grid.minor = element_blank(), 
        panel.grid.major.y= element_blank(), 
        panel.grid.major.x = element_blank(), # use element_line(size = 0.5, colour = "grey") to see grid lines
        panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
        axis.text.x = element_text(size = 12), # format x axis font 
        axis.ticks.x = element_blank(),
        axis.title = element_text(size = 14, face = "bold"),
        legend.position = "none",
        strip.background =element_rect(fill="white", colour = "black"), # format facet strip background and border
        panel.border = element_rect(fill = NA, colour = "black"))

persistence_events_boxplot

#Mean and SD with metadata
stats_recurrence_1week_metadata <- recurrence_1week_avg %>%
  group_by(group) %>%
  reframe(mean_recurrence_1week = mean(recurrence_1week_avg,na.rm=TRUE),
            sd_recurrence_1week = round(sd(recurrence_1week_avg,na.rm=TRUE),2)) %>%
  mutate_all(~ifelse(is.nan(.),NA,.))

#Long-term average for each region
recurrence_region_avg <- recurrence_1week_avg_metadata %>%
  group_by(group) %>%
  summarize(
    recurrence_region_avg = mean(recurrence_1week_avg, na.rm = TRUE)
  )

#Interaction of average recurrence and average persistence length
recurrence_persistence <- stats_recurrence_1week_metadata%>%
  left_join(persistence_avg_region, by = "group")

recurrence_persistence_plot <- ggplot() +
  geom_point(data = recurrence_persistence, aes(x = mean_recurrence_1week, y = persistence_avg, colour = group, fill = group), size = 5)+
  # add labels
  labs(x="Average Recurrence (%)",y="Average Persistence Length (days)")+
  # format plot 
  theme_bw()+
  theme(panel.grid.minor = element_blank(), 
        panel.grid.major.y= element_blank(), 
        panel.grid.major.x = element_blank(), # use element_line(size = 0.5, colour = "grey") to see grid lines
        panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
        axis.text.x = element_text(size = 12), # format x axis font 
        axis.text.y = element_text(size = 12) # format y axis font
  )
recurrence_persistence_plot


# #Overall study area proportions of recurrence are the sum of recurrence scores divided by the number of presence days
# recurrence_overall_avg <- recurrence %>%
#   summarize(recurrence_overall_avg = round((sum(recurrence,na.rm=TRUE)/sum(presence)),2)) %>%
#   ungroup()
# 
# #Long-term average for each region
# recurrence_region_avg <- recurrence_1week_avg_metadata %>%
#   group_by(group) %>%
#   summarize(
#     recurrence_region_avg = mean(recurrence_1week_avg, na.rm = TRUE)
#   )
# 
# #annual recurrence for each region
# annual_recurrence_region <- recurrence_1week_avg_metadata %>%
#   group_by(group, year) %>%
#   summarize(
#     annual_recurrence = mean(recurrence_1week_avg, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# #calculate annual anomalies relative to regions baseline
# annual_anomalies_grp <- annual_recurrence_region %>%
#   left_join(recurrence_region_avg, by = "group") %>%
#   mutate(
#     annual_anomaly = round(
#       ((annual_recurrence - recurrence_region_avg) /
#          recurrence_region_avg) * 100,
#       2
#     )
#   )
# 
# #calculate magnitude of change for each region
# magnitude_change_grp <- annual_anomalies_grp %>%
#   group_by(group) %>%
#   summarize(
#     magnitude_change = round(
#       mean(abs(annual_anomaly), na.rm = TRUE),
#       2
#     )
#   )
