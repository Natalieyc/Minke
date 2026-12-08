#Calculating standardized metrics of species occurrence based on Transue et al. (2026)

#load and set up data-----
library(pacman)

p_load(tidyverse,here,lubridate,sf,mapdata,marmap,ggspatial,ggnewscale,ggpattern,ggrepel,zoo)

all_data <- readRDS(here('data', 'processed', 'minke_all_data.RDS'))
all.data <- all_data%>%
  filter(rec_effort != 0)

#calculate number of recording days and percent presence per station
stations <- all.data%>%
  group_by(station, group, site_no)%>%
  summarise(rec_effort = sum(rec_effort))%>%
  ungroup()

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
  left_join(stations %>% select(station), by = "station") %>% 
  drop_na(deployment)

all.data.occurrence <- all.data.occurrence%>%
  arrange(deployment, rec_date)

#collapse data so that there is one row for each date of every region
region_daily <- all.data.occurrence %>%
  group_by(group, rec_date) %>%
  summarize(
    iso_week = first(iso_week),
    year = first(year),
    month = first(month),
    season = first(season),
    presence = as.integer(any(presence == 1)),
    rec_effort = sum(rec_effort, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(group, rec_date)

group.pal <- c('Cabot Strait' = '#01295F',
               'Eastern Coast' = '#00D1E0',
               'Western Shelf' = '#BFA0CF',
               'Western Slope' = '#6C9E42',
               'Eastern Shelf' = '#F96E46',
               'Eastern Slope' = '#F8D93B')

#Recurrence----
#is a binary score where:
#1=at least one presence day within the 7 days following each presence day
#0=no presence days within the 7 days following this detection day
#NA=not a day with presence

recurrence <- region_daily %>%
  arrange(group, rec_date) %>%
  group_by(group) %>%
  mutate(
    recurrence = {
      recorded_dates <- rec_date
      
      map_int(seq_along(rec_date), function(i) {
        
        if (presence[i] == 0)
          return(NA_integer_)
        
        expected_dates <- rec_date[i] + 1:7
        
        # Incomplete 7-day recording window
        if (!all(expected_dates %in% recorded_dates))
          return(NA_integer_)
        
        # Another detection within the complete window?
        as.integer(any(
          presence[recorded_dates %in% expected_dates] == 1
        ))
      })
    }
  ) %>%
  ungroup()

#average weekly recurrence by region
recurrence_1week_avg <- recurrence %>%
  group_by(group, iso_week) %>%
  summarize(
    recurrence_1week_avg = if_else(
      sum(!is.na(recurrence)) > 0,
      round(
        sum(recurrence, na.rm = TRUE) /
          sum(!is.na(recurrence)),
        2
      ),
      NA_real_
    ),
    .groups = "drop"
  )

#Overall study area proportions of recurrence are the sum of recurrence scores divided by the number of presence days
recurrence_overall_avg <- recurrence %>%
  summarize(
    recurrence_1week_avg = if_else(
      sum(!is.na(recurrence)) > 0,
      round(
        sum(recurrence, na.rm = TRUE) /
          sum(!is.na(recurrence)),
        2
      ),
      NA_real_
    ),
    .groups = "drop"
  )

#Five-week rolling averages ----
#(two weeks before to two weeks after the focal week with at least one presence day)
#are used to smooth short-term variability
recurrence_5week_avg <- recurrence_1week_avg %>%
  group_by(group) %>%
  mutate(recurrence_5week_avg = rollapply(recurrence_1week_avg,width=5,mean,align="center",na.rm=TRUE,fill=NA)) %>%
  ungroup() %>%
  mutate_all(~ifelse(is.nan(.),NA,.))

###recurrence_1week_avg----
# recurrence_1week_plot <- ggplot() +
#   geom_point(data=recurrence_1week_avg,aes(x=factor(iso_week), y=recurrence_1week_avg),alpha=0.7)+
#   facet_wrap(~group, ncol = 1)+
#   # add labels
#   labs(x="",y="Proportion of recurrence within 7 days after an initial detection")+
#   
#   scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
#                    labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
#                               'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
#   # format plot 
#   theme(panel.grid.minor = element_blank(), 
#         panel.grid.major.x= element_blank(), 
#         panel.grid.major.y = element_line(colour = "grey"), #to see grid lines
#         panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
#         axis.text.x = element_text(size = 12), # format x axis font 
#         axis.title = element_text(size = 14, face = "bold"),
#         strip.text.x = element_text(size = 10), # format facet heading/ year text 
#         strip.background =element_blank(), # format facet strip background and border
#         panel.border = element_rect(fill = NA, colour = "grey"),
#         plot.margin = margin(0.1,0.5,0.1,0.1,"cm")) # format plot border
# recurrence_1week_plot
# 
# 
# ###recurrence_5week_avg----
# recurrence_5week_plot <- ggplot() +
#   geom_line(data=recurrence_5week_avg,aes(x=factor(iso_week),y=recurrence_5week_avg, group = 1), linewidth = 1, colour = "blue")+
#   facet_wrap(~group, ncol = 1)+
#   # add labels
#   labs(x="",y="Average 5 week recurrence")+
#   
#   scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
#                    labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
#                               'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
#   # format plot 
#   theme(panel.grid.minor = element_blank(), 
#         panel.grid.major.x= element_blank(), 
#         panel.grid.major.y = element_line(colour = "grey"), #to see grid lines
#         panel.background = element_rect(fill= "white", colour = "grey50"), # format gridlines and background
#         axis.text.x = element_text(size = 12), # format x axis font 
#         axis.title = element_text(size = 14, face = "bold"),
#         strip.text.x = element_text(size = 10), # format facet heading/ year text 
#         strip.background =element_blank(), # format facet strip background and border
#         panel.border = element_rect(fill = NA, colour = "grey"),
#         plot.margin = margin(0.1,0.5,0.1,0.1,"cm")) # format plot border
# recurrence_5week_plot

#all reccurrence plot
recurrence_plot <- ggplot() +
  geom_point(data=recurrence_1week_avg,aes(x=factor(iso_week), y=recurrence_1week_avg),alpha=0.7)+
  geom_line(data=recurrence_5week_avg,aes(x=factor(iso_week),y=recurrence_5week_avg, group = 1), linewidth = 1, colour = "blue")+
  facet_wrap(~group, ncol = 1)+
  # add labels
  labs(x="",y="Proportion of reccurrence within 7 days after initial detection")+
  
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


#PERSISTENCE BY REGION----

  #Persistence is the consecutive number of presence days (in this case within each region)
  
  #In other words, if a pulse train was confirmed on 2 consecutive days at 2 different sites
    # that are within the same region, this would count as a persistence event of 2 days
  
  #Persistence events are required to last for more than one day
  
  #Persistence does not account for end of deployments because we don't want to discredit
    # the fact that a whale was still present or not present at the end of a deployment

#calculate individual persistence events within each region
persistence <- all.data.occurrence %>%
  group_by(group) %>%
  mutate(consecutive = cumsum(lag(presence,default=0)==0 & presence==1),
         persistence = ifelse((lag(presence,default=0)==0 & presence==1 & lead(presence,default=0)==1),
                              ave(presence,consecutive,FUN=sum),NA)) %>%
  ungroup() %>%
  select(-consecutive)

#Average persistence length (days) by region ----
#sum of all persistence event lengths within a region divided by the total number of persistence events in the region
persistence_avg_region <- persistence %>%
  group_by(group) %>%
  summarize(persistence_avg = round((sum(persistence,na.rm=TRUE)/sum(persistence>0,na.rm=TRUE)),2)) %>%
  ungroup() %>%
  mutate(persistence_avg = replace(persistence_avg,is.nan(persistence_avg),NA))

#Overall persistence
persistence_overall_avg <- persistence %>%
  summarize(persistence_avg = round((sum(persistence,na.rm=TRUE)/sum(persistence>0,na.rm=TRUE)),2)) %>%
  ungroup() %>%
  mutate(persistence_avg = replace(persistence_avg,is.nan(persistence_avg),NA))

#Persistence boxplot 
  # this shows the same as Transue et al. 2026 Figure 10

persistence_boxplot <- ggplot() +
  geom_boxplot(data=persistence, aes(x= group, y=persistence, fill = group))+
  # add labels
  labs(x="",y="Persistence length (days)", title = "Lengths of persistence events by region")+
  # format plot 
  theme_bw()+
  scale_fill_manual(values = group.pal) +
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

#PERSISTENCE BY DEPLOYMENT----

#calculate individual persistence events within each deployment

persistence_dep <- all.data.occurrence %>%
  group_by(deployment) %>%
  mutate(consecutive = cumsum(lag(presence,default=0)==0 & presence==1),
         persistence = ifelse((lag(presence,default=0)==0 & presence==1 & lead(presence,default=0)==1),
                              ave(presence,consecutive,FUN=sum),NA)) %>%
  ungroup() %>%
  select(-consecutive)

#Average persistence length (days) by region 
#sum of all persistence event lengths within a region divided by the total number of persistence events in the region

avg_persistence_dep <- persistence_dep %>%
  group_by(deployment, group) %>%
  summarize(persistence_avg = round((sum(persistence,na.rm=TRUE)/sum(persistence>0,na.rm=TRUE)),2)) %>%
  ungroup() %>%
  mutate(persistence_avg = replace(persistence_avg,is.nan(persistence_avg),NA))

#Average persistence of deployments by region

avg_persistence_boxplot <- ggplot() +
  
  geom_boxplot(data= avg_persistence_dep,aes(x= group,y=persistence_avg, fill = group))+
  
  # add labels
  labs(x="",y="Average persistence length (days)", title = "Average persistence lengths of deployments by region")+
  
  # format plot 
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

avg_persistence_boxplot

#SEASONAL RECURRENCE PERSISTENCE INTERACTION BY REGION----

#average seasonal recurrence by region
recurrence_1week_seasonal_avg <- recurrence %>%
  group_by(group, season) %>%
  summarize(
    recurrence_1week_avg = if_else(
      sum(!is.na(recurrence)) > 0,
      round(
        sum(recurrence, na.rm = TRUE) /
          sum(!is.na(recurrence)),
        2
      ),
      NA_real_
    ),
    .groups = "drop"
  )

#average seasonal persistence by region
persistence_seasonal_avg_region <- persistence %>%
  group_by(group, season) %>%
  summarize(persistence_avg = round((sum(persistence,na.rm=TRUE)/sum(persistence>0,na.rm=TRUE)),2)) %>%
  ungroup() %>%
  mutate(persistence_avg = replace(persistence_avg,is.nan(persistence_avg),NA))

recurrence_persistence <- recurrence_1week_seasonal_avg%>%
  left_join(persistence_seasonal_avg_region, by = c('group', 'season'))

season.order <- c("SPRING", "SUMMER", "FALL", "WINTER")
recurrence_persistence$season <- factor(recurrence_persistence$season, levels = season.order)

recurrence_persistence_plot <- ggplot() +
  geom_point(data = recurrence_persistence, aes(x = recurrence_1week_avg, y = persistence_avg, colour = group, fill = group), size = 5)+
  facet_wrap(~season) +
  # add labels
  labs(x="Average recurrence (%)",y="Average persistence length (days)")+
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


