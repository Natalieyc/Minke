#----------------------------------------

# Script Name: figures.R

# Purpose: Maps/figures of stations, and spatial/seasonal patterns 
#   for minke whale occurrence manuscript

# Author: N. Colbourne (based on scripts by J. Stanistreet)

# Date created: 2026-03

#----------------------------------------

# load packages
library(pacman)
p_load(purrr, dplyr, lubridate, tidyverse, here, ggnewscale, stringr, readr, 
       ggpattern, ggplot2, sf, ggrepel, viridis, forcats, RColorBrewer, terra, 
       tidyterra, cowplot, marmap, ggh4x, ggspatial)

#load data
all_data <- readRDS(here('data', 'processed', 'minke_all_data.RDS'))
depl_summary <- read.csv(here('data', 'processed', 'deployment_data_full.csv'))
stn_summary <- read.csv(here('data', 'metadata', 'station_summary.csv'))

# path to shapefiles folder
shapefiles <- 'R:/Science/CetaceanOPPNoise/CetaceanOPPNoise_2/shapefiles'
# load land areas shapefile
north_america <- read_sf(here(shapefiles, 'coastline', 'north_america','north_america.shp')) %>%
  st_transform(crs = 4326)

#bathymetry
bath <- readRDS("shapes/bathymetry/bathymetry.RDS")

#------------------------------------------


# Figure 1 - Stations Map----

#calculate number of recording days and percent presence per station
stations <- all_data%>%
  group_by(station, group, site_no)%>%
  summarise(rec_effort = sum(rec_effort))%>%
  ungroup()

#add station summary info to station presence
stations <- stations %>%
  left_join(stn_summary, by = c('station' = 'Code'))

group.order <- c('Cabot Strait',
                 'Eastern Coast',
                 'Eastern Shelf',
                 'Eastern Slope',
                 'Western Shelf',
                 'Western Slope')

stations$group <- factor(stations$group, levels = group.order)

group.pal <- c('Cabot Strait' = '#01295F',
               'Eastern Coast' = '#00D1E0',
               'Western Shelf' = '#BFA0CF',
               'Western Slope' = '#6C9E42',
               'Eastern Shelf' = '#F96E46',
               'Eastern Slope' = '#F8D93B')


Fig1 <- ggplot() +
  
  # # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  
  scale_fill_gradientn(
    name = "Depth (m)",
    colours = c("white", "#ECF7FD", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
    values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
    na.value = "transparent"
  ) +
  
  #land
  geom_sf(data = north_america, color= NA, fill="grey60") +
  
  
  #new scale for fill
  new_scale_fill() +
  
  #stations
  geom_point(data = stations, aes(x = Longitude, y = Latitude, fill = group),
             colour = "black", shape = 21, stroke = 0.5, size = 4, alpha = 0.8)+
  
  #labels
  geom_text_repel(data = stations, aes(x = Longitude, y = Latitude, label = site_no),
                  box.padding = 0.2, point.padding = 0.2, size = 3.6)+
  
  coord_sf(expand = FALSE) +
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  coord_sf(xlim = c(-68, -55.5), ylim = c(41, 48), expand = FALSE)+
  scale_fill_manual(values = group.pal) +
  
  theme(legend.position = "none",
        axis.text = element_text(size = 12),
        axis.text.y = element_text(angle = 90))+
  
  labs(title = "", x = "", y = "")

Fig1

box <- data.frame(
  xmin = -68,
  xmax = -55.5,
  ymin = 41,
  ymax = 48
)

#context map
context <- ggplot() +

  #land
  geom_sf(data = north_america, color= "grey50", fill="grey60") +
  geom_rect(data = box, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            colour = "black",
            fill = "transparent",
            linewidth = 0.5) +

  #new scale for fill
  new_scale_fill() +

  theme_void()+

  coord_sf(xlim = c(-110, -11), ylim = c(84, 6.5), expand = FALSE)+

  theme(legend.position = "none",
        axis.text = element_blank(),
        panel.background = element_rect(fill = "grey85"),
        panel.border = element_rect(colour = "black", linewidth = 1),
        # Remove all background grid lines
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        axis.ticks = element_blank())+

  labs(title = "", x = "", y = "") 

#context

Figure1 <- 
  ggdraw() +
  draw_plot(Fig1) +
  draw_plot(context, x = 0.041, y = 0.68, width = .25, height = 0.3)

print(Figure1)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure1_stations", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Figure1, path = fig_folder, dpi = 400, height = 7, width = 8.5, units = 'in')

#----------------------------------------------

# Figure 3 - Seasonal Presence----

#add seasons and calculate seasonal presence by station
seasonal <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)))%>%
  mutate(season = case_when(
    month == "12" ~ "Winter",
    month == "1" ~ "Winter",
    month == "2" ~ "Winter",
    month == "3" ~ "Spring",
    month == "4" ~ "Spring",
    month == "5" ~ "Spring",
    month == "6" ~ "Summer",
    month == "7" ~ "Summer",
    month == "8" ~ "Summer",
    month == "9" ~ "Fall",
    month == "10" ~ "Fall",
    month == "11" ~ "Fall"
  ))%>%
  group_by(group, station, site_no, season)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()%>%
  left_join(stn_summary, by = c('station' = 'Code'))

season.order <- c("Spring", "Summer", "Fall", "Winter")
seasonal$season <- factor(seasonal$season, levels = season.order)

seasonal <- seasonal%>%
  # arrange data for mapping (so that smallest circles are plotted above larger ones)
  group_by(season) %>% 
  dplyr::arrange(desc(perc_days), .by_group = T) %>% 
  ungroup()
  
#dataframe for season labels
seasons <- data.frame(
  season = c('Spring', 'Summer', 'Fall', 'Winter'),
  label = c(' Spring\n(Mar-May)', ' Summer\n(Jun-Aug)', ' Fall\n(Sep-Nov)', ' Winter\n(Dec-Feb)')
)
seasons$season <- factor(seasons$season, levels = season.order)

Fig3 <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_gradientn(
    colours = c("white", "#ECF7FD", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
    values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
    na.value = "transparent",
    guide = "none"
  ) +
  
  #land
  geom_sf(data = north_america, color= NA, fill="grey60") +
  
  #presence
  
  new_scale_fill()+
  geom_point(data = seasonal, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5, alpha = 0.9)+
  
  facet_wrap(~season, ncol = 2, nrow = 2)+
  
  scale_size(name = '% Days',
             range = c(2, 9), #changes min and max size of points (make everything a bit bigger)
             limits = c(0, 100),
             breaks = c(0, 20, 40, 60, 80, 100))+
  
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#3C5129', '#3C5129'),
                       values = scales::rescale(c(0, 0.000001,100)),
                       limits = c(0, 100),
                       breaks = c(0, 20, 40, 60, 80, 100),
                       guide = 'legend') +
  theme_bw()+

  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  scale_x_continuous(breaks = seq(-68, -55, by = 4))+
  scale_colour_manual(values = "black")+
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  labs(title = "", x = "", y = "", size = "")+
  
  theme(axis.text.y = element_text(angle = 90),
        axis.text = element_text(size = 8),
    strip.background = element_blank(),
    legend.text = element_text(size = 10),
    strip.text = element_blank(),
    panel.spacing = unit(1, "lines") 
  ) +
  
  geom_text(data = seasons,
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4.3)

print(Fig3)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure3_seasonal_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Fig3, path = fig_folder, height = 6, width = 8, units = 'in', dpi = 400)

#-----------------------------------------

#Figure 4 - Heat Map/Tile Plot Weekly----

#calculate weekly presence by deployment
weekly <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)),
         week = week(rec_date))%>%
  mutate(week = case_when(
    week == 53 ~ 52,
    TRUE ~ week))%>%
  group_by(station, site_no, group, week)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()
  
#remove problematic partial weeks
partial <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)),
         week = week(rec_date))%>%
  mutate(week = case_when(
    week == 53 ~ 52,
    TRUE ~ week))%>%
  group_by(station, site_no, group, year, week)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()
# 
# #remove weeks with 5 or less recording days and presence > 0
# partial <- partial%>%
#   filter(!(r_days <= 5 & perc_days > 0))
# 
# #remove all weeks with less than 7 recording days
# partial <- partial%>%
#   filter(r_days > 6) 
# 
# weekly <- partial%>%
#   group_by(station, site_no, group, week)%>%
#   summarize(p_days = sum(p_days, na.rm = TRUE),
#             r_days = sum(r_days),
#             perc_days = p_days/r_days*100)%>%
#   ungroup()

weekly <- weekly%>%
  complete(
    nesting(station, site_no, group),
    week = 1:52)

#grouping order
group.order <- c('Western Slope',  'Eastern Slope','Western Shelf', 'Eastern Coast', 'Eastern Shelf', 'Cabot Strait')
rev.grp.order <- rev(group.order)

#apply orders
weekly$group <- factor(weekly$group, levels = rev.grp.order)
weekly$site_no <- factor(weekly$site_no, levels = rev(1:47))

#relabel groups
group.label <- c('Western Shelf' =  'Western\nShelf', 
                 'Western Slope' =  'Western\nSlope', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Eastern Shelf' = 'Eastern\nShelf',
                 'Eastern Coast' = 'Eastern\nCoast',
                 'Cabot Strait' = 'Cabot\nStrait')
weekly <- weekly%>%
  mutate(group = recode(group, !!!group.label))

#summary info
sum_weeks <- weekly%>%
  filter(!(is.na(p_days)))%>%
  group_by(week)%>%
  summarize(week_pres_sum = sum(p_days)) 
  
ht_weekly <- ggplot() +
  
  geom_tile(data = weekly, aes(x = factor(week), y = factor(site_no), fill = perc_days)) +
 
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  theme_bw() +
  
  scale_fill_gradientn(colours = c("#F4F9F1", "#AFD59A", "#243A18"), 
                       values = scales::rescale(c(0, 5, 100)),
                       limits = c(0, 100), 
                       na.value = "grey") +
  
  
  scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
                     labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
                                'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
  

  labs(x = "", y = "", fill = "% Days") +
  
  theme(
    strip.background = element_blank(), # Removes the gray box
    # Remove all background grid lines
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    
    #adjust legend position
    legend.position = "bottom",
    legend.text = element_text(size = 10),
    #adjust text size
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 11),
    strip.text.y = element_text(angle = 0,  # Makes text horizontal
                                face = "bold",
                                size = 12), 
    panel.spacing = unit(0.2, "lines")      # Adjusts gap between groups
  )


print(ht_weekly)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure4_", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = ht_weekly, path = fig_folder, height = 10, width = 8, units = 'in', dpi = 400)

#--------------------------------------------

# Figure 5 - Seasonal Sightings Map----

#load sightings data
wsdb_og <- read_csv(here('data','sightings', 'WSDB_Ba_Sightings.csv'))

#format coordinates
wsdb_og$LATITUDE <- as.numeric(wsdb_og$LATITUDE)
wsdb_og$LONGITUDE <- as.numeric(wsdb_og$LONGITUDE)

#format date
wsdb_og$WS_DATE <- as.POSIXct(wsdb_og$"WS_DATE", tz = "UTC", format = "%m/%d/%Y")

#create columns for year, month and day
wsdb <- wsdb_og%>%
  mutate(year=year(WS_DATE), month = month(WS_DATE), day = yday(WS_DATE)) #so we can check seasonality

#add column for seasons
wsdb <- wsdb%>%
  mutate(season = case_when(
    month == "12" ~ "Winter",
    month == "1" ~ "Winter",
    month == "2" ~ "Winter",
    month == "3" ~ "Spring",
    month == "4" ~ "Spring",
    month == "5" ~ "Spring",
    month == "6" ~ "Summer",
    month == "7" ~ "Summer",
    month == "8" ~ "Summer",
    month == "9" ~ "Fall",
    month == "10" ~ "Fall",
    month == "11" ~ "Fall"
  ))

#filter for sightings between 2015 and 2025, get rid of dead/stranding records
sightings <- wsdb%>%
  filter(year >= 2015 & year <= 2025)%>%
  filter(ANIMAL_CONDITION != 'DEAD' | is.na(ANIMAL_CONDITION))%>%
  filter(WS_ID != '429751')

#filter for sightings outside of study area
sightings <- sightings%>%
  filter(LATITUDE > 41 & LATITUDE < 48 & LONGITUDE > -68 & LONGITUDE < -55)

# sightings <- sightings%>%
#   filter(!IDREL_DESC %in% c('UNSURE/POSSIBLE','PROBABLE') | is.na(IDREL_DESC))
# 
# sightings <- sightings%>%
#   filter(IDREL_DESC != 'UNSURE/POSSIBLE'| is.na(IDREL_DESC))

# sightings <- sightings%>%
#   filter(IDREL_DESC == 'DEFINITE')

#apply order of facet plots (season order)
season.order <- c("Spring", "Summer", "Fall", "Winter")
sightings$season <- factor(sightings$season, levels = season.order)

#dataframe for season labels
seasons <- data.frame(
  season = c('Spring', 'Summer', 'Fall', 'Winter'),
  label = c(' Spring\n(Mar-May)', ' Summer\n(Jun-Aug)', ' Fall\n(Sep-Nov)', ' Winter\n(Dec-Feb)')
)

seasons$season <- factor(seasons$season, levels = season.order)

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

# #summarize data - Note: effort-based/MM survey records under "whalewatch"
# triptypes <- sightings%>%
#   group_by(TRIPTYPE)%>%
#   dplyr::summarise(count=n())
# 
# description <- sightings%>%
#   group_by(DESC)%>%
#   dplyr::summarise(count=n())
# 
# type <- sightings%>%
#   group_by(TYPE)%>%
#   dplyr::summarise(count=n())
# 
# types <- sightings%>%
#   group_by(TYPE, TRIPTYPE)%>%
#   dplyr::summarise(count=n())
# 
# certainty <- sightings%>%
#   group_by(IDREL_DESC)%>%
#   dplyr::summarise(count=n())

szn_sightings <- sightings%>%
  group_by(season)%>%
  dplyr::summarise(count=n())

sightings_seasonal <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  scale_fill_gradientn(
    colours = c("white", "#ECF7FD", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
    values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
    na.value = "transparent",
    guide = "none"
  ) +
  
  #land
  geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
  
  #sightings
  new_scale_fill()+
  
  geom_point(data = sightings, aes(x = LONGITUDE, y = LATITUDE),
             shape = 23, colour = "black", fill = "#4F7942", size = 1.8, alpha = 0.8)+
  
  #by season
  facet_wrap(~season, ncol = 2) +
  
  theme_bw()+
  
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  
  scale_x_continuous(breaks = seq(-68, -55, by = 4))+
  
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  labs(title = "", x = "", y = "")+
  
  theme(axis.text.y = element_text(angle = 90),
        axis.text = element_text(size = 8.5),
        strip.background = element_blank(),
        strip.text = element_blank(),
        panel.spacing = unit(1, "lines") 
  ) +
  
  geom_text(data = seasons,
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4.5)

print(sightings_seasonal)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure5_sightings", date_stamp, ".png")
fig_folder <- "Figures/"
ggsave(filename = fig_name, plot = sightings_seasonal, path = fig_folder, height = 7, width = 8, units = 'in', dpi = 400)

#------------------------------------------------

# Supplement Fig. 1 - Effort ----

#create dataframe with all dates of study timeframe
dates <- tibble(
  rec_date = seq(as.Date("2015-01-01"), as.Date("2025-12-31"), by = "day")
)

#list of stations
stns <- all_data %>%
  distinct(station, site_no, group)

#creates one line for every date for every station
station_dates <- stns%>%
  crossing(dates)

#combine all_data (already has one line per recording date per deployment)
daily_effort <- station_dates%>%
  left_join(all_data, by = c("station", "site_no", "group", "rec_date")) %>%
  mutate(rec_effort = ifelse(is.na(rec_effort), 0, 1))

daily_effort <- daily_effort %>%
  mutate(
    rec_date = as.Date(rec_date),
    rec_effort = as.factor(rec_effort),
    presence = as.factor(presence)
  )


#grouping order
group.order <- c('Western Slope',  'Eastern Slope','Western Shelf','Eastern Coast', 'Eastern Shelf',  'Cabot Strait')
rev.grp.order <- rev(group.order)

#apply orders
daily_effort$group <- factor(daily_effort$group, levels = rev.grp.order)
daily_effort$site_no <- factor(daily_effort$site_no, levels = rev(1:47))

#relabel groups
group.label <- c('Western Slope' =  'Western\nSlope', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Western Shelf' =  'Western\nShelf',
                 'Eastern Coast' = 'Eastern\nCoast',
                 'Eastern Shelf' = 'Eastern\nShelf',
                 'Cabot Strait' = 'Cabot\nStrait')
daily_effort <- daily_effort%>%
  mutate(group = recode(group, !!!group.label))

#create y axis label location
line_df <- daily_effort %>%
  distinct(group, site_no) %>%
  arrange(group, site_no) %>%
  group_by(group) %>%
  mutate(y = row_number() + 0.5) %>%
  filter(y < max(y))

effort <- ggplot() +
  
  geom_tile(data = daily_effort, aes(x = rec_date, y = site_no, fill = rec_effort)) +
  
  geom_hline(data = line_df,
             aes(yintercept = y),
             colour = "grey70",
             linewidth = 0.2) +
  
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  scale_fill_manual(
    values = c(
      "0" = scales::alpha("white", 0.9),
      "1" = "#5D8AA8"
    ),
    guide = "none"
  ) +
  scale_y_discrete(expand = c(0, 0))+
  scale_x_date(
    expand = c(0, 0),
    date_breaks = "1 year",
    date_labels = "%Y",
    date_minor_breaks = "6 months"
  ) +
  coord_cartesian(
    xlim = as.Date(c("2015-01-01", "2025-12-31"))
  )+
  
  labs(x = "", y = NULL) +
  
  theme_bw() +

  theme(
    strip.background = element_blank(),
    
    # remove horizontal grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # keep vertical yearly lines
    panel.grid.major.x = element_line(colour = "grey50", linewidth = 0.4),
    panel.grid.minor.x = element_line(colour = "grey60", linewidth = 0.3),
    
    #remove x axis ticks
    axis.ticks.x.top = element_blank(),
    #adjust text size
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 11),
    strip.text.y = element_text(angle = 0, face = "bold", size = 13),
    panel.spacing = unit(0.2, "lines")
  )


print(effort)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("SupFig1_Effort", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = effort, path = fig_folder, height = 11, width = 8, dpi = 400)

