#----------------------------------------

# Script Name: figures.R

# Purpose: Maps/figures of stations, and spatial/seasonal patterns for minke whale occurrence manuscript

# Author: N. Colbourne (based on scripts by J. Stanistreet)

# Date created: 2026-03

#----------------------------------------

# load packages
library(pacman)
p_load(tidyverse, here, ggnewscale, sf, ggrepel, cowplot)

#load data
all_data <- readRDS(here('data', 'processed', 'minke_all_data.RDS'))
depl_summary <- read.csv(here('data', 'processed', 'depl_summary.csv'))
stn_summary <- read.csv(here('data', 'processed', 'stn_summary.csv'))
sightings <- read.csv(here('data', 'processed', 'minke_sightings.csv'))

# load land areas shape file and format
north_america <- read_sf(here('shapes', 'north_america', 'north_america.shp')) %>%
  st_transform(crs = 4326) # converts coordinates of shapefile

# load bathymetry
bath <- readRDS(here('shapes', 'bathymetry.RDS'))

# load Gully MPA boundary
gully <- read_sf(here('shapes', 'Gully', 'Gully_UTM', 'Gully_MPAp.shp'))

#------------------------------------------

# Figure 1 - Stations Map----
# Show each site on a map coloured by region and offset labels of site numbers
# with inset location map

# set up desired order of groups
group.order <- c('Cabot Strait',
                 'Eastern Coast',
                 'Eastern Shelf',
                 'Eastern Slope',
                 'Western Shelf',
                 'Western Slope')

stn_summary$group <- factor(stn_summary$group, levels = group.order)

# colour pallette for regions/groups
group.pal <- c('Cabot Strait' = '#01295F',
               'Eastern Coast' = '#00D1E0',
               'Western Shelf' = '#BFA0CF',
               'Western Slope' = '#6C9E42',
               'Eastern Shelf' = '#F96E46',
               'Eastern Slope' = '#F8D93B')

# Figure 1 - map of sites
Fig1 <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  
  # bathymetry colour gradient to accentuate shallow areas
  scale_fill_gradientn(
    colours = c("#ECF7FD", "#DAF0FB", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
    values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
    na.value = "transparent"
  ) +
  
  # add land
  geom_sf(data = north_america, color= NA, fill="grey60") +
  
  # add Gully MPA boundary
  geom_sf(data = gully, colour = NA, fill = "red", alpha = 0.25) +
  
  # new scale for fill to colour site points by region
  new_scale_fill() +
  
  # add site points
  geom_point(data = stn_summary, aes(x = Longitude, y = Latitude, fill = group),
             colour = "black", shape = 21, stroke = 0.5, size = 4, alpha = 0.8)+
  
  # add site number labels
  geom_text_repel(data = stn_summary, aes(x = Longitude, y = Latitude, label = site_no),
                  box.padding = 0.2, point.padding = 0.2, size = 3.6)+
  
  coord_sf(expand = FALSE) +
  
  theme_bw()+
  
  # Latitude scale labels
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  
  # Longitude scale labels
  scale_x_continuous(breaks = seq(-70, -55, by = 2))+
  
  # set extent of coordinates for map
  coord_sf(xlim = c(-68, -55.5), ylim = c(41, 48), expand = FALSE)+
  
  # add pallette for regions/groups
  scale_fill_manual(values = group.pal) +
  
  # remove legend of coloured points, format axis text
  theme(legend.position = "none",
        axis.text = element_text(size = 12),
        axis.text.y = element_text(angle = 90))+
  
  # remove axis labels
  labs(title = "", x = "", y = "")

# Add an inset context/location map
# Create boundaries of Fig 1 map to draw a box around it in the inset map
box <- data.frame(
  xmin = -68,
  xmax = -55.5,
  ymin = 41,
  ymax = 48
)

# create inset context map
context <- ggplot() +

  # add land
  geom_sf(data = north_america, color= "grey50", fill="grey60") +
  
  # add black box around coordinates of the map in Fig 1
  geom_rect(data = box, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            colour = "black",
            fill = "transparent",
            linewidth = 0.5) +

  # new scale for fill
  new_scale_fill() +

  theme_void()+
  
  # set coordinate extent for the context map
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

# add context map to Fig1
Figure1 <- 
  ggdraw() +
  
  draw_plot(Fig1) +
  
  # set position of context map on Fig1 map
  draw_plot(context, x = 0.041, y = 0.68, width = .25, height = 0.3)

# view Fig1
# print(Figure1)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure1_stations", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Figure1, path = fig_folder, dpi = 400, height = 7, width = 8.5, units = 'in')

#----------------------------------------------

# Figure 3 - Seasonal Presence----

#add seasons based on month and calculate seasonal presence by station (perc_days) by summing presence days and recording days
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
  ungroup()

# add Latitude and Longitude of each site to seasonal for mapping
seasonal <- seasonal%>%
  left_join(stn_summary %>% select(station, Latitude, Longitude), by = 'station')

# specify season order for mapping
season.order <- c("Spring", "Summer", "Fall", "Winter")
seasonal$season <- factor(seasonal$season, levels = season.order)

# arrange data for mapping (so that smallest circles are plotted above larger ones)
seasonal <- seasonal%>%
  group_by(season) %>% 
  dplyr::arrange(desc(perc_days), .by_group = T) %>% 
  ungroup()
  
# specify season labels for each facet of Fig 3
seasons <- data.frame(
  season = c('Spring', 'Summer', 'Fall', 'Winter'),
  label = c(' Spring\n(Mar-May)', ' Summer\n(Jun-Aug)', ' Fall\n(Sep-Nov)', ' Winter\n(Dec-Feb)')
)

# apply same season order to labels
seasons$season <- factor(seasons$season, levels = season.order)

# Create seasonal presence map faceted by season
Fig3 <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  
  # bathymetry colour gradient to accentuate shallow areas
  scale_fill_gradientn(
    colours = c("white", "#ECF7FD", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
    values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
    na.value = "transparent",
    guide = "none"
  ) +
  
  # add land
  geom_sf(data = north_america, color= NA, fill="grey60") +
  
  # new scale for fill to colour site points by region
  new_scale_fill() +

  # add site points and size by perc_days
  geom_point(data = seasonal, aes(x = Longitude, y = Latitude, size = perc_days, fill = perc_days),
             colour = "black", shape = 21, stroke = 0.5, alpha = 0.9)+
  
  # use facet_wrap to create a separate plot for each season
  facet_wrap(~season, ncol = 2, nrow = 2)+
  
  # specify scale for size of points for perc_days
  scale_size(name = '% Days',
             range = c(2, 9), #changes min and max size of points (make everything a bit bigger)
             limits = c(0, 100),
             breaks = c(0, 20, 40, 60, 80, 100))+ 
  
  # specify the fill colour so that sites/points with 0% in a given season are white and anything >0% is green
  scale_fill_gradientn(name = '% Days',
                       colours = c('white', '#3C5129', '#3C5129'),
                       values = scales::rescale(c(0, 0.000001,100)),
                       limits = c(0, 100),
                       breaks = c(0, 20, 40, 60, 80, 100),
                       guide = 'legend') +
  
  theme_bw()+

  # Latitude axis labels
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  
  #Longitude axis labels
  scale_x_continuous(breaks = seq(-68, -55, by = 4))+
  
  # set extent of coordinates for map
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  # remove axes and figure titles
  labs(title = "", x = "", y = "", size = "")+
  
  # format axes and legend text, format figure appearance
  theme(axis.text.y = element_text(angle = 90),
        axis.text = element_text(size = 8),
    strip.background = element_blank(),
    legend.text = element_text(size = 10),
    strip.text = element_blank(),
    panel.spacing = unit(1, "lines") 
  ) +
  
  # add season labels to top left of each facet plot
  geom_text(data = seasons,
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4.3)

# print(Fig3)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure3_seasonal_presence", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Fig3, path = fig_folder, height = 6, width = 8, units = 'in', dpi = 400)

#-----------------------------------------

#Figure 4 - Heat Map/Tile Plot Weekly----

#calculate weekly presence by site
weekly <- all_data%>%
  mutate(month = month(rec_date),
         year = as_factor(year(rec_date)),
         week = week(rec_date))%>%
  mutate(week = case_when(
    week == 53 ~ 52, # combine days that land in "week 53" with week 52
    TRUE ~ week))%>%
  group_by(station, site_no, group, week)%>%
  summarize(p_days = sum(presence, na.rm = TRUE),
            r_days = sum(rec_effort),
            perc_days = p_days/r_days*100)%>%
  ungroup()

# add missing weeks per site (weeks with no recording effort at a given site)
weekly <- weekly%>%
  complete(
    nesting(station, site_no, group),
    week = 1:52)

# specify group order for figure
group.order <- c('Western Slope',  'Eastern Slope','Western Shelf', 'Eastern Coast', 'Eastern Shelf', 'Cabot Strait')

# reverse order
rev.grp.order <- rev(group.order) # Cabot Strait at top > Western Slope at bottom

# apply group order
weekly$group <- factor(weekly$group, levels = rev.grp.order)

# specify order of site numbers for figure (1 to 47 from top to bottom) to match group order
weekly$site_no <- factor(weekly$site_no, levels = rev(1:47))

# relabel groups to split onto two lines
group.label <- c('Western Shelf' =  'Western\nShelf', 
                 'Western Slope' =  'Western\nSlope', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Eastern Shelf' = 'Eastern\nShelf',
                 'Eastern Coast' = 'Eastern\nCoast',
                 'Cabot Strait' = 'Cabot\nStrait')
weekly <- weekly%>%
  mutate(group = recode(group, !!!group.label))

# Create tile plot/heat map showing weekly percent days by station with groupings by region
Fig4 <- ggplot() +
  
  geom_tile(data = weekly, aes(x = factor(week), y = factor(site_no), fill = perc_days)) +
 
  # facet plot by group/regions
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  theme_bw() +
  
  # set fill gradient scale colours
  scale_fill_gradientn(colours = c("#F4F9F1", "#AFD59A", "#243A18"), 
                       values = scales::rescale(c(0, 5, 100)),
                       limits = c(0, 100), 
                       na.value = "grey") + # adds grey shading to weeks with no recording effort at a given site
  
  # replace week number axis labels with corresponding months
  scale_x_discrete(breaks = c(1, 5, 9, 13, 18, 22, 26, 31, 35, 40, 44, 48),
                     labels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
                                'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))+
  
  # remove axis labels and set legend title
  labs(x = "", y = "", fill = "% Days") +
  
  theme(
    strip.background = element_blank(), # Removes the gray box
    
    # Remove all background grid lines
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    
    legend.position = "bottom",  # adjust legend position
    
    #adjust text size
    legend.text = element_text(size = 10),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 11),
    strip.text.y = element_text(angle = 0,  # Makes facet (group) labels horizontal
                                face = "bold",
                                size = 12), 
    panel.spacing = unit(0.2, "lines")      # Adjusts gap between groups
  )

# print(Fig4)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure4_weekly", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = Fig4, path = fig_folder, height = 10, width = 8, units = 'in', dpi = 400)

#--------------------------------------------

# Figure 5 - Seasonal Sightings Map----

# add column for seasons to sightings dataframe
sightings <- sightings%>%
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

# apply order of facet plots (season order)
season.order <- c("Spring", "Summer", "Fall", "Winter")
sightings$season <- factor(sightings$season, levels = season.order)

# create dataframe for season labels
seasons <- data.frame(
  season = c('Spring', 'Summer', 'Fall', 'Winter'),
  label = c(' Spring\n(Mar-May)', ' Summer\n(Jun-Aug)', ' Fall\n(Sep-Nov)', ' Winter\n(Dec-Feb)') # put labels on two lines
)

# apply season order to labels
seasons$season <- factor(seasons$season, levels = season.order)

Fig5 <- ggplot() +
  
  # add bathymetry
  geom_raster(data=bath, aes(x=x, y=y, fill=z)) +
  
  # bathymetry colour gradient to accentuate shallow areas
  scale_fill_gradientn(
    colours = c("white", "#ECF7FD", "#8ECEF5", "#55B5F1", "#1293E2", "#083D5E"),
    values = scales::rescale(c(-2000, -2600, -2800, -3200, -3700,  -5000)),
    na.value = "transparent",
    guide = "none"
  ) +
  
  # add land
  geom_sf(data = north_america, color= "darkgrey", fill="darkgrey") +
  
  # new scale for fill to colour site points by region
  new_scale_fill()+
  
  # add sightings as points to map
  geom_point(data = sightings, aes(x = LONGITUDE, y = LATITUDE),
             shape = 23, colour = "black", fill = "#4F7942", size = 1.8, alpha = 0.8)+
  
  # use facet_wrap to create a separate plot for each season
  facet_wrap(~season, ncol = 2) +
  
  theme_bw()+
  
  # Latitude axis labels
  scale_y_continuous(breaks = seq(40,50, by = 2)) +
  
  # Longitude axis labels
  scale_x_continuous(breaks = seq(-68, -55, by = 4))+
  
  # set extent of coordinates for map
  coord_sf(xlim = c(-68, -55.5), ylim = c(48, 41), expand = FALSE)+
  
  # remove axis labels and title
  labs(title = "", x = "", y = "")+
  
  # format text and figure appearance
  theme(axis.text.y = element_text(angle = 90),
        axis.text = element_text(size = 8.5),
        strip.background = element_blank(),
        strip.text = element_blank(),
        panel.spacing = unit(1, "lines") 
  ) +
  
  # add formatted season labels in top left of each facet
  geom_text(data = seasons,
            aes(x = -Inf, y = Inf, label = label),
            hjust = -0.1, vjust = 1.5, colour = "black", size = 4.5)

# print(Fig5)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("Figure5_sightings", date_stamp, ".png")
fig_folder <- "Figures/"
ggsave(filename = fig_name, plot = Fig5, path = fig_folder, height = 7, width = 8, units = 'in', dpi = 400)

#------------------------------------------------

# Supplement Fig. 1 - Effort ----

# create data frame with all dates of study time frame
dates <- tibble(
  rec_date = seq(as.Date("2015-01-01"), as.Date("2025-12-31"), by = "day")
)

# list of stations with site numbers and group for figure
stns <- all_data %>%
  distinct(station, site_no, group)

# create one line for every date (from 2015-01-01 to 2025-12-31) for every station
station_dates <- stns%>%
  crossing(dates)

# combine all_data with station_dates to add recording effort info
daily_effort <- station_dates%>%
  left_join(all_data, by = c("station", "site_no", "group", "rec_date")) %>%
  
  # if recording effort is missing (is NA) from 'all_data' for a given date/site in 'station_dates'
  # then 'rec_effort' will be filled with 0 for that date at that site
  mutate(rec_effort = ifelse(is.na(rec_effort), 0, 1))

# convert columns to desired variable type
daily_effort <- daily_effort %>%
  mutate(
    rec_date = as.Date(rec_date),
    rec_effort = as.factor(rec_effort),
    presence = as.factor(presence)
  )

# specify group order for figure
group.order <- c('Western Slope',  'Eastern Slope','Western Shelf','Eastern Coast', 'Eastern Shelf',  'Cabot Strait')
rev.grp.order <- rev(group.order)

# apply group order
daily_effort$group <- factor(daily_effort$group, levels = rev.grp.order)

# specify order of site numbers for figure (1 to 47 from top to bottom) to match group order
daily_effort$site_no <- factor(daily_effort$site_no, levels = rev(1:47))

# relabel groups to put region names on two lines
group.label <- c('Western Slope' =  'Western\nSlope', 
                 'Eastern Slope' = 'Eastern\nSlope', 
                 'Western Shelf' =  'Western\nShelf',
                 'Eastern Coast' = 'Eastern\nCoast',
                 'Eastern Shelf' = 'Eastern\nShelf',
                 'Cabot Strait' = 'Cabot\nStrait')
daily_effort <- daily_effort%>%
  mutate(group = recode(group, !!!group.label))

# create y axis label location (to put in middle of tile for figure)
line_df <- daily_effort %>%
  distinct(group, site_no) %>%
  arrange(group, site_no) %>%
  group_by(group) %>%
  mutate(y = row_number() + 0.5) # assigns sequential numbers as a new variable (y) within each group + 0.5

# Create tile plot showing periods of recording effort for each site between 2015 and 2025
FigS1 <- ggplot() +
  
  # add periods of recording effort for each site (adds a tile for every date where rec_effort = 1 for each site)
  geom_tile(data = daily_effort, aes(x = rec_date, y = site_no, fill = rec_effort)) +
  
  # add grey horizontal lines in between sites using line_df created above
  geom_hline(data = line_df,
             aes(yintercept = y),
             colour = "grey70",
             linewidth = 0.2) +
  
  # facet by group/regions
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  
  # specify colours for when rec_effort = 0 (white) and rec_effort = 1 (blue)
  scale_fill_manual(
    values = c(
      "0" = scales::alpha("white", 0.9), # alpha = 0.9 to see vertical lines through figure to assist with easily reading x axis
      "1" = "#5D8AA8"
    ),
    guide = "none"
  ) +
  
  # remove added space at bottom and top of each facet plot
  scale_y_discrete(expand = c(0, 0))+
  
  # format x axis
  scale_x_date(
    expand = c(0, 0), # removes added space outside of specified date range
    date_breaks = "1 year", # specifies x axis labels
    date_labels = "%Y", # format of year labels
    date_minor_breaks = "6 months" # vertical line spacing
  ) +
  coord_cartesian(
    xlim = as.Date(c("2015-01-01", "2025-12-31")) # sets x axis limits
  )+
  
  labs(x = "", y = NULL) +
  
  theme_bw() +

  theme(
    strip.background = element_blank(), # removes background of facet plot labels
    
    # remove horizontal grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # format and keep vertical yearly lines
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

# print(FigS1)

date_stamp <- format(Sys.Date(), "%Y-%m-%d")
fig_name <- paste0("SupFig1_Effort", date_stamp, ".png")
fig_folder <- "figures/"
ggsave(filename = fig_name, plot = FigS1, path = fig_folder, height = 11, width = 8, dpi = 400)

