## Data Viz

### Data wrangling
library(readr)
library(here)      ### for robust relative file paths
library(dplyr)
library(tidyr)
library(forcats)   ### tools for working with factors (e.g., reordering)
library(janitor)   ### clean column names

### Visualization
library(ggplot2)

### Interactive output
library(plotly)
library(DT)
library(leaflet)

# read in data from the data directory after manually downloading data 
delta_visits_raw <- read_csv(here("Socioecological_monitoring_data.csv"))

### Check out column names
colnames(delta_visits_raw)

### Peek at each column and class
glimpse(delta_visits_raw)

### From when to when
range(delta_visits_raw$Date)

### Which time of day?
unique(delta_visits_raw$Time_of_Day)

colnames(delta_visits_raw)[1:6]

delta_visits <- delta_visits_raw %>%
  janitor::clean_names()

colnames(delta_visits)[1:6]

visits_long <- delta_visits %>%
  tidyr::pivot_longer(
    cols = c(sm_boat, med_boat, lrg_boat, bank_angler, scientist, cars),
    names_to = "visitor_type",
    values_to = "quantity"
  ) %>%
  ### shorten the long name:
  dplyr::rename(restore_loc = eco_restore_approximate_location) %>%
  ### drop the notes column:
  dplyr::select(-notes)

glimpse(visits_long)

daily_visits_loc <- visits_long %>%
    dplyr::group_by(restore_loc, date, visitor_type) %>% 
    dplyr::summarize(daily_visits = sum(quantity), .groups = 'drop')
    
glimpse(daily_visits_loc)

## Make some plots

#Data and mapping defined in ggplot() function:

ggplot(data = daily_visits_loc,
       mapping = aes(x = restore_loc, y = daily_visits)) +
  geom_col() + 
  labs(title = 'Plot title')

ggplot(data = daily_visits_loc,
       aes(x = restore_loc, y = daily_visits)) +
    geom_col()


# Data defined in ggplot() function; mapping defined in geom_*():

ggplot(data = daily_visits_loc) +
    geom_col(aes(x = restore_loc, 
                 y = daily_visits))

#Data and mapping both defined in geom_*()

ggplot() +
    geom_col(data = daily_visits_loc,
             aes(x = restore_loc, y = daily_visits))

#Data and mapping both defined in geom_*(), 
# but with x and y flipped. Why might you prefer this?

ggplot() +
    geom_col(data = daily_visits_loc,
             aes(y = restore_loc, x = daily_visits))


daily_boats_filtered <- daily_visits_loc %>%
    filter(daily_visits < 30,
           visitor_type %in% c("sm_boat", "med_boat", "lrg_boat"))

daily_visits_loc %>%
    filter(daily_visits < 30,
           visitor_type %in% c("sm_boat", "med_boat", "lrg_boat")) %>%
    ggplot(aes(x = visitor_type, y = daily_visits)) +
    geom_boxplot()

#boxplot example
ggplot(data = daily_boats_filtered, 
       aes(x = visitor_type, y = daily_visits)) +
    geom_boxplot()

#violin plot example
ggplot(data = daily_boats_filtered, 
       aes(x = daily_visits, y = visitor_type)) +
    geom_violin()

#jitter example
ggplot(data = daily_boats_filtered, 
       aes(x = daily_visits, y = visitor_type)) +
    geom_boxplot() +
    geom_jitter(height = .1)

#scatterplot example
ggplot(data = daily_boats_filtered, 
       aes(x = date, y = daily_visits)) +
    geom_point(aes(color = visitor_type))


#To our basic bar chart, let’s clean it up using some of the above ideas, and some new ones:

#Map fill to track the visitor_type
# flip the axes so location labels are readable
# add informative labels
# apply a clean theme
ggplot(data = daily_visits_loc,
       aes(y = restore_loc, x = daily_visits, fill = visitor_type)) +
  geom_col() +
  labs(x = "Number of Visits",
       y = "Restoration Location",
       fill = "Visitor Type",
       title = "Total Visits to Delta Restoration Areas by Visitor Type",
       subtitle = "Sum of all visits July 2017 - March 2018") +
  scale_x_continuous(breaks = seq(0, 120, 20), expand = c(0, 0)) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.ticks.y = element_blank()
  )

daily_visits_totals <- daily_visits_loc %>%
  group_by(restore_loc) %>%
  mutate(total = sum(daily_visits)) %>%
  ungroup() %>%
  mutate(restore_loc = fct_reorder(restore_loc, desc(total)))

unique(daily_visits_totals$restore_loc)

facet_plot <- ggplot(data = daily_visits_totals,
       aes(x = visitor_type, y = daily_visits,
           fill = visitor_type)) +
    geom_col() +
    facet_wrap(~restore_loc,
               scales = "free_y",
               ncol   = 5,
               nrow   = 2) +
    scale_fill_viridis_d() +
    labs(x        = "Type of visitor",
         y        = "Number of Visits",
         title    = "Total Number of Visits to Delta Restoration Areas",
         subtitle = "Sum of all visits during study period") +
    theme_bw() +
    theme(legend.position = "bottom",
          axis.ticks.x    = element_blank(),
          axis.text.x     = element_blank())

facet_plot

#interactive plot

ggplotly(facet_plot, tooltip = c('x', 'y'))


