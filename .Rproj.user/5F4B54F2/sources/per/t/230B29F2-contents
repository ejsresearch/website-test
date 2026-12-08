library(readxl)
library(tidyverse)
library(tigris)
library(sf)
library(leaflet)
library(htmlwidgets)
library(htmltools)
library(jsonlite)
library(ggplot2)
library(viridis)


# Election Results --------------------------------------------------------

results =  read.csv("data/tn_county_results_2008_2024.csv")


# Voter Turnout -----------------------------------------------------------

options(tigris_use_cache = TRUE)
# 1. Load & transform county geometries to WGS84
tn_counties <- counties(state = "TN", cb = TRUE) %>%
  st_transform(4326) %>%
  transmute(County = NAME, geometry)

# 2. Load turnout data and create unique group keys
turnout <- read_xlsx("data/TN Voter Turnout.xlsx", sheet = 1) %>%
  mutate(
    `Election Date` = as.character(`Election Date`),
    `Election Type` = as.character(`Election Type`),
    Group_ID = paste(`Election Type`, `Election Date`, sep = "|||")
  ) %>%
  left_join(tn_counties, by = "County") %>%
  st_as_sf()


state_percentage <- read_xlsx("data/TN Voter Turnout.xlsx", sheet = 1) %>%
  mutate(
    `Election Date` = as.character(`Election Date`),
    `Election Type` = as.character(`Election Type`)
  ) %>%
  group_by(`Election Date`,`Election Type`) %>%
  mutate(
    `State Turnout` = sum(`Votes Cast`,na.rm=T)/sum(`Registered Voters`,na.rm=T),
    `State Early & Absentee Voter Turnout` = (sum(`Early Voters`,na.rm=T) + sum(`Absentee Voters`,na.rm=T))/sum(`Registered Voters`,na.rm=T),
    `Min Turnout` = min(`Voter Turnout`,na.rm=T),
    `Max Turnout` = max(`Voter Turnout`, na.rm=T),
    `Early & Absentee Min`= min(`% Early & Absentee`,na.rm=T),
    `Early % Absentee Max`= max(`% Early & Absentee`,na.rm=T)
  ) %>%
  ungroup() 

test_data = state_percentage %>%
  filter(County == "Rutherford") %>%
  filter(`Election Type` == "General") %>%
  ungroup()


ggplot(test_data, aes(x = `Election Date`)) +
  # 1. Add the shaded min/max ribbon in the background
  geom_ribbon(
    aes(ymin = `Min Turnout`, ymax = `Max Turnout`, fill = "Turnout Range", group = 1),
    alpha = 0.15 # Controls transparency (0 = invisible, 1 = solid)
  ) +
  # 2. Create lines & points on top of the ribbon
  geom_line(aes(y = `State Turnout`, color = "TN", group = 1), linewidth = 0.5) +
  geom_line(aes(y = `Voter Turnout`, color = "County", group = 1), linewidth = 0.5) +
  geom_point(aes(y = `State Turnout`, color = "TN"), size = 1.5) +
  geom_point(aes(y = `Voter Turnout`, color = "County"), size = 1.5) +
  # 3. Adjust axis to display from 0% to 100%
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  coord_cartesian(ylim = c(0, 1)) +
  # 4. Colors, fills, and titles
  scale_color_viridis(discrete = TRUE, name = NULL) +
  scale_fill_manual(values = c("Turnout Range" = "yellow"), name = NULL) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  ggtitle("Tennessee State and County Voter Turnout") +
  ylab("Voter Turnout Percent")


early_data = read_xlsx("data/TN Voter Turnout.xlsx", sheet = 1) %>%
  mutate(
    `Election Date` = as.character(`Election Date`),
    `Election Type` = as.character(`Election Type`)
  ) %>%
  group_by(`Election Date`,`Election Type`,County) %>%
  mutate(
    county_early = (sum(`Early Voters`,na.rm=T) + sum(`Absentee Voters`,na.rm=T))/sum(`Registered Voters`,na.rm=T)
  ) %>%
  ungroup() %>%
  group_by(`Election Date`,`Election Type`) %>%
  mutate(
    `State Early & Absentee Voter Turnout` = (sum(`Early Voters`,na.rm=T) + sum(`Absentee Voters`,na.rm=T))/sum(`Registered Voters`,na.rm=T),
    `Early Min`= min(county_early,na.rm=T),
    `Early Max`= max(county_early,na.rm=T)
  ) %>%
  ungroup() %>%
  filter(
    County == 'Rutherford',
    `Election Type` == 'General'
  )

ggplot(early_data, aes(x = `Election Date`)) +
  # 1. Add the shaded min/max ribbon in the background
  geom_ribbon(
    aes(ymin = `Early Min`, ymax = `Early Max`, fill = "Turnout Range", group = 1),
    alpha = 0.15 # Controls transparency (0 = invisible, 1 = solid)
  ) +
  # 2. Create lines & points on top of the ribbon
  geom_line(aes(y = `State Early & Absentee Voter Turnout`, color = "TN", group = 1), linewidth = 0.5) +
  geom_line(aes(y = county_early, color = "County", group = 1), linewidth = 0.5) +
  geom_point(aes(y = `State Early & Absentee Voter Turnout`, color = "TN"), size = 1.5) +
  geom_point(aes(y = county_early, color = "County"), size = 1.5) +
  # 3. Adjust axis to display from 0% to 100%
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  coord_cartesian(ylim = c(0, 1)) +
  # 4. Colors, fills, and titles
  scale_color_viridis(discrete = TRUE, name = NULL) +
  scale_fill_manual(values = c("Turnout Range" = "darkturquoise"), name = NULL) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  ggtitle("Tennessee State and County Early & Absentee Voter Turnout") +
  ylab("Early & Absentee Turnout")

wide_data = read_xlsx("data/TN Voter Turnout.xlsx", sheet = 1) %>%
  mutate(
    `Election Date` = as.character(`Election Date`),
    `Election Type` = as.character(`Election Type`)
  )
