library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(leaflet)
library(shinyWidgets)
library(tidyr)
library(scales)

options(timeout = 2)

# --- THE STAR SCHEMA ENGINE ---
process_raw_to_star_schema <- function(new_raw_data) {
  
  # 1. Missions (Fact Table)
  new_missions <- new_raw_data %>%
    select(
      Launch_id = id,
      Mission_name = name,
      Launch_date = net,
      Status = status.name,
      Agency_id = launch_service_provider.id,
      Rocket_id = rocket.configuration.id,
      Pad_Id = pad.id,
      Orbit = matches("mission.orbit.name") %>% first()
    ) %>%
    mutate(
      Launch_date = as.Date(Launch_date),
      Year = format(Launch_date, "%Y"),
      Success_binary = ifelse(Status == "Launch Successful", 1, 0)
    )
  
  # Update and Save
  if(file.exists("missions_df.rds")) {
    missions <- readRDS("missions_df.rds")
    missions <- bind_rows(missions, new_missions) %>% distinct(Launch_id, .keep_all = TRUE)
  } else { missions <- new_missions }
  saveRDS(missions, "missions_df.rds")
  
  # 2. Agencies (Dimension)
  new_agencies <- new_raw_data %>%
    select(
      Agency_id = launch_service_provider.id,
      Agency_name = launch_service_provider.name,
      Type = matches("launch_service_provider.type") %>% first()
    ) %>% distinct()
  
  if(file.exists("agencies_df.rds")) {
    agencies <- readRDS("agencies_df.rds")
    agencies <- bind_rows(agencies, new_agencies) %>% distinct(Agency_id, .keep_all = TRUE)
  } else { agencies <- new_agencies }
  saveRDS(agencies, "agencies_df.rds")
  
  return(TRUE)
}

# Initial processing call for the first 1500 rows
if(file.exists("master_raw.rds") && !file.exists("missions_df.rds")) {
  raw <- readRDS("master_raw.rds")
  process_raw_to_star_schema(raw)
}








# 1. LOAD DATA FROM FILES TO ENVIRONMENT
missions <- readRDS("missions_df.rds")
agencies <- readRDS("agencies_df.rds")
rockets  <- readRDS("rockets_df.rds")
pads     <- readRDS("pads_df.rds")

# 2. DATA JOIN (The "Secret Sauce")
# We join them once here so the server has a 'Master' view
full_data <- missions %>%
  left_join(agencies, by = "Agency_id") %>%
  left_join(rockets, by = c("Rocket_id" = "Rockets_id")) %>%
  left_join(pads, by = c("Pad_Id" = "Pads_id"))

# 3. FILTER CHOICES
# This creates the list for your NASA vs ISRO dropdown
agency_list <- sort(unique(full_data$Agency_name))



# Institutional Metadata for Major Agencies
agency_metadata <- data.frame(
  Agency_name = c("Indian Space Research Organization", 
                  "National Aeronautics and Space Administration", 
                  "Roscosmos", 
                  "European Space Agency", 
                  "China National Space Administration"),
  Est_Year = c("1969", "1958", "1992", "1975", "1993"),
  Budget = c("~$1.6 Billion", "$24.9 Billion", "~$2.8 Billion", "~$9.7 Billion", "~$18.1 Billion"),
  Head = c("V. Narayanan", "Jared Isaacman", "Dmitry Bakanov", "Josef Aschbacher", "Zhang Kejian"),
  Type = c("Government", "Government", "State Corp", "Intergovernmental", "Government"),
  Spaceport = c("Satish Dhawan (SHAR)", "Kennedy Space Center", "Baikonur Cosmodrome", "Guiana Space Centre", "Jiuquan Center"),
  stringsAsFactors = FALSE
)


# LOGO PNG # 

agency_to_logo <- c(
  "National Aeronautics and Space Administration" = "nasa.png",
  "Indian Space Research Organization" = "isro.png",
  "SpaceX" = "spacex.png"
)