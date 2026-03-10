# ====================================================================
# COSMOS ARCHIVE — global.R
# Loads libraries, processes star schema, joins data for server use
# ====================================================================

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(leaflet)
library(shinyWidgets)
library(tidyr)
library(scales)
library(DT)
library(httr2)
library(ggplot2)

# Per-request timeouts are set on ISS calls in server.R via httr2.
# Do NOT set options(timeout) globally — it breaks plotly/leaflet tiles.

# --------------------------------------------------------------------
# PLOTLY THEME — applied globally to all plots
# --------------------------------------------------------------------
cosmos_plotly_layout <- function(fig) {
  # Only sets background + font + legend styling.
  # Does NOT touch xaxis/yaxis — ggplotly builds those and overriding
  # them here can wipe out axes or data traces silently.
  fig %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font   = list(color = "#7a9bbf", size = 11),
      legend = list(
        bgcolor     = "rgba(5,8,16,0.7)",
        bordercolor = "rgba(0,200,255,0.15)",
        borderwidth = 1,
        font        = list(color = "#7a9bbf", size = 10)
      )
    ) %>%
    config(displayModeBar = FALSE)
}

# Color palette for agencies
AGENCY_COLORS <- c("#00c8ff", "#e040fb", "#ffd166", "#06d6a0", "#ff6b6b")

get_agency_color <- function(agencies) {
  cols <- AGENCY_COLORS[seq_along(agencies)]
  setNames(cols, agencies)
}

# --------------------------------------------------------------------
# STAR SCHEMA ENGINE
# --------------------------------------------------------------------
process_raw_to_star_schema <- function(new_raw_data) {
  
  new_missions <- new_raw_data %>%
    select(
      Launch_id   = id,
      Mission_name = name,
      Launch_date  = net,
      Status       = status.name,
      Agency_id    = launch_service_provider.id,
      Rocket_id    = rocket.configuration.id,
      Pad_Id       = pad.id,
      Orbit        = matches("mission.orbit.name") %>% first()
    ) %>%
    mutate(
      Launch_date    = as.Date(Launch_date),
      Year           = as.integer(format(Launch_date, "%Y")),
      Month          = as.integer(format(Launch_date, "%m")),
      Success_binary = ifelse(grepl("Success", Status, ignore.case = TRUE), 1L, 0L)
    )
  
  if (file.exists("missions_df.rds")) {
    missions <- readRDS("missions_df.rds")
    missions <- bind_rows(missions, new_missions) %>% distinct(Launch_id, .keep_all = TRUE)
  } else {
    missions <- new_missions
  }
  saveRDS(missions, "missions_df.rds")
  
  new_agencies <- new_raw_data %>%
    select(
      Agency_id   = launch_service_provider.id,
      Agency_name = launch_service_provider.name,
      Type        = matches("launch_service_provider.type") %>% first()
    ) %>%
    distinct()
  
  if (file.exists("agencies_df.rds")) {
    agencies <- readRDS("agencies_df.rds")
    agencies <- bind_rows(agencies, new_agencies) %>% distinct(Agency_id, .keep_all = TRUE)
  } else {
    agencies <- new_agencies
  }
  saveRDS(agencies, "agencies_df.rds")
  
  invisible(TRUE)
}

if (file.exists("master_raw.rds") && !file.exists("missions_df.rds")) {
  raw <- readRDS("master_raw.rds")
  process_raw_to_star_schema(raw)
}

# --------------------------------------------------------------------
# LOAD & JOIN DATA
# --------------------------------------------------------------------
missions <- readRDS("missions_df.rds")
agencies <- readRDS("agencies_df.rds")
rockets  <- readRDS("rockets_df.rds")
pads     <- readRDS("pads_df.rds")

full_data <- missions %>%
  left_join(agencies, by = "Agency_id") %>%
  left_join(rockets,  by = c("Rocket_id" = "Rockets_id")) %>%
  left_join(pads,     by = c("Pad_Id"    = "Pads_id"))

# ── Defensive column repair ──────────────────────────────────────────
# Your existing RDS files (built before the rewrite) may be missing
# Month and Success_binary, and Year may be character. Fix all of that
# here so the server never hits a missing-column error.
full_data <- full_data %>%
  mutate(
    # Year: original code stored as character via format(); coerce to int
    Year           = as.integer(Year),
    # Month: never existed in old RDS; derive from Launch_date
    Month          = as.integer(format(as.Date(Launch_date), "%m")),
    # Success_binary: may be missing in old missions_df.rds
    Success_binary = ifelse(grepl("Success", Status, ignore.case = TRUE), 1L, 0L)
  )

# Pre-compute agency list for dropdowns
agency_list <- sort(unique(full_data$Agency_name))

# Diagnostic on load
message(sprintf("[Cosmos Global] full_data: %d rows, %d agencies, Year range: %d-%d",
                nrow(full_data),
                n_distinct(full_data$Agency_name, na.rm = TRUE),
                min(full_data$Year, na.rm = TRUE),
                max(full_data$Year, na.rm = TRUE)
))

# --------------------------------------------------------------------
# INSTITUTIONAL METADATA
# --------------------------------------------------------------------
agency_metadata <- data.frame(
  Agency_name = c(
    "Indian Space Research Organization",
    "National Aeronautics and Space Administration",
    "Roscosmos",
    "European Space Agency",
    "China National Space Administration",
    "SpaceX"
  ),
  Est_Year  = c("1969", "1958", "1992", "1975", "1993", "2002"),
  Budget    = c("~$1.6B", "$24.9B", "~$2.8B", "~$9.7B", "~$18.1B", "Private"),
  Head      = c("V. Narayanan", "Jared Isaacman", "Dmitry Bakanov",
                "Josef Aschbacher", "Zhang Kejian", "Elon Musk"),
  Type      = c("Government", "Government", "State Corp",
                "Intergovernmental", "Government", "Private"),
  Spaceport = c("Satish Dhawan", "Kennedy SC", "Baikonur",
                "Guiana Space Centre", "Jiuquan", "Cape Canaveral"),
  stringsAsFactors = FALSE
)

# Null-coalescing operator — safely returns b if a is NULL, NA, empty, or length 0
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || is.na(a[1]) || a[1] == "") b else a
}

agency_to_logo <- c(
  "National Aeronautics and Space Administration" = "nasa.png",
  "Indian Space Research Organization"            = "isro.png",
  "SpaceX"                                        = "spacex.png"
)