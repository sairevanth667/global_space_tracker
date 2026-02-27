library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(DT)

ui <- navbarPage(
  title = "Cosmos Archive",
  id = "main_nav",
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
  ),
  position = "fixed-bottom", # Navigation at the bottom as per your sketch
  
  # --- HOME PAGE TAB ---
  tabPanel("Home",
           fluidPage(
             column(12, align = "center", h1("COSMOS ARCHIVE", style = "margin-top: 20px; letter-spacing: 5px;")),
             
             fluidRow(
               # LEFT SIDE: Notice Box
               column(3,
                      div(class = "glass-card", style = "height: 400px;",
                          h3("NOTICE"),
                          p("Hey, this Project is still under development, with incremental updates every week."),
                          p("Next Update: ", strong("25th March")),
                          p("Planned: ISS Live Data and Tracking Map.")
                      )
               ),
               
               # CENTER: The Human Description
               column(6,
                      div(class = "glass-card", style = "min-height: 500px;",
                          h2("Hi — thank you for taking the time to explore this project."),
                          p("This dashboard is my attempt to combine data engineering, API integration, and analytical storytelling into a single, cohesive product."),
                          p("In building this, I worked with real-world space mission APIs and converted complex nested JSON data into a structured relational model in R."),
                          br(),
                          h4("Key Technical Showcases:"),
                          tags$ul(
                            tags$li("REST API integration (Launch Library 2, NASA APIs)"),
                            tags$li("Handling pagination and rate limits"),
                            tags$li("Transforming nested JSON into structured data frames"),
                            tags$li("Designing a star-schema-style data model")
                          ),
                          p("Everything you see here is built from raw API data — not static CSV files.")
                      )
               ),
               
               # RIGHT SIDE: About & Feedback Box
               column(3,
                      div(class = "glass-card", style = "min-height: 500px;",
                          h3("ABOUT"),
                          p("Built with R & Shiny using httr2, dplyr, and Plotly."),
                          p("Created by K.R. Revanth", style = "font-style: italic;"),
                          p("EMAIL - koyyalareddyrevanth@gmail.com", style = "font-size: 0.8em;"),
                          hr(),
                          h4("Feedback"),
                          radioButtons("user_rating", "How's the archive looking?", 
                                       choices = 1:5, inline = TRUE, selected = character(0)),
                          textAreaInput("user_comment", NULL, placeholder = "Optional feedback...", rows = 3),
                          actionButton("submit_feedback", "Submit Feedback", class = "btn-outline-primary w-100")
                      )
               )
             )
           )
  ),
  
  # --- OVERVIEW PAGE TAB ---
  tabPanel("Overview",
           page_sidebar(
             sidebar = sidebar(
               title = "Mission Control",
               # Primary Agency - Defaults to ISRO as requested
               selectizeInput("agency_1", "Primary Agency:",
                              choices = NULL, selected = "National Aeronautics and Space Administration", multiple = FALSE),
               
               # Slider for Timeline filtering
               sliderInput("overview_years", "Observation Period:", 
                           min = 1957, max = 2026, value = c(1957, 2026), sep = ""),
               
               hr(),
               
               # Compare Toggle Logic
               actionButton("btn_compare", "Compare with Another", class = "btn-outline-info w-100"),
               
               # Conditional Panel appears only when 'Compare' is clicked
               conditionalPanel(
                 condition = "input.btn_compare % 2 != 0",
                 br(),
                 selectizeInput("agency_2", "Comparison Agency:",
                                choices = NULL, multiple = FALSE),
                 actionButton("btn_clear", "Clear Comparison", class = "btn-outline-danger w-100")
               )
             ),
             
             # 9-Plot Grid Layout using bslib's layout_columns
             layout_columns(
               col_widths = c(4, 4, 4, 6, 6, 4, 4, 4, 12),
               
               card(card_header("Success Rate (%)"), plotlyOutput("success_gauge")),
               card(
                 card_header("Mission Success Breakdown"),
                 plotlyOutput("mission_type_plot") 
               ),
               card(card_header("Market Dominance"), plotlyOutput("market_share")),
               
               card(card_header("Launch Volume Over Time"), plotlyOutput("timeline_plot")),
               card(card_header("Orbital Destination Distribution"), plotlyOutput("orbit_plot")),
               
               card(card_header("Mission Status Breakdown"), plotlyOutput("status_plot")),
               card(card_header("Top Performing Rockets"), plotlyOutput("rocket_plot")),
               card(card_header("Year-over-Year Growth"), plotlyOutput("growth_plot")),
               
               card(card_header("Historical Mission Data Log"), DT::dataTableOutput("mission_log"))
             )
           )
  ),
  
  
  
  # ---- DEEPDIVE PAGE TAB ----- # 
  # Placeholder Tabs for future development
  tabPanel("Deep Dive",
           page_sidebar(
             sidebar = sidebar(
               title = "Agency Dossier",
               selectizeInput("deep_agency", "Select Agency to Inspect:",
                              choices = NULL, selected = "Indian Space Research Organization", multiple = FALSE),
               hr(),
               helpText("Select an agency to view high-level institutional details and specific mission performance.")
             ),
             
             # AGENCY HERO HEADER
             card(
               card_body(
                 layout_columns(
                   col_widths = c(3, 9),
                   # Logo Section
                   div(class = "d-flex align-items-center justify-content-center",
                       style = "background: rgba(255,255,255,0.05); border-radius: 12px; height: 160px; border: 1px solid rgba(255,255,255,0.1);",
                       uiOutput("agency_logo_display")),
                   
                   # Quick Facts Grid
                   layout_columns(
                     col_widths = c(4, 4, 4),
                     uiOutput("info_est_year"),
                     uiOutput("info_budget"),
                     uiOutput("info_head"),
                     uiOutput("info_type"),
                     uiOutput("info_spaceport"),
                     uiOutput("info_reliable_rocket")
                   )
                 )
               )
             ),
             
             # Deep Dive Layout
             layout_columns(
               col_widths = c(8, 4),
               card(
                 card_header("Complete Mission Inventory"),
                 DT::dataTableOutput("deep_mission_table")
               ),
               card(
                 card_header("Rocket Fleet Reliability"),
                 plotlyOutput("deep_rocket_stats")
               )
             ),
             
             layout_columns(
               col_widths = c(12),
               card(
                 card_header("Annual Mission Success Heatmap"),
                 plotlyOutput("deep_success_heatmap")
               )
             )
           )
  ),
  # ISS Tracker Tab
  tabPanel("ISS Tracker",
           # Wrapping the sidebar layout correctly within the panel
           page_sidebar(
             fillable = TRUE, 
             sidebar = sidebar(
               title = "Station Status",
               h5("Live Feed", style = "color: #00f2ff;"),
               p("The International Space Station, orbits Earth every 90 minutes.", style = "font-size: 0.85rem;"),
               hr(),
               # Adding a placeholder for astronaut names later
               uiOutput("iss_crew_list")
             ),
             
             # Main content area for the ISS Tracker
             layout_columns(
               col_widths = c(8, 4),
               card(
                 card_header("Real-Time Orbital Path"),
                 leafletOutput("iss_map", height = "550px")
               ),
               layout_columns(
                 col_widths = 12,
                 uiOutput("iss_velocity_kpi"),
                 uiOutput("iss_altitude_kpi"),
                 uiOutput("iss_visibility_kpi") 
               )
             )
           )
  ),
  
  # 'More' Tab (Future Expansion)
  tabPanel("More",
           page_fillable(
             card(
               card_header("Future Modules"),
               card_body(
                 h2("Coming Soon", style = "color: #ff00ff;"),
                 p("Deep Space Network logs and Mars Rover telemetry integration.")
               )
             )
           )
  ))
