# ====================================================================
# COSMOS ARCHIVE — ui.R
# ====================================================================

ui <- navbarPage(
  title = "COSMOS ARCHIVE",
  id    = "main_nav",
  position = "fixed-bottom",
  collapsible = TRUE,
  theme = bs_theme(
    version    = 5,
    bg         = "#050810",
    fg         = "#e8f4ff",
    primary    = "#00c8ff",
    secondary  = "#7a9bbf",
    base_font  = font_google("IBM Plex Sans"),
    code_font  = font_google("IBM Plex Mono"),
    `border-radius` = "8px"
  ),
  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
      tags$link(rel  = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel  = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
      tags$link(rel  = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Orbitron:wght@400;600;700;900&family=IBM+Plex+Mono:wght@300;400;500&family=IBM+Plex+Sans:wght@300;400;500&display=swap"),
      tags$style("body { padding-bottom: 60px !important; }")
    )
  ),
  
  # ================================================================
  # TAB 1 — HOME
  # ================================================================
  tabPanel("Home",
           fluidPage(
             # Hero
             fluidRow(
               column(12, align = "center",
                      tags$h1("COSMOS ARCHIVE", class = "cosmos-title"),
                      tags$p("GLOBAL SPACE MISSION INTELLIGENCE PLATFORM", class = "cosmos-subtitle")
               )
             ),
             
             fluidRow(style = "padding: 0 16px; gap: 0;",
                      
                      # --- NOTICE ---
                      column(3,
                             div(class = "glass-card", style = "min-height: 420px;",
                                 div(class = "section-label", "System Status"),
                                 tags$span(class = "update-badge", "LIVE"),
                                 br(), br(),
                                 tags$h4("NOTICE", style = "font-family: 'Orbitron', monospace; font-size: 0.85rem; letter-spacing: 3px; color: #00c8ff; margin-bottom: 14px;"),
                                 tags$p("This project is under active development with incremental weekly updates."),
                                 tags$p(
                                   "Next Update: ",
                                   tags$strong("20th April", style = "color: #ffd166;")
                                 ),
                                 tags$p("Details regarding MARS ROVER, VOYAGER 1/2 and others"),
                                 hr(),
                                 tags$p(style = "font-size: 0.75rem; color: #3d5a7a; font-family: 'IBM Plex Mono', monospace;",
                                        "DATA SOURCE: Launch Library 2 API + NASA Open APIs"),
                                 tags$p(style = "font-size: 0.75rem; color: #3d5a7a; font-family: 'IBM Plex Mono', monospace;",
                                        paste0("RECORDS: ", nrow(full_data), " MISSIONS"))
                             )
                      ),
                      
                      # --- MAIN DESCRIPTION ---
                      column(6,
                             div(class = "glass-card", style = "min-height: 420px;",
                                 tags$h2("Hi — thanks for exploring this project.",
                                         style = "font-family: 'Orbitron', monospace; font-size: 1.1rem; letter-spacing: 2px; margin-bottom: 20px;"),
                                 tags$p("This dashboard is a data engineering showcase: real-world space mission APIs, normalized into a star-schema relational model, and surfaced through an interactive analytics layer."),
                                 br(),
                                 div(class = "section-label", "Technical Architecture"),
                                 tags$ul(style = "padding-left: 18px; line-height: 2;",
                                         tags$li(tags$strong("REST API Integration", style = "color: #00c8ff;"), " — Launch Library 2, NASA Open APIs"),
                                         tags$li(tags$strong("Pagination & Rate Limiting", style = "color: #00c8ff;"), " — 1,500+ launches fetched safely"),
                                         tags$li(tags$strong("JSON Normalization", style = "color: #00c8ff;"), " — nested payloads flattened to tidy frames"),
                                         tags$li(tags$strong("Star Schema", style = "color: #00c8ff;"), " — missions, agencies, rockets, pads as dimension tables"),
                                         tags$li(tags$strong("Reactive Analytics", style = "color: #00c8ff;"), " — Shiny + Plotly + bslib 5")
                                 ),
                                 br(),
                                 tags$p(style = "color: #3d5a7a; font-size: 0.8rem; font-family: 'IBM Plex Mono', monospace;",
                                        "Everything you see is built from raw API data — no static CSVs.")
                             )
                      ),
                      
                      # --- ABOUT & FEEDBACK ---
                      column(3,
                             div(class = "glass-card", style = "min-height: 420px;",
                                 div(class = "section-label", "About"),
                                 tags$p(style = "font-family: 'Orbitron', monospace; font-size: 0.75rem; letter-spacing: 2px; color: #e8f4ff;",
                                        "K.R. REVANTH"),
                                 tags$p(style = "font-size: 0.78rem; color: #7a9bbf;",
                                        "Built with R & Shiny — httr2, dplyr, Plotly, bslib."),
                                 tags$p(style = "font-size: 0.72rem; color: #3d5a7a; font-family: 'IBM Plex Mono', monospace;",
                                        "koyyalareddyrevanth@gmail.com"),
                                 hr(),
                                 div(class = "section-label", "Mission Rating"),
                                 radioButtons("user_rating", NULL,
                                              choices  = c("★" = 1, "★★" = 2, "★★★" = 3, "★★★★" = 4, "★★★★★" = 5),
                                              inline   = TRUE,
                                              selected = character(0)),
                                 textAreaInput("user_comment", NULL,
                                               placeholder = "Optional feedback...", rows = 3),
                                 actionButton("submit_feedback", "TRANSMIT FEEDBACK",
                                              class = "btn-outline-primary w-100", style = "margin-top: 8px;"),
                                 uiOutput("feedback_ack")
                             )
                      )
             )
           )
  ),
  
  # ================================================================
  # TAB 2 — OVERVIEW
  # ================================================================
  tabPanel("Overview",
           page_sidebar(
             sidebar = sidebar(
               title  = "Mission Control",
               width  = 260,
               bg     = "rgba(6,10,22,0.9)",
               
               selectizeInput("agency_1", "Primary Agency:",
                              choices  = agency_list,
                              selected = "National Aeronautics and Space Administration",
                              multiple = FALSE),
               
               sliderInput("overview_years", "Observation Period:",
                           min = 1957, max = 2026, value = c(1957, 2026), sep = ""),
               
               hr(),
               
               actionButton("btn_compare", "⊕ Compare Agency",
                            class = "btn-outline-info w-100"),
               
               conditionalPanel(
                 condition = "input.btn_compare % 2 != 0",
                 br(),
                 selectizeInput("agency_2", "Comparison Agency:",
                                choices  = agency_list,
                                selected = agency_list[1],
                                multiple = FALSE),
                 actionButton("btn_clear", "✕ Clear", class = "btn-outline-danger w-100")
               ),
               
               hr(),
               uiOutput("overview_stats_sidebar")
             ),
             
             layout_columns(
               col_widths = c(4, 4, 4,
                              6, 6,
                              4, 4, 4,
                              12),
               
               card(card_header("Success Rate"), plotlyOutput("success_gauge", height = "180px")),
               card(card_header("Mission Outcome Split"), plotlyOutput("mission_type_plot", height = "180px")),
               card(card_header("Market Dominance"), plotlyOutput("market_share", height = "180px")),
               
               card(card_header("Launch Volume — Timeline"), plotlyOutput("timeline_plot", height = "240px")),
               card(card_header("Orbital Destination Distribution"), plotlyOutput("orbit_plot", height = "240px")),
               
               card(card_header("Mission Status Breakdown"), plotlyOutput("status_plot", height = "220px")),
               card(card_header("Top Performing Rockets"), plotlyOutput("rocket_plot", height = "220px")),
               card(card_header("Year-over-Year Volume"), plotlyOutput("growth_plot", height = "220px")),
               
               card(card_header("Historical Mission Data Log"), DT::dataTableOutput("mission_log"))
             )
           )
  ),
  
  # ================================================================
  # TAB 3 — DEEP DIVE
  # ================================================================
  tabPanel("Deep Dive",
           page_sidebar(
             sidebar = sidebar(
               title = "Agency Dossier",
               width = 260,
               bg    = "rgba(6,10,22,0.9)",
               
               selectizeInput("deep_agency", "Select Agency:",
                              choices  = agency_list,
                              selected = "Indian Space Research Organization",
                              multiple = FALSE),
               hr(),
               helpText("Select an agency to explore institutional details and mission-level performance.",
                        style = "font-size: 0.75rem; color: #3d5a7a; font-family: 'IBM Plex Mono', monospace;"),
               hr(),
               uiOutput("deep_summary_sidebar")
             ),
             
             # HERO HEADER
             card(
               card_body(padding = "12px",
                         layout_columns(
                           col_widths = c(3, 9),
                           
                           div(class = "logo-container",
                               uiOutput("agency_logo_display")),
                           
                           layout_columns(
                             col_widths = c(4, 4, 4, 4, 4, 4),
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
             
             layout_columns(
               col_widths = c(8, 4),
               card(
                 card_header("Complete Mission Inventory"),
                 DT::dataTableOutput("deep_mission_table")
               ),
               card(
                 card_header("Rocket Fleet Reliability"),
                 plotlyOutput("deep_rocket_stats", height = "360px")
               )
             ),
             
             card(
               card_header("Annual Mission Activity Heatmap"),
               plotlyOutput("deep_success_heatmap", height = "200px")
             )
           )
  ),
  
  # ================================================================
  # TAB 4 — ISS TRACKER
  # ================================================================
  tabPanel("ISS Tracker",
           page_sidebar(
             fillable = TRUE,
             sidebar  = sidebar(
               title = "Station Status",
               width = 240,
               bg    = "rgba(6,10,22,0.9)",
               
               div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 4px;",
                   span(class = "iss-ping"),
                   tags$span("LIVE FEED", style = "font-family: 'Orbitron', monospace; font-size: 0.65rem; letter-spacing: 3px; color: #00c8ff;")
               ),
               
               tags$p("The ISS orbits Earth every ~90 minutes at ~408 km altitude.",
                      style = "font-size: 0.78rem; color: #7a9bbf; line-height: 1.6;"),
               
               hr(),
               
               div(class = "section-label", "Current Expedition"),
               uiOutput("iss_crew_list"),
               
               hr(),
               uiOutput("iss_last_updated")
             ),
             
             layout_columns(
               col_widths = c(8, 4),
               
               card(
                 card_header("Real-Time Orbital Path"),
                 leafletOutput("iss_map", height = "520px")
               ),
               
               layout_columns(
                 col_widths = 12,
                 card(card_body(uiOutput("iss_velocity_kpi"))),
                 card(card_body(uiOutput("iss_altitude_kpi"))),
                 card(card_body(uiOutput("iss_visibility_kpi"))),
                 card(card_body(uiOutput("iss_lat_kpi"))),
                 card(card_body(uiOutput("iss_lon_kpi")))
               )
             )
           )
  ),
  
  # ================================================================
  # TAB 5 — UPCOMING LAUNCHES
  # ================================================================
  tabPanel("Upcoming",
           page_sidebar(
             sidebar = sidebar(
               title = "Launch Filter",
               width = 240,
               bg    = "rgba(6,10,22,0.9)",
               
               div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 4px;",
                   span(class = "iss-ping"),
                   tags$span("LIVE DATA", style = "font-family: 'Orbitron', monospace; font-size: 0.65rem; letter-spacing: 3px; color: #00c8ff;")
               ),
               tags$p("Next scheduled launches pulled live from Launch Library 2.",
                      style = "font-size: 0.78rem; color: #7a9bbf; line-height: 1.6;"),
               hr(),
               selectizeInput("upcoming_agency_filter", "Filter by Agency:",
                              choices = c("All Agencies" = ""), selected = "",
                              multiple = FALSE),
               hr(),
               actionButton("btn_refresh_launches", "↻ REFRESH",
                            class = "btn-outline-info w-100"),
               hr(),
               uiOutput("upcoming_stats")
             ),
             
             layout_columns(
               col_widths = c(12),
               card(
                 card_header("Next Launches — Live Countdown"),
                 uiOutput("upcoming_launches_ui")
               )
             )
           )
  ),
  
  # ================================================================
  # TAB 6 — LAUNCH PAD MAP
  # ================================================================
  tabPanel("Pad Map",
           page_sidebar(
             sidebar = sidebar(
               title = "Pad Intelligence",
               width = 260,
               bg    = "rgba(6,10,22,0.9)",
               
               selectizeInput("pad_agency_filter", "Filter by Agency:",
                              choices  = c("All Agencies" = "all"),
                              selected = "all",
                              multiple = FALSE),
               hr(),
               sliderInput("pad_min_launches", "Min. Launches from Pad:",
                           min = 1, max = 50, value = 1, step = 1),
               hr(),
               div(class = "section-label", "Selected Pad"),
               uiOutput("pad_detail_box"),
               hr(),
               uiOutput("pad_summary_stats")
             ),
             
             layout_columns(
               col_widths = c(12),
               card(
                 card_header("Global Launch Infrastructure"),
                 leafletOutput("pad_map", height = "580px")
               )
             )
           )
  ),
  
  # ================================================================
  # TAB 7 — MORE
  # ================================================================
  tabPanel("More",
           page_fillable(
             card(
               card_header("Future Modules"),
               card_body(
                 tags$h3("COMING SOON",
                         style = "font-family: 'Orbitron', monospace; letter-spacing: 4px; color: #e040fb; font-size: 1rem;"),
                 tags$p("The following modules are in active development:"),
                 layout_columns(
                   col_widths = c(4, 4, 4),
                   div(class = "fact-box",
                       tags$div(class = "fact-label", "Module 01"),
                       tags$div(class = "fact-value", "DSN Logs"),
                       tags$p(style = "font-size: 0.78rem; color: #7a9bbf; margin-top: 6px;",
                              "Deep Space Network signal logs and antenna tracking data.")
                   ),
                   div(class = "fact-box",
                       tags$div(class = "fact-label", "Module 02"),
                       tags$div(class = "fact-value", "Mars Rovers"),
                       tags$p(style = "font-size: 0.78rem; color: #7a9bbf; margin-top: 6px;",
                              "Curiosity & Perseverance telemetry, distance, and imaging stats.")
                   ),
                   div(class = "fact-box",
                       tags$div(class = "fact-label", "Module 03"),
                       tags$div(class = "fact-value", "Exoplanets"),
                       tags$p(style = "font-size: 0.78rem; color: #7a9bbf; margin-top: 6px;",
                              "NASA Exoplanet Archive — confirmed planets, host stars, discovery methods.")
                   )
                 )
               )
             )
           )
  )
)