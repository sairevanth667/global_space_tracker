server <- function(input, output, session) {
  
  # --- 1. INITIALIZATION & DROPDOWNS ---
  observe({
    req(full_data)
    agency_list <- sort(unique(full_data$Agency_name))
    
    updateSelectizeInput(session, "agency_1", choices = agency_list,
                         selected = "National Aeronautics and Space Administration", server = TRUE)
    updateSelectizeInput(session, "agency_2", choices = agency_list, server = TRUE)
    updateSelectizeInput(session, "deep_agency", choices = agency_list,
                         selected = "Indian Space Research Organization", server = TRUE)
  })
  
  # --- 2. CORE REACTIVE DATA ---
  
  filtered_comp_data <- reactive({
    req(input$overview_years, input$agency_1)
    data <- full_data %>% filter(Year >= input$overview_years[1], Year <= input$overview_years[2])
    selected <- input$agency_1
    if (input$btn_compare %% 2 != 0 && !is.null(input$agency_2) && input$agency_2 != "") {
      selected <- c(selected, input$agency_2)
    }
    data %>% filter(Agency_name %in% selected)
  })
  
  deep_data <- reactive({
    req(input$deep_agency)
    full_data %>% filter(Agency_name == input$deep_agency)
  })
  
  # --- 3. HELPERS ---
  
  render_fact_box <- function(label, value, label_color = "#00c8ff") {
    div(class = "fact-box",
        div(class = "fact-label", style = paste0("color: ", label_color, ";"), label),
        div(class = "fact-value",
            ifelse(is.null(value) || is.na(value) || value == "", "N/A", as.character(value)))
    )
  }
  
  render_kpi_box <- function(label, value, accent = "#00c8ff") {
    div(class = "kpi-box",
        div(class = "kpi-label", label),
        div(class = "kpi-value", style = paste0("color: ", accent, ";"), value)
    )
  }
  
  get_meta <- reactive({
    req(input$deep_agency)
    meta <- agency_metadata[agency_metadata$Agency_name == input$deep_agency, ]
    if (nrow(meta) == 0) return(NULL)
    meta
  })
  
  # --- 4. OVERVIEW SIDEBAR STATS ---
  
  output$overview_stats_sidebar <- renderUI({
    req(filtered_comp_data())
    n_missions <- nrow(filtered_comp_data())
    succ_rate  <- round(mean(grepl("Success", filtered_comp_data()$Status, ignore.case = TRUE), na.rm = TRUE) * 100, 1)
    n_rockets  <- n_distinct(filtered_comp_data()$Rockets_name, na.rm = TRUE)
    tagList(
      div(class = "section-label", "Quick Stats"),
      render_fact_box("TOTAL MISSIONS", format(n_missions, big.mark = ",")),
      br(),
      render_fact_box("SUCCESS RATE", paste0(succ_rate, "%"), "#06d6a0"),
      br(),
      render_fact_box("UNIQUE ROCKETS", n_rockets)
    )
  })
  
  # --- 5. OVERVIEW PLOTS — YOUR ORIGINAL CODE, UNTOUCHED ---
  
  output$success_gauge <- renderPlotly({
    req(filtered_comp_data())
    stats <- filtered_comp_data() %>%
      group_by(Agency_name) %>%
      summarise(rate = round(mean(as.numeric(grepl("Success", Status, ignore.case = TRUE)), na.rm = TRUE) * 100, 1))
    
    fig <- plot_ly()
    for (i in seq_len(nrow(stats))) {
      fig <- fig %>% add_trace(type = "indicator", mode = "gauge+number", value = stats$rate[i],
                               number = list(suffix = "%", font = list(size = 35)),
                               title = list(text = stats$Agency_name[i], font = list(size = 14)),
                               gauge = list(axis = list(range = list(NULL, 100)), bar = list(color = "#00f2ff")),
                               domain = list(row = 0, column = i - 1))
    }
    fig %>% layout(grid = list(rows = 1, columns = max(1, nrow(stats)), pattern = 'independent'),
                   margin = list(l = 30, r = 30, t = 60, b = 20), paper_bgcolor = "transparent")
  })
  
  output$mission_type_plot <- renderPlotly({
    req(filtered_comp_data())
    plot_data <- filtered_comp_data() %>%
      mutate(Outcome = ifelse(grepl("Success", Status, ignore.case = TRUE), "Success", "Other")) %>%
      count(Agency_name, Outcome)
    
    p <- ggplot(plot_data, aes(x = Outcome, y = n, fill = Outcome)) +
      geom_bar(stat = "identity", width = 0.6) + theme_minimal() +
      scale_fill_manual(values = c("Success" = "#00f2ff", "Other" = "#ff00ff"))
    
    agency_display <- paste(unique(plot_data$Agency_name), collapse = " vs ")
    ggplotly(p) %>% layout(annotations = list(text = paste("Agency:", agency_display),
                                              xref = "paper", yref = "paper",
                                              x = 0.5, y = 1.1, showarrow = FALSE))
  })
  
  output$market_share <- renderPlotly({
    req(filtered_comp_data())
    plot_ly(filtered_comp_data() %>% count(Agency_name),
            labels = ~Agency_name, values = ~n, type = "pie") %>%
      layout(paper_bgcolor = "transparent")
  })
  
  output$timeline_plot <- renderPlotly({
    req(filtered_comp_data())
    plot_data <- filtered_comp_data() %>%
      mutate(Year_Num = as.numeric(as.character(Year))) %>%
      filter(!is.na(Year_Num)) %>%
      count(Year_Num, Agency_name)
    
    p <- ggplot(plot_data, aes(x = Year_Num, y = n, color = Agency_name, group = Agency_name)) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.5, alpha = 0.6) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 6)) +
      theme_minimal() +
      labs(x = "Launch Year", y = "Count") +
      scale_color_manual(values = c("#00f2ff", "#ff00ff"))
    
    ggplotly(p) %>%
      layout(xaxis = list(automargin = TRUE, tickangle = 45),
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.3),
             margin = list(b = 80, t = 20))
  })
  
  output$orbit_plot <- renderPlotly({
    req(filtered_comp_data())
    p <- ggplot(filtered_comp_data(), aes(y = Orbit, fill = Agency_name)) +
      geom_bar(position = "dodge") + theme_minimal() +
      theme(axis.text.y = element_text(size = 8))
    ggplotly(p) %>% layout(margin = list(l = 120))
  })
  
  output$status_plot <- renderPlotly({
    req(filtered_comp_data())
    p <- ggplot(filtered_comp_data(), aes(x = Agency_name, fill = Status)) +
      geom_bar(position = "fill") + theme_minimal()
    ggplotly(p)
  })
  
  output$rocket_plot <- renderPlotly({
    req(filtered_comp_data())
    top_r <- filtered_comp_data() %>% count(Rockets_name, sort = TRUE) %>% head(10)
    p <- ggplot(top_r, aes(x = reorder(Rockets_name, n), y = n)) +
      geom_col(fill = "#00f2ff") + coord_flip() + theme_minimal()
    ggplotly(p)
  })
  
  output$growth_plot <- renderPlotly({
    req(filtered_comp_data())
    raw_growth <- filtered_comp_data() %>%
      mutate(Year_Clean = as.numeric(as.character(Year))) %>%
      filter(!is.na(Year_Clean))
    
    if (length(unique(raw_growth$Year_Clean)) > 1) {
      growth_data <- raw_growth %>%
        count(Year_Clean, Agency_name) %>%
        tidyr::complete(Year_Clean = tidyr::full_seq(Year_Clean, 1),
                        Agency_name, fill = list(n = 0))
    } else {
      growth_data <- raw_growth %>% count(Year_Clean, Agency_name)
    }
    
    p <- ggplot(growth_data, aes(x = Year_Clean, y = n, fill = Agency_name)) +
      geom_area(alpha = 0.6, position = "stack", color = "white", linewidth = 0.2) +
      theme_minimal() +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 5)) +
      labs(x = "Year", y = "Launch Volume") +
      scale_fill_manual(values = c("#00f2ff", "#ff00ff"))
    
    ggplotly(p) %>%
      layout(paper_bgcolor = "transparent", plot_bgcolor = "transparent",
             font = list(color = "#212529"),
             xaxis = list(gridcolor = "rgba(0,0,0,0.1)"),
             yaxis = list(gridcolor = "rgba(0,0,0,0.1)"),
             showlegend = FALSE)
  })
  
  output$mission_log <- DT::renderDataTable({
    req(filtered_comp_data())
    filtered_comp_data() %>%
      select(Date = Launch_date, Agency = Agency_name, Mission = Mission_name, Status) %>%
      arrange(desc(Date))
  }, options = list(pageLength = 5, scrollX = TRUE))
  
  # --- 6. DEEP DIVE ---
  
  output$deep_summary_sidebar <- renderUI({
    req(deep_data())
    n      <- nrow(deep_data())
    s_rate <- round(mean(grepl("Success", deep_data()$Status, ignore.case = TRUE), na.rm = TRUE) * 100, 1)
    years  <- range(deep_data()$Year, na.rm = TRUE)
    tagList(
      div(class = "section-label", "Agency Stats"),
      render_fact_box("TOTAL LAUNCHES", format(n, big.mark = ",")),
      br(),
      render_fact_box("SUCCESS RATE", paste0(s_rate, "%"), "#06d6a0"),
      br(),
      render_fact_box("ACTIVE PERIOD", paste(years, collapse = " - "))
    )
  })
  
  output$agency_logo_display <- renderUI({
    req(input$deep_agency)
    logo_map <- c("National Aeronautics and Space Administration" = "nasa.png",
                  "Indian Space Research Organization" = "isro.png",
                  "SpaceX" = "spacex.png")
    selected_logo <- logo_map[input$deep_agency]
    if (is.na(selected_logo)) {
      icon("rocket", style = "font-size: 3.5rem; color: #00c8ff;")
    } else {
      tags$img(src = selected_logo, height = "120px",
               style = "display: block; margin: auto;")
    }
  })
  
  output$info_est_year    <- renderUI({ render_fact_box("ESTABLISHED",       get_meta()$Est_Year) })
  output$info_budget      <- renderUI({ render_fact_box("ANNUAL BUDGET",     get_meta()$Budget) })
  output$info_head        <- renderUI({ render_fact_box("AGENCY HEAD",       get_meta()$Head) })
  output$info_type        <- renderUI({ render_fact_box("OWNERSHIP TYPE",    get_meta()$Type) })
  output$info_spaceport   <- renderUI({ render_fact_box("PRIMARY SPACEPORT", get_meta()$Spaceport) })
  
  output$info_reliable_rocket <- renderUI({
    req(deep_data())
    rel <- deep_data() %>%
      group_by(Rockets_name) %>%
      summarise(rate = mean(grepl("Success", Status, ignore.case = TRUE)), n = n()) %>%
      filter(n > 3) %>%
      slice_max(rate, n = 1, with_ties = FALSE) %>%
      pull(Rockets_name)
    render_fact_box("TOP ROCKET", rel, label_color = "#e040fb")
  })
  
  output$deep_mission_table <- DT::renderDataTable({
    req(deep_data())
    deep_data() %>%
      select(Date = Launch_date, Mission = Mission_name, Rocket = Rockets_name, Orbit, Status) %>%
      arrange(desc(Date))
  }, options = list(pageLength = 10, scrollX = TRUE))
  
  output$deep_rocket_stats <- renderPlotly({
    req(deep_data())
    p <- ggplot(deep_data(), aes(y = Rockets_name, fill = Status)) +
      geom_bar() + theme_minimal()
    ggplotly(p) %>% layout(showlegend = FALSE, margin = list(l = 100))
  })
  
  output$deep_success_heatmap <- renderPlotly({
    req(deep_data())
    heat <- deep_data() %>%
      mutate(M = format(as.Date(Launch_date), "%m")) %>%
      count(Year, M)
    p <- ggplot(heat, aes(x = Year, y = M, fill = n)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "#1a1a1a", high = "#00f2ff") +
      theme_minimal()
    ggplotly(p)
  })
  
  # --- 7. ISS TRACKER ---
  
  iss_timer  <- reactiveTimer(5000)
  crew_timer <- reactiveTimer(30000)
  
  iss_live_data <- reactive({
    iss_timer()
    suppressWarnings(tryCatch({
      httr2::request("http://api.open-notify.org/iss-now.json") %>%
        httr2::req_timeout(3) %>%
        httr2::req_perform() %>%
        httr2::resp_body_json(simplifyVector = TRUE)
    }, error = function(e) NULL))
  })
  
  iss_crew_data <- reactive({
    crew_timer()
    tryCatch({
      raw <- httr2::request("http://api.open-notify.org/astros.json") %>%
        httr2::req_timeout(3) %>%
        httr2::req_perform() %>%
        httr2::resp_body_json(simplifyVector = TRUE)
      as.data.frame(raw$people) %>% filter(craft == "ISS")
    }, error = function(e) NULL)
  })
  
  output$iss_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.DarkMatter) %>%
      setView(0, 0, 2)
  })
  
  observe({
    data <- iss_live_data()
    req(data)
    lon <- as.numeric(data$iss_position$longitude)
    lat <- as.numeric(data$iss_position$latitude)
    leafletProxy("iss_map") %>%
      clearMarkers() %>%
      addCircleMarkers(lng = lon, lat = lat, color = "#00f2ff",
                       fillColor = "#00f2ff", fillOpacity = 0.8, radius = 8)
  })
  
  output$iss_crew_list <- renderUI({
    crew <- iss_crew_data()
    if (is.null(crew) || nrow(crew) == 0) {
      return(tags$p(style = "color: #3d5a7a; font-size: 0.78rem;", "Crew data unavailable"))
    }
    tagList(lapply(crew$name, function(nm) {
      div(class = "crew-member",
          tags$i(class = "fa fa-user-astronaut", style = "color: #e040fb;"),
          span(nm)
      )
    }))
  })
  
  output$iss_velocity_kpi   <- renderUI({ render_kpi_box("ORBITAL VELOCITY", "27,600 km/h") })
  output$iss_altitude_kpi   <- renderUI({ render_kpi_box("ALTITUDE", "~ 408 km") })
  
  output$iss_visibility_kpi <- renderUI({
    data <- iss_live_data()
    if (is.null(data)) return(render_kpi_box("VISIBILITY", "–", "#3d5a7a"))
    vis <- data$visibility
    col <- if (!is.null(vis) && vis == "daylight") "#ffd166" else "#00c8ff"
    render_kpi_box("VISIBILITY", if (!is.null(vis)) toupper(vis) else "–", col)
  })
  
  output$iss_lat_kpi <- renderUI({
    data <- iss_live_data()
    val  <- if (!is.null(data)) paste0(round(as.numeric(data$iss_position$latitude),  2), "°") else "–"
    render_kpi_box("LATITUDE", val, "#7a9bbf")
  })
  
  output$iss_lon_kpi <- renderUI({
    data <- iss_live_data()
    val  <- if (!is.null(data)) paste0(round(as.numeric(data$iss_position$longitude), 2), "°") else "–"
    render_kpi_box("LONGITUDE", val, "#7a9bbf")
  })
  
  output$iss_last_updated <- renderUI({
    iss_live_data()
    tags$p(style = "font-size: 0.65rem; color: #3d5a7a; font-family: 'IBM Plex Mono';",
           paste0("Updated: ", format(Sys.time(), "%H:%M:%S")))
  })
  
  
  # ================================================================
  # UPCOMING LAUNCHES
  # ================================================================
  
  # Fetch upcoming launches — cached for 5 mins, refreshed on button
  upcoming_data <- reactiveVal(NULL)
  
  fetch_upcoming <- function() {
    tryCatch({
      resp <- httr2::request("https://ll.thespacedevs.com/2.3.0/launches/upcoming/?limit=10&ordering=net") %>%
        httr2::req_timeout(10) %>%
        httr2::req_perform() %>%
        httr2::resp_body_json(simplifyVector = FALSE)
      
      lapply(resp$results, function(x) {
        list(
          name       = x$name %||% "Unknown Mission",
          net        = x$net  %||% "",
          agency     = x$launch_service_provider$name %||% "Unknown",
          rocket     = x$rocket$configuration$full_name %||% "Unknown",
          pad        = x$pad$name %||% "Unknown",
          location   = x$pad$location$name %||% "Unknown",
          status     = x$status$name %||% "Unknown",
          image      = x$image %||% NULL,
          mission    = if (!is.null(x$mission)) x$mission$description %||% "" else ""
        )
      })
    }, error = function(e) {
      message("Upcoming launches fetch failed: ", conditionMessage(e))
      NULL
    })
  }
  
  # Null-coalescing helper
  # Fetch on app load
  observe({
    if (is.null(upcoming_data())) {
      upcoming_data(fetch_upcoming())
    }
  })
  
  # Refresh on button
  observeEvent(input$btn_refresh_launches, {
    upcoming_data(fetch_upcoming())
  })
  
  # Populate agency filter from fetched data
  observe({
    data <- upcoming_data()
    req(data)
    agencies <- c("All Agencies" = "", sort(unique(sapply(data, `[[`, "agency"))))
    updateSelectizeInput(session, "upcoming_agency_filter", choices = agencies, selected = "")
  })
  
  # Filtered upcoming
  filtered_upcoming <- reactive({
    data <- upcoming_data()
    req(data)
    if (!is.null(input$upcoming_agency_filter) && input$upcoming_agency_filter != "") {
      data <- Filter(function(x) x$agency == input$upcoming_agency_filter, data)
    }
    data
  })
  
  # Sidebar stats
  output$upcoming_stats <- renderUI({
    data <- upcoming_data()
    if (is.null(data)) return(tags$p("No data", style = "color: #3d5a7a; font-size: 0.75rem;"))
    n_agencies <- length(unique(sapply(data, `[[`, "agency")))
    tagList(
      div(class = "section-label", "Feed Stats"),
      render_fact_box("NEXT LAUNCHES", length(data)),
      br(),
      render_fact_box("AGENCIES", n_agencies)
    )
  })
  
  # Countdown renderer
  output$upcoming_launches_ui <- renderUI({
    data <- filtered_upcoming()
    if (is.null(data) || length(data) == 0) {
      return(div(style = "padding: 40px; text-align: center;",
                 tags$p(style = "color: #3d5a7a; font-family: 'IBM Plex Mono'; font-size: 0.85rem;",
                        "No upcoming launches found. Try refreshing or check your connection.")))
    }
    
    launch_cards <- lapply(data, function(launch) {
      # Parse NET time
      net_time <- tryCatch(as.POSIXct(launch$net, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), error = function(e) NA)
      time_str  <- if (!is.na(net_time)) format(net_time, "%d %b %Y — %H:%M UTC") else "TBD"
      
      # Seconds until launch
      secs_until <- if (!is.na(net_time)) as.numeric(difftime(net_time, Sys.time(), units = "secs")) else NA
      
      countdown_str <- if (!is.na(secs_until) && secs_until > 0) {
        days  <- floor(secs_until / 86400)
        hours <- floor((secs_until %% 86400) / 3600)
        mins  <- floor((secs_until %% 3600) / 60)
        paste0("T-", days, "d ", hours, "h ", mins, "m")
      } else if (!is.na(secs_until) && secs_until <= 0) {
        "LAUNCHED"
      } else {
        "NET TBD"
      }
      
      # Status color
      status_col <- switch(launch$status,
                           "Go for Launch"     = "#06d6a0",
                           "Launch Successful" = "#06d6a0",
                           "To Be Determined"  = "#ffd166",
                           "Launch in Flight"  = "#00c8ff",
                           "#7a9bbf"
      )
      
      div(style = "border: 1px solid rgba(0,200,255,0.12); border-radius: 12px; padding: 18px 20px;
                   margin-bottom: 12px; background: rgba(10,15,30,0.7);
                   transition: border-color 0.2s;",
          # Top row: mission name + countdown
          div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 10px;",
              div(
                tags$p(style = "font-family: 'Orbitron', monospace; font-size: 0.8rem; font-weight: 700;
                            color: #e8f4ff; margin: 0 0 4px 0; letter-spacing: 1px;",
                       launch$name),
                tags$p(style = "font-family: 'IBM Plex Mono'; font-size: 0.7rem; color: #7a9bbf; margin: 0;",
                       time_str)
              ),
              div(style = paste0("font-family: 'Orbitron', monospace; font-size: 0.85rem; font-weight: 700;
                              color: ", status_col, "; text-align: right; white-space: nowrap;
                              padding: 4px 12px; border-radius: 20px;
                              background: rgba(0,200,255,0.06); border: 1px solid rgba(0,200,255,0.15);"),
                  countdown_str)
          ),
          # Details row
          div(style = "display: flex; gap: 24px; flex-wrap: wrap;",
              div(
                div(class = "fact-label", "ROCKET"),
                div(style = "font-family: 'IBM Plex Mono'; font-size: 0.78rem; color: #00c8ff;", launch$rocket)
              ),
              div(
                div(class = "fact-label", "AGENCY"),
                div(style = "font-family: 'IBM Plex Mono'; font-size: 0.78rem; color: #e8f4ff;", launch$agency)
              ),
              div(
                div(class = "fact-label", "PAD"),
                div(style = "font-family: 'IBM Plex Mono'; font-size: 0.78rem; color: #e8f4ff;", launch$pad)
              ),
              div(
                div(class = "fact-label", "STATUS"),
                div(style = paste0("font-family: 'IBM Plex Mono'; font-size: 0.78rem; color: ", status_col, ";"),
                    launch$status)
              )
          ),
          # Mission description (if available)
          if (nchar(launch$mission) > 0) {
            div(style = "margin-top: 10px; padding-top: 10px; border-top: 1px solid rgba(0,200,255,0.07);",
                tags$p(style = "font-size: 0.75rem; color: #7a9bbf; margin: 0; line-height: 1.6;",
                       substr(launch$mission, 1, 200),
                       if (nchar(launch$mission) > 200) "..." else "")
            )
          }
      )
    })
    
    tagList(
      div(style = "padding: 4px 0 16px 0;",
          tags$p(style = "font-size: 0.65rem; color: #3d5a7a; font-family: 'IBM Plex Mono';",
                 paste0("Feed updated: ", format(Sys.time(), "%H:%M:%S UTC")))
      ),
      tagList(launch_cards)
    )
  })
  
  # ================================================================
  # LAUNCH PAD MAP
  # ================================================================
  
  # Build pad summary joined with mission counts
  pad_summary <- reactive({
    agency_filter <- input$pad_agency_filter
    min_launches  <- input$pad_min_launches %||% 1
    
    # Mission counts per pad
    pad_counts <- full_data %>%
      filter(!is.na(Pad_Id)) %>%
      group_by(Pad_Id) %>%
      summarise(
        n_missions   = n(),
        n_success    = sum(grepl("Success", Status, ignore.case = TRUE)),
        success_rate = round(mean(grepl("Success", Status, ignore.case = TRUE)) * 100, 1),
        agencies     = paste(unique(Agency_name[!is.na(Agency_name)]), collapse = ", "),
        first_launch = min(as.Date(Launch_date), na.rm = TRUE),
        last_launch  = max(as.Date(Launch_date), na.rm = TRUE),
        .groups = "drop"
      )
    
    # Join with pad coordinates
    result <- pads %>%
      left_join(pad_counts, by = c("Pads_id" = "Pad_Id")) %>%
      filter(!is.na(Latitude), !is.na(Longitude),
             !is.na(n_missions), n_missions >= min_launches) %>%
      mutate(
        Latitude  = as.numeric(Latitude),
        Longitude = as.numeric(Longitude)
      )
    
    # Agency filter
    if (!is.null(agency_filter) && agency_filter != "all") {
      result <- result %>% filter(grepl(agency_filter, agencies, ignore.case = TRUE))
    }
    
    result
  })
  
  # Populate pad agency filter
  observe({
    agencies <- c("All Agencies" = "all",
                  sort(unique(full_data$Agency_name[!is.na(full_data$Agency_name)])))
    updateSelectizeInput(session, "pad_agency_filter",
                         choices = agencies, selected = "all", server = TRUE)
  })
  
  # Sidebar pad summary stats
  output$pad_summary_stats <- renderUI({
    data <- pad_summary()
    req(nrow(data) > 0)
    tagList(
      div(class = "section-label", "Map Stats"),
      render_fact_box("PADS SHOWN",    nrow(data)),
      br(),
      render_fact_box("TOTAL LAUNCHES", format(sum(data$n_missions, na.rm = TRUE), big.mark = ",")),
      br(),
      render_fact_box("COUNTRIES",
                      n_distinct(data$Country[!is.na(data$Country)]))
    )
  })
  
  # Selected pad detail
  output$pad_detail_box <- renderUI({
    click <- input$pad_map_marker_click
    if (is.null(click)) {
      return(tags$p(style = "color: #3d5a7a; font-size: 0.75rem; font-family: 'IBM Plex Mono';",
                    "Click a pad on the map to see details."))
    }
    data <- pad_summary()
    pad  <- data[abs(data$Latitude - click$lat) < 0.01 & abs(data$Longitude - click$lng) < 0.01, ]
    if (nrow(pad) == 0) return(NULL)
    pad  <- pad[1, ]
    tagList(
      div(style = "font-family: 'Orbitron', monospace; font-size: 0.72rem; color: #e8f4ff;
                   margin-bottom: 8px;", pad$Pad_name),
      render_fact_box("LAUNCHES",     pad$n_missions),
      br(),
      render_fact_box("SUCCESS RATE", paste0(pad$success_rate, "%"), "#06d6a0"),
      br(),
      render_fact_box("FIRST LAUNCH", as.character(pad$first_launch)),
      br(),
      render_fact_box("LAST LAUNCH",  as.character(pad$last_launch))
    )
  })
  
  # Pad map
  output$pad_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.DarkMatter) %>%
      setView(20, 20, zoom = 2)
  })
  
  # Update pad markers reactively
  observe({
    data <- pad_summary()
    req(nrow(data) > 0)
    
    # Scale bubble radius by mission count (min 5, max 25)
    data$radius <- scales::rescale(sqrt(data$n_missions), to = c(5, 25))
    
    # Color by success rate
    pal <- colorNumeric(
      palette = c("#e040fb", "#ffd166", "#06d6a0"),
      domain  = c(0, 100)
    )
    
    leafletProxy("pad_map") %>%
      clearMarkers() %>%
      clearShapes() %>%
      addCircleMarkers(
        data        = data,
        lng         = ~Longitude,
        lat         = ~Latitude,
        radius      = ~radius,
        color       = ~pal(success_rate),
        fillColor   = ~pal(success_rate),
        fillOpacity = 0.7,
        weight      = 1,
        opacity     = 0.9,
        label       = ~paste0(Pad_name, " (", n_missions, " launches)"),
        popup       = ~paste0(
          "<div style='font-family:IBM Plex Mono; background:#050810; color:#e8f4ff;
                        padding:12px; border:1px solid #00c8ff; border-radius:8px; min-width:200px;'>",
          "<b style='color:#00c8ff; font-size:0.85rem;'>", Pad_name, "</b><br><br>",
          "<span style='color:#7a9bbf;'>MISSIONS:</span> ", n_missions, "<br>",
          "<span style='color:#7a9bbf;'>SUCCESS RATE:</span> <span style='color:#06d6a0;'>",
          success_rate, "%</span><br>",
          "<span style='color:#7a9bbf;'>FIRST LAUNCH:</span> ", first_launch, "<br>",
          "<span style='color:#7a9bbf;'>LAST LAUNCH:</span>  ", last_launch, "<br>",
          "<span style='color:#7a9bbf;'>AGENCIES:</span> ",
          substr(agencies, 1, 60), ifelse(nchar(agencies) > 60, "...", ""),
          "</div>"
        ),
        layerId = ~as.character(Pads_id)
      ) %>%
      addLegend(
        position = "bottomright",
        pal      = pal,
        values   = data$success_rate,
        title    = "Success Rate %",
        opacity  = 0.8,
        labFormat = labelFormat(suffix = "%")
      )
  })
  
  # --- 8. FEEDBACK ---
  output$feedback_ack <- renderUI(NULL)
  observeEvent(input$submit_feedback, {
    output$feedback_ack <- renderUI(
      tags$p(style = "font-size: 0.72rem; color: #06d6a0; font-family: 'IBM Plex Mono'; margin-top: 8px;",
             "✓ FEEDBACK TRANSMITTED")
    )
  })
}