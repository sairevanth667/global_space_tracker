server <- function(input, output, session) {
  
  # --- 1. INITIALIZATION & DROPDOWNS ---
  # These must run first to populate the UI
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
  
  # Overview Comparison Data
  filtered_comp_data <- reactive({
    req(input$overview_years, input$agency_1)
    data <- full_data %>% filter(Year >= input$overview_years[1], Year <= input$overview_years[2])
    selected <- input$agency_1
    if (input$btn_compare %% 2 != 0 && !is.null(input$agency_2) && input$agency_2 != "") {
      selected <- c(selected, input$agency_2)
    }
    data %>% filter(Agency_name %in% selected)
  })
  
  # Deep Dive Single Agency Data
  deep_data <- reactive({
    req(input$deep_agency)
    full_data %>% filter(Agency_name == input$deep_agency)
  })
  
  # --- 3. HELPERS ---
  
  render_fact_box <- function(label, value, label_color = "#007bff") {
    div(
      tags$small(label, style = paste0("color: ", label_color, "; font-weight: bold; text-transform: uppercase;")),
      h4(ifelse(is.null(value) || is.na(value) || value == "", "N/A", value), 
         style = "margin-top: 5px; color: #212529; font-weight: bold;") 
    )
  }
  
  get_meta <- reactive({
    req(input$deep_agency)
    meta <- agency_metadata[agency_metadata$Agency_name == input$deep_agency, ]
    if(nrow(meta) == 0) return(NULL)
    meta
  })
  
  # --- 4. OUTPUTS: OVERVIEW TAB (THE 9 PLOTS) ---
  
  output$success_gauge <- renderPlotly({
    req(filtered_comp_data())
    stats <- filtered_comp_data() %>%
      group_by(Agency_name) %>%
      summarise(rate = round(mean(as.numeric(grepl("Success", Status, ignore.case = TRUE)), na.rm = TRUE) * 100, 1))
    
    fig <- plot_ly()
    for(i in seq_len(nrow(stats))) {
      fig <- fig %>% add_trace(type = "indicator", mode = "gauge+number", value = stats$rate[i],
                               number = list(suffix = "%", font = list(size = 35)),
                               title = list(text = stats$Agency_name[i], font = list(size = 14)),
                               gauge = list(axis = list(range = list(NULL, 100)), bar = list(color = "#00f2ff")),
                               domain = list(row = 0, column = i-1))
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
    
    # Use sub-title for Agency Name as we discussed
    agency_display <- paste(unique(plot_data$Agency_name), collapse = " vs ")
    ggplotly(p) %>% layout(annotations = list(text = paste("Agency:", agency_display), xref="paper", yref="paper", x=0.5, y=1.1, showarrow=F))
  })
  
  output$market_share <- renderPlotly({
    req(filtered_comp_data())
    plot_ly(filtered_comp_data() %>% count(Agency_name), labels = ~Agency_name, values = ~n, type = "pie") %>%
      layout(paper_bgcolor = "transparent")
  })
  
  output$timeline_plot <- renderPlotly({
    req(filtered_comp_data())
    
    # 1. Clean data and ensure valid numeric Years
    plot_data <- filtered_comp_data() %>%
      mutate(Year_Num = as.numeric(as.character(Year))) %>%
      filter(!is.na(Year_Num)) %>% # Prevents plotting errors
      count(Year_Num, Agency_name)
    
    # 2. Add 'group' to ensure lines connect
    p <- ggplot(plot_data, aes(x = Year_Num, y = n, color = Agency_name, group = Agency_name)) +
      geom_line(linewidth = 1) + # 'size' is deprecated in newer ggplot2; use 'linewidth'
      geom_point(size = 1.5, alpha = 0.6) + # Points make line-less years visible
      scale_x_continuous(breaks = scales::pretty_breaks(n = 6)) + 
      theme_minimal() +
      labs(x = "Launch Year", y = "Count") +
      scale_color_manual(values = c("#00f2ff", "#ff00ff")) # Match your neon theme
    
    # 3. Apply the 'clutter-free' layout
    ggplotly(p) %>% 
      layout(
        xaxis = list(automargin = TRUE, tickangle = 45), 
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.3),
        margin = list(b = 80, t = 20) 
      )
  })
  
  output$orbit_plot <- renderPlotly({
    req(filtered_comp_data())
    p <- ggplot(filtered_comp_data(), aes(y = Orbit, fill = Agency_name)) +
      geom_bar(position = "dodge") + theme_minimal() + theme(axis.text.y = element_text(size = 8))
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
    req(filtered_comp_data()) # Ensure data exists
    
    # 1. Prepare and Clean the Data
    raw_growth <- filtered_comp_data() %>%
      mutate(Year_Clean = as.numeric(as.character(Year))) %>%
      filter(!is.na(Year_Clean))
    
    # SAFETY CHECK: Only complete the sequence if there's more than 1 year
    if (length(unique(raw_growth$Year_Clean)) > 1) {
      growth_data <- raw_growth %>%
        count(Year_Clean, Agency_name) %>%
        tidyr::complete(Year_Clean = tidyr::full_seq(Year_Clean, 1), 
                        Agency_name, fill = list(n = 0))
    } else {
      growth_data <- raw_growth %>% count(Year_Clean, Agency_name)
    }
    
    # 2. Build the Plot
    p <- ggplot(growth_data, aes(x = Year_Clean, y = n, fill = Agency_name)) +
      # 'stack' is often better for growth plots to see combined volume
      geom_area(alpha = 0.6, position = "stack", color = "white", size = 0.2) + 
      theme_minimal() +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 5)) +
      labs(x = "Year", y = "Launch Volume") +
      scale_fill_manual(values = c("#00f2ff", "#ff00ff"))
    
    # 3. Convert to Plotly
    ggplotly(p) %>% 
      layout(
        paper_bgcolor = "transparent",
        plot_bgcolor = "transparent",
        # Changed from white to dark gray for visibility on white cards
        font = list(color = "#212529"), 
        xaxis = list(gridcolor = "rgba(0,0,0,0.1)"),
        yaxis = list(gridcolor = "rgba(0,0,0,0.1)"),
        showlegend = FALSE
      )
  })
  output$mission_log <- renderDataTable({
    req(filtered_comp_data())
    filtered_comp_data() %>% select(Date = Launch_date, Agency = Agency_name, Mission = Mission_name, Status) %>% arrange(desc(Date))
  }, options = list(pageLength = 5, scrollX = TRUE))
  
  # --- 5. OUTPUTS: DEEP DIVE ---
  
  output$agency_logo_display <- renderUI({
    req(input$deep_agency)
    logo_map <- c("National Aeronautics and Space Administration" = "nasa.png", "Indian Space Research Organization" = "isro.png")
    selected_logo <- logo_map[input$deep_agency]
    if (is.na(selected_logo)) return(icon("rocket", style = "font-size: 4rem;"))
    tags$img(src = selected_logo, height = "120px", style = "display: block; margin: auto;")
  })
  
  output$info_est_year <- renderUI({ render_fact_box("ESTABLISHED", get_meta()$Est_Year) })
  output$info_budget <- renderUI({ render_fact_box("ANNUAL BUDGET", get_meta()$Budget) })
  output$info_head <- renderUI({ render_fact_box("AGENCY HEAD", get_meta()$Head) })
  output$info_type <- renderUI({ render_fact_box("OWNERSHIP TYPE", get_meta()$Type) })
  output$info_spaceport <- renderUI({ render_fact_box("PRIMARY SPACEPORT", get_meta()$Spaceport) })
  
  output$info_reliable_rocket <- renderUI({
    req(deep_data())
    rel <- deep_data() %>% group_by(Rockets_name) %>% summarise(rate = mean(grepl("Success", Status, ignore.case=T)), n=n()) %>%
      filter(n > 3) %>% slice_max(rate, n = 1, with_ties = F) %>% pull(Rockets_name)
    render_fact_box("TOP ROCKET", rel, label_color = "#ff00ff")
  })
  
  output$deep_mission_table <- renderDataTable({
    req(deep_data())
    deep_data() %>% select(Date = Launch_date, Mission = Mission_name, Rocket = Rockets_name, Orbit, Status) %>% arrange(desc(Date))
  }, options = list(pageLength = 10, scrollX = TRUE), style = "bootstrap")
  
  output$deep_rocket_stats <- renderPlotly({
    req(deep_data())
    p <- ggplot(deep_data(), aes(y = Rockets_name, fill = Status)) + geom_bar() + theme_minimal()
    ggplotly(p) %>% layout(showlegend = FALSE, margin = list(l = 100))
  })
  
  output$deep_success_heatmap <- renderPlotly({
    req(deep_data())
    heat <- deep_data() %>% mutate(M = format(as.Date(Launch_date), "%m")) %>% count(Year, M)
    p <- ggplot(heat, aes(x = Year, y = M, fill = n)) + geom_tile(color = "white") +
      scale_fill_gradient(low = "#1a1a1a", high = "#00f2ff") + theme_minimal()
    ggplotly(p)
  })
  
  # --- 6. OUTPUTS: ISS TRACKER (ISOLATED) ---
  
  iss_timer <- reactiveTimer(5000)
  crew_timer <- reactiveTimer(30000)
  
  iss_live_data <- reactive({
    iss_timer()
    
    
    suppressWarnings({
      tryCatch({
        jsonlite::fromJSON("http://api.open-notify.org/iss-now.json")
      }, 
      error = function(e) {
        # If connection fails, return NULL silently
        return(NULL) 
      })
    })
  })
  
  iss_crew_data <- reactive({
    crew_timer()
    tryCatch({ 
      raw <- jsonlite::fromJSON("http://api.open-notify.org/astros.json")
      as.data.frame(raw$people) %>% filter(craft == "ISS")
    }, error = function(e) NULL)
  })
  
  output$iss_map <- renderLeaflet({
    leaflet() %>% addProviderTiles(providers$CartoDB.DarkMatter) %>% setView(0, 0, 2)
  })
  
  observe({
    data <- iss_live_data()
    
    
    req(data) 
    
    lon <- as.numeric(data$iss_position$longitude)
    lat <- as.numeric(data$iss_position$latitude)
    
    leafletProxy("iss_map") %>%
      clearMarkers() %>%
      addCircleMarkers(lng = lon, lat = lat, color = "#00f2ff", radius = 8)
  })
  
  output$iss_crew_list <- renderUI({
    req(iss_crew_data())
    tagList(
      h6("CURRENT EXPEDITION", style = "color: #00f2ff; font-weight: bold;"),
      tags$ul(style = "list-style-type: none; padding-left: 0;",
              lapply(iss_crew_data()$name, function(p) {
                tags$li(shiny::icon("user-astronaut", style = "color: #ff00ff;"), span(p, style = "color: white;"))
              }))
    )
  })
  
  output$iss_velocity_kpi <- renderUI({ render_fact_box("VELOCITY", "27,600 km/h", "#00f2ff") })
  output$iss_altitude_kpi <- renderUI({ render_fact_box("ALTITUDE", "408 km", "#00f2ff") })
  
} 