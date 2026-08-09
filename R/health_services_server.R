# Health Services Module Server
# Author: Cavin Otieno

healthServicesTabServer <- function(id, health_services_data, county_list, facility_levels) {
  moduleServer(id, function(input, output, session) {

    # Reactive data based on filters
    filtered_data <- reactive({
      req(health_services_data)

      data <- health_services_data

      # Filter by selected service
      if (!is.null(input$selected_service)) {
        data <- data %>% filter(service_category == input$selected_service)
      }

      # Filter by owner
      if (!is.null(input$owner_filter) && length(input$owner_filter) > 0) {
        data <- data %>% filter(owner %in% input$owner_filter)
      }

      # Filter by level
      if (!is.null(input$level_filter) && input$level_filter != "All Levels") {
        data <- data %>% filter(facility_level == input$level_filter)
      }

      # Filter by county
      if (!is.null(input$county_filter) && input$county_filter != "All Counties") {
        data <- data %>% filter(county == input$county_filter)
      }

      data
    })

    # Service-specific categories UI
    output$service_categories <- renderUI({
      ns <- session$ns

      service_categories <- switch(input$selected_service,
        "primary_health" = c(
          "Outpatient Services" = "outpatient",
          "Basic Maternity Services" = "basic_maternity",
          "Comprehensive Maternity Services" = "comprehensive_maternity",
          "Newborn Care Services" = "newborn_care"
        ),
        "inpatient" = c(
          "General Inpatient" = "general_inpatient",
          "Pediatric Inpatient" = "pediatric_inpatient",
          "Maternal Inpatient" = "maternal_inpatient"
        ),
        "specialized" = c(
          "Medical Specialties" = "medical",
          "Surgical Specialties" = "surgical",
          "Pediatric Specialties" = "pediatric_spec"
        ),
        "laboratory" = c(
          "Basic Laboratory" = "basic_lab",
          "Advanced Laboratory" = "advanced_lab"
        ),
        "mortuary" = c(
          "Mortuary Services" = "mortuary_services"
        ),
        "pharmacy" = c(
          "Outpatient Pharmacy" = "outpatient_pharmacy",
          "Inpatient Pharmacy" = "inpatient_pharmacy"
        ),
        "radiology" = c(
          "X-Ray Services" = "xray",
          "Ultrasound Services" = "ultrasound",
          "CT Scan Services" = "ct_scan"
        ),
        "critical_care" = c(
          "ICU Services" = "icu",
          "HDU Services" = "hdu"
        ),
        "renal" = c(
          "Dialysis Services" = "dialysis"
        ),
        "ent" = c(
          "ENT Services" = "ent_services"
        ),
        "eye" = c(
          "Eye Services" = "eye_services"
        ),
        "theatre" = c(
          "Minor Theatre" = "minor_theatre",
          "Major Theatre" = "major_theatre"
        ),
        "rehabilitation" = c(
          "Physiotherapy" = "physiotherapy",
          "Occupational Therapy" = "occupational_therapy"
        )
      )

      div(
        class = "row",
        style = "margin-bottom: 20px;",
        div(
          class = "col-md-12",
          radioButtons(
            ns("service_subcategory"),
            "Select Service:",
            choices = service_categories,
            selected = service_categories[1]
          )
        )
      )
    })

    # Percentage offering service
    output$pct_offering <- renderText({
      data <- filtered_data()
      total_facilities <- nrow(health_services_data)
      offering_count <- nrow(data %>% filter(offers_service == TRUE))

      pct <- round((offering_count / total_facilities) * 100, 0)
      paste0(pct, "% (", format(offering_count, big.mark = ","), " of ", format(total_facilities, big.mark = ","), ")")
    })

    # Percentage with adequate readiness
    output$pct_ready <- renderText({
      data <- filtered_data()
      offering_count <- nrow(data %>% filter(offers_service == TRUE))
      ready_count <- nrow(data %>% filter(offers_service == TRUE & service_ready == TRUE))

      pct <- round((ready_count / offering_count) * 100, 0)
      paste0(pct, "% (", format(ready_count, big.mark = ","), " of ", format(offering_count, big.mark = ","), ")")
    })

    # Key insight text
    output$key_insight <- renderText({
      data <- filtered_data()

      # Find leading and lowest counties
      county_stats <- data %>%
        group_by(county) %>%
        summarise(
          total = n(),
          ready = sum(service_ready == TRUE, na.rm = TRUE),
          pct_ready = round((ready / total) * 100, 0)
        ) %>%
        arrange(desc(pct_ready))

      if (nrow(county_stats) > 0) {
        leading <- county_stats %>% slice(1)
        lowest <- county_stats %>% slice(n())

        insight <- paste0(
          leading$county, " County leads in service readiness with ", leading$pct_ready, "%. "
        )

        if (lowest$pct_ready > 0) {
          insight <- paste0(insight, lowest$county, " County has the lowest readiness at ", lowest$pct_ready, "%.")
        } else {
          insight <- paste0(insight, lowest$county, " County has no facilities ready to offer this service.")
        }

        insight
      } else {
        "Insufficient data to generate insights."
      }
    })

    # Service types chart
    output$service_types_chart <- renderPlotly({
      data <- filtered_data()

      # Group by service type
      service_summary <- data %>%
        group_by(service_type) %>%
        summarise(
          total = n(),
          ready = sum(service_ready == TRUE, na.rm = TRUE)
        ) %>%
        mutate(pct_ready = round((ready / total) * 100, 0))

      plot_ly(
        data = service_summary,
        x = ~reorder(service_type, -total),
        y = ~total,
        type = "bar",
        name = "Total Facilities",
        marker = list(color = "#2E86AB")
      ) %>%
        add_trace(
          y = ~ready,
          name = "Service Ready",
          marker = list(color = "#28A745")
        ) %>%
        layout(
          title = "Service Types Offered vs Ready",
          xaxis = list(title = "Service Type", tickangle = -45),
          yaxis = list(title = "Number of Facilities"),
          barmode = "group",
          hovermode = "x unified",
          legend = list(title = list(text = "<b>Legend</b>")),
          margin = list(b = 100)
        )
    })

    # County readiness chart
    output$county_readiness_chart <- renderPlotly({
      data <- filtered_data()

      county_summary <- data %>%
        group_by(county) %>%
        summarise(
          total = n(),
          ready = sum(service_ready == TRUE, na.rm = TRUE)
        ) %>%
        mutate(pct_ready = round((ready / total) * 100, 0)) %>%
        arrange(desc(pct_ready)) %>%
        head(15)

      plot_ly(
        data = county_summary,
        x = ~pct_ready,
        y = ~reorder(county, pct_ready),
        type = "bar",
        orientation = "h",
        marker = list(
          color = ~pct_ready,
          colorscale = "RdYlGn",
          cmin = 0,
          cmax = 100
        ),
        text = ~paste0(pct_ready, "%"),
        textposition = "outside"
      ) %>%
        layout(
          title = "Service Readiness by County (%)",
          xaxis = list(title = "Service Readiness (%)", range = c(0, 100)),
          yaxis = list(title = ""),
          hovermode = "y unified"
        )
    })

    # County table
    output$county_table <- DT::renderDataTable({
      data <- filtered_data()

      county_summary <- data %>%
        group_by(county) %>%
        summarise(
          `Total Facilities` = n(),
          `Offering Service` = sum(offers_service == TRUE, na.rm = TRUE),
          `Service Ready` = sum(service_ready == TRUE, na.rm = TRUE),
          `Readiness %` = round((`Service Ready` / `Offering Service`) * 100, 0)
        ) %>%
        arrange(desc(`Readiness %`))

      DT::datatable(
        county_summary,
        options = list(
          pageLength = 10,
          dom = "Bfrtip",
          buttons = c("copy", "csv", "excel"),
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })

    # Services map
    output$services_map <- renderLeaflet({
      data <- filtered_data()

      # Filter facilities that offer the service
      map_data <- data %>% filter(offers_service == TRUE & !is.na(lat) & !is.na(lon))

      leaflet() %>%
        addTiles() %>%
        addMarkers(
          data = map_data,
          lng = ~lon,
          lat = ~lat,
          clusterOptions = markerClusterOptions(),
          popup = ~paste0(
            "<strong>", facility_name, "</strong><br/>",
            "Owner: ", owner, "<br/>",
            "Level: ", facility_level, "<br/>",
            "County: ", county, "<br/>",
            "Service Ready: ", ifelse(service_ready == TRUE, "Yes", "No")
          )
        ) %>%
        setView(lng = 37.9062, lat = -0.0236, zoom = 6)
    })

    # Gap metrics
    output$gap_infrastructure <- renderText({
      data <- filtered_data() %>% filter(offers_service == TRUE)
      total <- nrow(data)
      gap_count <- nrow(data %>% filter(infra_gap == TRUE))
      paste0(gap_count, " (", round((gap_count / total) * 100, 0), "%)")
    })

    output$gap_personnel <- renderText({
      data <- filtered_data() %>% filter(offers_service == TRUE)
      total <- nrow(data)
      gap_count <- nrow(data %>% filter(personnel_gap == TRUE))
      paste0(gap_count, " (", round((gap_count / total) * 100, 0), "%)")
    })

    output$gap_equipment <- renderText({
      data <- filtered_data() %>% filter(offers_service == TRUE)
      total <- nrow(data)
      gap_count <- nrow(data %>% filter(equipment_gap == TRUE))
      paste0(gap_count, " (", round((gap_count / total) * 100, 0), "%)")
    })

    # Infrastructure gaps chart
    output$infra_gaps_chart <- renderPlotly({
      data <- filtered_data()

      infra_summary <- data %>%
        filter(offers_service == TRUE) %>%
        group_by(county) %>%
        summarise(gap_count = sum(infra_gap == TRUE, na.rm = TRUE)) %>%
        arrange(desc(gap_count)) %>%
        head(10)

      plot_ly(
        data = infra_summary,
        x = ~gap_count,
        y = ~reorder(county, gap_count),
        type = "bar",
        orientation = "h",
        marker = list(color = "#FF9800")
      ) %>%
        layout(
          title = "Infrastructure Gaps",
          xaxis = list(title = "Number of Facilities"),
          yaxis = list(title = "")
        )
    })

    # Personnel gaps chart
    output$personnel_gaps_chart <- renderPlotly({
      data <- filtered_data()

      personnel_summary <- data %>%
        filter(offers_service == TRUE) %>%
        group_by(county) %>%
        summarise(gap_count = sum(personnel_gap == TRUE, na.rm = TRUE)) %>%
        arrange(desc(gap_count)) %>%
        head(10)

      plot_ly(
        data = personnel_summary,
        x = ~gap_count,
        y = ~reorder(county, gap_count),
        type = "bar",
        orientation = "h",
        marker = list(color = "#E91E63")
      ) %>%
        layout(
          title = "Personnel Gaps",
          xaxis = list(title = "Number of Facilities"),
          yaxis = list(title = "")
        )
    })

    # Gaps table
    output$gaps_table <- DT::renderDataTable({
      data <- filtered_data()

      gaps_summary <- data %>%
        filter(offers_service == TRUE) %>%
        mutate(
          `Infra Gap` = ifelse(infra_gap == TRUE, "Yes", "No"),
          `Personnel Gap` = ifelse(personnel_gap == TRUE, "Yes", "No"),
          `Equipment Gap` = ifelse(equipment_gap == TRUE, "Yes", "No")
        ) %>%
        select(
          `Facility Name` = facility_name,
          County = county,
          Owner = owner,
          Level = facility_level,
          `Infra Gap`,
          `Personnel Gap`,
          `Equipment Gap`
        )

      DT::datatable(
        gaps_summary,
        options = list(
          pageLength = 15,
          dom = "Bfrtip",
          buttons = c("copy", "csv", "excel"),
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })
  })
}
