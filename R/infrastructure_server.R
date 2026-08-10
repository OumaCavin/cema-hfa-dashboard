# Health Facility Infrastructure Module Server
# Author: Cavin Otieno

infrastructureTabServer <- function(id, infra_data, county_list, facility_levels) {
  moduleServer(id, function(input, output, session) {

    # Reactive data based on filters
    filtered_data <- reactive({
      req(infra_data)

      data <- infra_data

      # Filter by selected category
      if (!is.null(input$selected_infra_category)) {
        data <- data %>% filter(infrastructure_category == input$selected_infra_category)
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

    # Percentage available
    output$pct_available <- renderText({
      data <- filtered_data()
      total_facilities <- nrow(infra_data)
      available_count <- nrow(data %>% filter(available == TRUE))

      pct <- round((available_count / total_facilities) * 100, 0)
      paste0(pct, "% (", format(available_count, big.mark = ","), " of ", format(total_facilities, big.mark = ","), ")")
    })

    # Percentage adequate
    output$pct_adequate <- renderText({
      data <- filtered_data()
      available_count <- nrow(data %>% filter(available == TRUE))
      adequate_count <- nrow(data %>% filter(available == TRUE & adequate == TRUE))

      pct <- round((adequate_count / available_count) * 100, 0)
      paste0(pct, "% (", format(adequate_count, big.mark = ","), " of ", format(available_count, big.mark = ","), ")")
    })

    # Key insight text
    output$key_insight <- renderText({
      data <- filtered_data()

      county_stats <- data %>%
        group_by(county) %>%
        summarise(
          total = n(),
          adequate = sum(adequate == TRUE, na.rm = TRUE),
          pct_adequate = round((adequate / total) * 100, 0)
        ) %>%
        arrange(desc(pct_adequate))

      if (nrow(county_stats) > 0) {
        leading <- county_stats %>% slice(1)
        paste0(leading$county, " County leads with ", leading$pct_adequate, "% adequate infrastructure.")
      } else {
        "Insufficient data to generate insights."
      }
    })

    # Infrastructure items chart
    output$infra_items_chart <- renderPlotly({
      data <- filtered_data()

      item_summary <- data %>%
        group_by(item_name) %>%
        summarise(
          total = n(),
          available = sum(available == TRUE, na.rm = TRUE),
          adequate = sum(adequate == TRUE, na.rm = TRUE)
        ) %>%
        mutate(
          pct_available = round((available / total) * 100, 0),
          pct_adequate = round((adequate / total) * 100, 0)
        ) %>%
        arrange(desc(pct_available))

      plot_ly(
        data = item_summary,
        x = ~pct_available,
        y = ~reorder(item_name, pct_available),
        type = "bar",
        orientation = "h",
        marker = list(color = "#2E86AB"),
        text = ~paste0(pct_available, "%"),
        textposition = "outside"
      ) %>%
        layout(
          title = "Infrastructure Item Availability (%)",
          xaxis = list(title = "Percentage (%)", range = c(0, 100)),
          yaxis = list(title = ""),
          hovermode = "y unified"
        )
    })

    # County comparison chart
    output$county_comparison_chart <- renderPlotly({
      data <- filtered_data()

      county_summary <- data %>%
        group_by(county) %>%
        summarise(
          total = n(),
          available = sum(available == TRUE, na.rm = TRUE),
          adequate = sum(adequate == TRUE, na.rm = TRUE)
        ) %>%
        mutate(
          pct_available = round((available / total) * 100, 0),
          pct_adequate = round((adequate / total) * 100, 0)
        ) %>%
        arrange(desc(pct_available)) %>%
        head(20)

      plot_ly(
        data = county_summary
      ) %>%
        add_trace(
          x = ~pct_available,
          y = ~reorder(county, pct_available),
          type = "bar",
          orientation = "h",
          name = "Available",
          marker = list(color = "#2E86AB")
        ) %>%
        add_trace(
          x = ~pct_adequate,
          y = ~reorder(county, pct_available),
          type = "bar",
          orientation = "h",
          name = "Adequate",
          marker = list(color = "#C62828")
        ) %>%
        layout(
          title = "County Infrastructure Comparison",
          xaxis = list(title = "Percentage (%)", range = c(0, 100)),
          yaxis = list(title = ""),
          barmode = "group",
          hovermode = "y unified",
          legend = list(title = list(text = "<b>Status</b>"))
        )
    })

    # County infrastructure table
    output$county_infra_table <- DT::renderDataTable({
      data <- filtered_data()

      county_summary <- data %>%
        group_by(county) %>%
        summarise(
          `Total Facilities` = n(),
          `Available` = sum(available == TRUE, na.rm = TRUE),
          `Adequate` = sum(adequate == TRUE, na.rm = TRUE),
          `Availability %` = round((`Available` / `Total Facilities`) * 100, 0),
          `Adequacy %` = round((`Adequate` / `Total Facilities`) * 100, 0)
        ) %>%
        arrange(desc(`Adequacy %`))

      DT::datatable(
        county_summary,
        options = list(
          pageLength = 15,
          dom = "Bfrtip",
          buttons = c("copy", "csv", "excel"),
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })

    # Infrastructure map
    output$infra_map <- renderLeaflet({
      data <- filtered_data()

      map_data <- data %>%
        filter(!is.na(lat) & !is.na(lon)) %>%
        mutate(
          readiness = case_when(
            adequate == TRUE ~ "High",
            available == TRUE ~ "Medium",
            TRUE ~ "Low"
          ),
          color = case_when(
            readiness == "High" ~ "#388E3C",
            readiness == "Medium" ~ "#F57C00",
            TRUE ~ "#B71C1C"
          )
        )

      leaflet() %>%
        addTiles() %>%
        addCircleMarkers(
          data = map_data,
          lng = ~lon,
          lat = ~lat,
          radius = 8,
          color = ~color,
          popup = ~paste0(
            "<strong>", facility_name, "</strong><br/>",
            "County: ", county, "<br/>",
            "Category: ", infrastructure_category, "<br/>",
            "Status: ", readiness
          )
        ) %>%
        setView(lng = 37.9062, lat = -0.0236, zoom = 6)
    })

    # Gap metrics
    output$gap_count <- renderText({
      data <- filtered_data()
      gap_count <- nrow(data %>% filter(adequate == FALSE))
      total <- nrow(data)
      paste0(format(gap_count, big.mark = ","), " (", round((gap_count / total) * 100, 0), "%)")
    })

    output$critical_gap_count <- renderText({
      data <- filtered_data()
      critical <- nrow(data %>% filter(adequate == FALSE & available == TRUE))
      paste0(format(critical, big.mark = ","))
    })

    output$avg_gap_score <- renderText({
      data <- filtered_data()
      avg_score <- round(mean(data$gap_score, na.rm = TRUE), 1)
      paste0(avg_score, "%")
    })

    # Gap items chart
    output$gap_items_chart <- renderPlotly({
      data <- filtered_data()

      gap_summary <- data %>%
        filter(adequate == FALSE) %>%
        group_by(item_name) %>%
        summarise(gap_count = n()) %>%
        arrange(desc(gap_count)) %>%
        head(10)

      plot_ly(
        data = gap_summary,
        x = ~gap_count,
        y = ~reorder(item_name, gap_count),
        type = "bar",
        orientation = "h",
        marker = list(color = "#FF9800")
      ) %>%
        layout(
          title = "Top Infrastructure Gaps by Item",
          xaxis = list(title = "Number of Facilities"),
          yaxis = list(title = "")
        )
    })

    # Gap counties chart
    output$gap_counties_chart <- renderPlotly({
      data <- filtered_data()

      gap_counties <- data %>%
        filter(adequate == FALSE) %>%
        group_by(county) %>%
        summarise(gap_count = n()) %>%
        arrange(desc(gap_count)) %>%
        head(15)

      plot_ly(
        data = gap_counties,
        x = ~gap_count,
        y = ~reorder(county, gap_count),
        type = "bar",
        orientation = "h",
        marker = list(color = "#E91E63")
      ) %>%
        layout(
          title = "Top Counties with Infrastructure Gaps",
          xaxis = list(title = "Number of Facilities"),
          yaxis = list(title = "")
        )
    })

    # Gaps table
    output$gaps_table <- DT::renderDataTable({
      data <- filtered_data()

      gaps_data <- data %>%
        filter(adequate == FALSE) %>%
        select(
          `Facility Name` = facility_name,
          County = county,
          Owner = owner,
          Level = facility_level,
          Category = infrastructure_category,
          `Item` = item_name,
          `Gap Score` = gap_score
        )

      DT::datatable(
        gaps_data,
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
