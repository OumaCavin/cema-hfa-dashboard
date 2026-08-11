# Infection Prevention Module Server
# Author: Cavin Otieno

infectionPreventionTabServer <- function(id, ipc_data, county_list) {
  moduleServer(id, function(input, output, session) {

    # Indicator names mapping
    indicator_names <- list(
      water_soap = "Water and soap available",
      alcohol_rub = "Alcohol-based hand rub",
      hand_hygiene_posters = "Hand hygiene posters displayed",
      waste_segregation = "Waste segregation in place",
      sharps_containers = "Sharps containers available",
      sharps_disposal = "Safe final disposal of sharps",
      cleaning_equipment = "Cleaning equipment available",
      disinfectants = "Disinfectants available",
      ppe_available = "PPE always available",
      masks_gloves = "Masks and gloves used",
      autoclave = "Autoclave available",
      sterile_storage = "Sterile equipment storage",
      safety_boxes = "Safety boxes for needles",
      recapping_policy = "Recapping prevention policy"
    )

    # Reactive filtered data
    filtered_data <- reactive({
      req(ipc_data)

      data <- ipc_data

      # Filter by indicator
      if (!is.null(input$indicator_filter)) {
        indicator <- input$indicator_filter
        data <- data %>% filter(indicator_code == indicator)
      }

      data
    })

    # National chart
    output$national_chart <- renderPlotly({
      data <- ipc_data

      national_summary <- data %>%
        group_by(indicator_name) %>%
        summarise(
          proportion = mean(proportion, na.rm = TRUE)
        ) %>%
        arrange(desc(proportion))

      selected_name <- ifelse(
        is.null(input$indicator_filter),
        "Water and soap available",
        indicator_names[[input$indicator_filter]]
      )

      plot_ly(
        data = national_summary,
        x = ~proportion,
        y = ~reorder(indicator_name, proportion),
        type = "bar",
        orientation = "h",
        marker = list(
          color = ifelse(national_summary$indicator_name == selected_name, "#1565C0", "#64B5F6")
        ),
        text = ~paste0(round(proportion, 0), "%"),
        textposition = "outside"
      ) %>%
        layout(
          title = "Nationwide Infection Prevention Indicators",
          xaxis = list(
            title = "Proportion (%)",
            range = c(0, 100),
            ticksuffix = "%"
          ),
          yaxis = list(title = ""),
          margin = list(l = 250, r = 50, t = 60, b = 50),
          height = 500
        )
    })

    # County chart
    output$county_chart <- renderPlotly({
      data <- filtered_data()

      county_summary <- data %>%
        group_by(county) %>%
        summarise(
          proportion = mean(proportion, na.rm = TRUE)
        ) %>%
        arrange(desc(proportion))

      plot_ly(
        data = county_summary,
        x = ~proportion,
        y = ~reorder(county, proportion),
        type = "bar",
        orientation = "h",
        marker = list(color = "#2E86AB"),
        text = ~paste0(round(proportion, 0), "%"),
        textposition = "outside"
      ) %>%
        layout(
          title = "County-Level Infection Prevention Performance",
          xaxis = list(
            title = "Proportion (%)",
            range = c(0, 100),
            ticksuffix = "%"
          ),
          yaxis = list(title = ""),
          margin = list(l = 150, r = 50, t = 60, b = 50),
          height = 500
        )
    })

    # Summary statistics
    output$avg_national <- renderText({
      data <- filtered_data()
      avg <- round(mean(data$proportion, na.rm = TRUE), 1)
      paste0(avg, "%")
    })

    output$best_county <- renderText({
      data <- filtered_data()
      county_summary <- data %>%
        group_by(county) %>%
        summarise(avg = mean(proportion, na.rm = TRUE)) %>%
        arrange(desc(avg))
      if (nrow(county_summary) > 0) {
        best <- county_summary %>% slice(1)
        paste0(best$county, " (", round(best$avg, 0), "%)")
      } else {
        "N/A"
      }
    })

    output$worst_county <- renderText({
      data <- filtered_data()
      county_summary <- data %>%
        group_by(county) %>%
        summarise(avg = mean(proportion, na.rm = TRUE)) %>%
        arrange(avg)
      if (nrow(county_summary) > 0) {
        worst <- county_summary %>% slice(1)
        paste0(worst$county, " (", round(worst$avg, 0), "%)")
      } else {
        "N/A"
      }
    })

    # County table
    output$county_table <- DT::renderDataTable({
      data <- filtered_data()

      county_data <- data %>%
        group_by(county) %>%
        summarise(
          `Proportion (%)` = round(mean(proportion, na.rm = TRUE), 1),
          `Compliance Score` = round(mean(proportion, na.rm = TRUE), 0)
        ) %>%
        arrange(desc(`Proportion (%)`))

      DT::datatable(
        county_data,
        options = list(
          pageLength = 20,
          dom = "Bfrtip",
          buttons = c("copy", "csv", "excel"),
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })
  })
}
