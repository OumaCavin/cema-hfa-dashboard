# Basic Amenities Module Server
# Author: Cavin Otieno

basicAmenitiesTabServer <- function(id, amenities_data, county_list) {
  moduleServer(id, function(input, output, session) {

    # Get indicator names mapping
    indicator_names <- list(
      power_source = "Reliable power source",
      security = "Security mechanism in place",
      water_source = "Reliable water source",
      dhis = "Report through DHIS",
      signage = "Adequate signage",
      handwashing = "Handwashing proximity",
      gender_ablution = "Gender ablution",
      staff_toilets = "Adequate staff toilets",
      service_charter = "Service charter",
      fire_control = "Fire control mechanism",
      license = "License displayed",
      disability_access = "Disability friendly infrastructure",
      disaster_team = "Disaster team",
      emergency_plan = "Disaster/Emergency management plan",
      backup_power = "Backup power supply",
      nhif = "NHIF registered/Accredited",
      ehrs = "Electronic health information system",
      staff_quarters = "Staff quarters",
      public_health_office = "Public health office",
      gbv_room = "GBV case management room",
      oncall_rooms = "On call duty rooms",
      training_centre = "Training centre for medical specialist"
    )

    # Reactive filtered data
    filtered_data <- reactive({
      req(amenities_data)

      data <- amenities_data

      # Filter by indicator
      if (!is.null(input$indicator_filter)) {
        indicator <- input$indicator_filter
        data <- data %>% filter(indicator_code == indicator)
      }

      data
    })

    # National chart
    output$national_chart <- renderPlotly({
      data <- amenities_data

      # Get national averages for all indicators
      national_summary <- data %>%
        group_by(indicator_name) %>%
        summarise(
          proportion = mean(proportion, na.rm = TRUE)
        ) %>%
        arrange(desc(proportion))

      # Get selected indicator name
      selected_name <- ifelse(
        is.null(input$indicator_filter),
        "Electronic health information system",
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
        textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>%{x:.1f}%<extra></extra>"
      ) %>%
        layout(
          title = list(
            text = "Nationwide Health Infrastructure Basic Amenities",
            font = list(size = 16)
          ),
          xaxis = list(
            title = "Proportion (%)",
            range = c(0, 100),
            ticksuffix = "%"
          ),
          yaxis = list(
            title = "",
            tickfont = list(size = 10)
          ),
          margin = list(l = 250, r = 50, t = 80, b = 50),
          height = 600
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

      # Get selected indicator name
      selected_name <- ifelse(
        is.null(input$indicator_filter),
        "Electronic health information system",
        indicator_names[[input$indicator_filter]]
      )

      plot_ly(
        data = county_summary,
        x = ~proportion,
        y = ~reorder(county, proportion),
        type = "bar",
        orientation = "h",
        marker = list(color = "#2E86AB"),
        text = ~paste0(round(proportion, 0), "%"),
        textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>%{x:.1f}%<extra></extra>"
      ) %>%
        layout(
          title = list(
            text = paste("Proportion (%) -", selected_name),
            font = list(size = 14)
          ),
          xaxis = list(
            title = "Proportion (%)",
            range = c(0, max(100, max(county_summary$proportion) * 1.1)),
            ticksuffix = "%"
          ),
          yaxis = list(
            title = "",
            tickfont = list(size = 9)
          ),
          margin = list(l = 150, r = 50, t = 60, b = 50),
          height = 700
        )
    })

    # County table
    output$county_table <- DT::renderDataTable({
      data <- filtered_data()

      county_data <- data %>%
        group_by(county) %>%
        summarise(
          `Proportion (%)` = round(mean(proportion, na.rm = TRUE), 1),
          `Facilities with Indicator` = sum(facilities_count, na.rm = TRUE),
          `Total Facilities` = sum(total_facilities, na.rm = TRUE)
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
