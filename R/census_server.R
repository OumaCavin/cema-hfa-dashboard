# Kenya Health Facility Census Server Module
# Author: Cavin Otieno

censusTabServer <- function(id, census_data, county_list, facility_types) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Update filter choices based on data
    observe({
      updateSelectInput(session, "select_county", choices = c("All Counties" = "All", county_list))
      updateSelectInput(session, "services_county", choices = c("All Counties" = "All", county_list))
      updateSelectInput(session, "infra_county", choices = c("All Counties" = "All", county_list))
      updateSelectInput(session, "loc_county", choices = c("All Counties" = "All", county_list))
      updateSelectInput(session, "hr_county", choices = c("All Counties" = "All", county_list))
      updateSelectInput(session, "equip_county", choices = c("All Counties" = "All", county_list))
    })

    # Filter data based on selections
    filtered_data <- reactive({
      data <- census_data
      if (!is.null(input$select_county) && input$select_county != "All") {
        data <- data %>% filter(county == input$select_county)
      }
      if (!is.null(input$facility_level) && input$facility_level != "All") {
        data <- data %>% filter(level == input$facility_level)
      }
      data
    })

    # ========== SUMMARY TAB OUTPUTS ==========

    # Map title for county map
    output$county_map_title <- renderText({
      if (is.null(input$select_county) || input$select_county == "All") {
        return("All Counties")
      }
      paste(input$select_county, "County")
    })

    # Kenya Overview Map (All Facilities)
    output$kenya_overview_map <- renderLeaflet({
      facilities <- census_data
      leaflet() %>%
        addTiles() %>%
        setView(lng = 37.9062, lat = -0.0236, zoom = 6) %>%
        addCircleMarkers(
          data = facilities,
          lng = ~longitude,
          lat = ~latitude,
          radius = 3,
          color = "#333333",
          fillOpacity = 0.6,
          clusterOptions = markerClusterOptions()
        )
    })

    # Ownership Filtered Map
    output$ownership_map <- renderLeaflet({
      req(input$select_owner)
      facilities <- census_data %>% filter(ownership %in% input$select_owner)
      colors <- c(
        "Government" = "#2E86AB",
        "Private" = "#2E7D32",
        "FBO" = "#7B1FA2",
        "NGO" = "#C73E1D"
      )
      leaflet() %>%
        addTiles() %>%
        setView(lng = 37.9062, lat = -0.0236, zoom = 6) %>%
        addCircleMarkers(
          data = facilities,
          lng = ~longitude,
          lat = ~latitude,
          radius = 4,
          color = colors[facilities$ownership],
          fillOpacity = 0.7,
          clusterOptions = markerClusterOptions()
        ) %>%
        addLegend(
          position = "bottomright",
          colors = unname(colors),
          labels = names(colors),
          title = "Ownership"
        )
    })

    # County Zoomed Map
    output$county_map <- renderLeaflet({
      county_data <- census_data
      if (!is.null(input$select_county) && input$select_county != "All") {
        county_data <- county_data %>% filter(county == input$select_county)
      }
      if (!is.null(input$select_owner)) {
        county_data <- county_data %>% filter(ownership %in% input$select_owner)
      }

      leaflet() %>%
        addTiles() %>%
        setView(lng = mean(county_data$longitude, na.rm = TRUE),
                lat = mean(county_data$latitude, na.rm = TRUE),
                zoom = 10) %>%
        addCircleMarkers(
          data = county_data,
          lng = ~longitude,
          lat = ~latitude,
          radius = 5,
          color = "#2E86AB",
          fillOpacity = 0.8,
          popup = ~paste(facility_name, "<br>", county, "<br>", ownership)
        )
    })

    # Total Facilities by County Chart
    output$total_facilities_chart <- renderPlotly({
      county_summary <- census_data %>%
        count(county, wt = 1, sort = TRUE) %>%
        head(47)

      plot_ly(county_summary, x = ~n, y = ~reorder(county, n), type = "bar",
              orientation = "h", marker = list(color = "#2E86AB"),
              text = ~n, textposition = "auto") %>%
        layout(title = "Total Number of Health Facilities Across Counties",
               xaxis = list(title = "Number of Facilities"),
               yaxis = list(title = "County", tickfont = list(size = 8)),
               margin = list(l = 150))
    })

    # Ownership by County Chart
    output$ownership_county_chart <- renderPlotly({
      county_ownership <- census_data %>%
        count(county, ownership, wt = 1) %>%
        filter(ownership %in% c("Government", "Private", "FBO", "NGO"))

      plot_ly(county_ownership, x = ~reorder(county, n), y = ~n, color = ~ownership,
              type = "bar", colors = c("#2E86AB", "#2E7D32", "#7B1FA2", "#C73E1D")) %>%
        layout(title = "Number of Health Facilities by Ownership",
               xaxis = list(title = "County", tickangle = -45),
               yaxis = list(title = "Number of Facilities"),
               barmode = "stack",
               legend = list(title = list(text = "Ownership")))
    })

    # ========== REGULATORY BODIES OUTPUTS ==========

    output$regulatory_chart <- renderPlotly({
      data <- data.frame(
        body = c("Kenya Medical Practitioners and Dentists Council",
                 "Kenya Nursing Council",
                 "Clinical Officers Council",
                 "Pharmacy and Poisons Board",
                 "Medical Laboratory Technicians Council",
                 "Radiation Protection Board"),
        registered = c(8920, 15420, 6200, 4500, 2800, 650)
      )

      plot_ly(data, x = ~registered, y = ~reorder(body, registered), type = "bar",
              orientation = "h", marker = list(color = "#2E86AB"),
              text = ~registered, textposition = "auto") %>%
        layout(title = "Health Professionals Registered by Regulatory Body",
               xaxis = list(title = "Number Registered"),
               yaxis = list(title = ""))
    })

    output$registration_chart <- renderPlotly({
      data <- data.frame(
        status = c("Fully Registered", "Provisionally Registered", "Pending", "Expired"),
        count = c(8500, 1200, 450, 180)
      )

      plot_ly(data, labels = ~status, values = ~count, type = "pie",
             marker = list(colors = c("#28A745", "#F18F01", "#E91E63", "#C73E1D")),
             textinfo = "label+percent") %>%
        layout(title = "Facility Registration Status")
    })

    # ========== FACILITY CATEGORIES OUTPUTS ==========

    output$category_pie_chart <- renderPlotly({
      data <- data.frame(
        category = c("Health Centre", "Dispensary", "Medical Clinic",
                     "Hospital", "Nursing Home", "Laboratory"),
        count = c(4200, 3800, 2200, 1200, 650, 325)
      )

      plot_ly(data, labels = ~category, values = ~count, type = "pie",
             marker = list(colors = c("#2E86AB", "#A23B72", "#F18F01", "#28A745", "#C73E1D", "#9575CD")),
             textinfo = "label+percent+value") %>%
        layout(title = "Health Facilities by Category")
    })

    output$category_bar_chart <- renderPlotly({
      data <- data.frame(
        category = c("Health Centre", "Dispensary", "Medical Clinic",
                     "Hospital", "Nursing Home", "Laboratory"),
        count = c(4200, 3800, 2200, 1200, 650, 325)
      )

      plot_ly(data, x = ~reorder(category, count), y = ~count, type = "bar",
              marker = list(color = "#A23B72"), text = ~count, textposition = "auto") %>%
        layout(title = "Health Facilities by Category",
               xaxis = list(title = "Category", tickangle = -45),
               yaxis = list(title = "Count"))
    })

    # ========== COMPLETION RATE OUTPUTS ==========

    output$completion_summary_chart <- renderPlotly({
      data <- data.frame(
        status = c("Completed", "In Progress", "Not Started", "Pending Verification"),
        count = c(9875, 1850, 520, 130)
      )

      plot_ly(data, x = ~status, y = ~count, type = "bar",
              marker = list(color = c("#28A745", "#F18F01", "#C73E1D", "#9575CD")),
              text = ~count, textposition = "auto") %>%
        layout(title = "Assessment Completion Status",
               xaxis = list(title = ""),
               yaxis = list(title = "Number of Facilities"))
    })

    output$completion_detail_table <- DT::renderDataTable({
      county_data <- census_data %>%
        group_by(county) %>%
        summarise(
          `Total Facilities` = n(),
          `Completed` = sum(completion_status == "Completed", na.rm = TRUE),
          `In Progress` = sum(completion_status == "In Progress", na.rm = TRUE),
          `Completion Rate` = round(sum(completion_status == "Completed", na.rm = TRUE) / n() * 100, 1)
        ) %>%
        arrange(desc(`Completion Rate`))

      DT::datatable(
        county_data,
        options = list(
          pageLength = 20,
          scrollX = TRUE,
          dom = "Bfrtip",
          buttons = list("copy", "csv")
        ),
        rownames = FALSE,
        class = "stripe hover"
      )
    })

    # ========== HEALTH SERVICES OUTPUTS ==========

    output$phc_chart <- renderPlotly({
      data <- data.frame(
        service = c("Outpatient Services", "MCH/FP", "Immunization", "Health Education",
                    "Nutrition Services", "School Health", "Community Health"),
        availability = c(95, 88, 92, 78, 72, 45, 82)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#2E86AB"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Primary Health Care Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$inpatient_chart <- renderPlotly({
      data <- data.frame(
        service = c("General Wards", "Maternity", "Pediatric", "Surgical", "Medical", "ICU"),
        availability = c(78, 72, 68, 42, 65, 15)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#A23B72"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Inpatient Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$specialized_chart <- renderPlotly({
      data <- data.frame(
        service = c("Internal Medicine", "Surgery", "Pediatrics", "Obstetrics/Gynecology",
                    "Psychiatry", "Dermatology", "Orthopedics"),
        availability = c(45, 38, 52, 48, 18, 22, 28)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#F18F01"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Specialized Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$lab_chart <- renderPlotly({
      data <- data.frame(
        service = c("Clinical Chemistry", "Hematology", "Microbiology", "Parasitology",
                    "Blood Transfusion", "Rapid Tests"),
        availability = c(72, 68, 55, 78, 45, 88)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#28A745"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Laboratory Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$pharmacy_chart <- renderPlotly({
      data <- data.frame(
        service = c("Dispensing", "Compound", "IV Admixture", "Clinical Pharmacy",
                    "Pharmacy Store", "Cold Chain"),
        availability = c(92, 35, 22, 48, 85, 78)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#C73E1D"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Pharmacy Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$radiology_chart <- renderPlotly({
      data <- data.frame(
        service = c("X-Ray", "Ultrasound", "CT Scan", "MRI", "Mammography", "Fluoroscopy"),
        availability = c(52, 68, 8, 5, 12, 8)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#9575CD"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Radiology Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$mortuary_chart <- renderPlotly({
      data <- data.frame(
        service = c("Body Storage", "Mortuary Fridge", "Embalming", "Post-mortem"),
        availability = c(35, 28, 12, 8)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#795548"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Mortuary Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$critical_care_chart <- renderPlotly({
      data <- data.frame(
        service = c("ICU Beds", "HDU Beds", "Ventilators", "Cardiac Monitors", "Defibrillators"),
        availability = c(15, 22, 12, 28, 35)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#00ACC1"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Critical Care Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$renal_chart <- renderPlotly({
      data <- data.frame(
        service = c("Dialysis Machines", "Dialysis Water System", "Dialysis Staff", "Hepatitis Screening"),
        availability = c(8, 5, 12, 35)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#AB47BC"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Renal/Dialysis Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$theatre_chart <- renderPlotly({
      data <- data.frame(
        service = c("Major Theatre", "Minor Theatre", "Anesthesia Equipment", "Surgical Instruments"),
        availability = c(25, 45, 38, 52)
      )

      plot_ly(data, x = ~availability, y = ~reorder(service, availability), type = "bar",
              orientation = "h", marker = list(color = "#FF7043"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Theatre Services Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    # ========== INFRASTRUCTURE OUTPUTS ==========

    output$building_chart <- renderPlotly({
      data <- data.frame(
        item = c("Permanent Structure", "Semi-Permanent", "Temporary Structure",
                 "Adequate Space", "Disabled Access", "Fire Exit"),
        availability = c(75, 15, 10, 62, 35, 28)
      )

      plot_ly(data, x = ~availability, y = ~reorder(item, availability), type = "bar",
              orientation = "h", marker = list(color = "#A23B72"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Building Structure Assessment",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$water_chart <- renderPlotly({
      data <- data.frame(
        item = c("Piped Water", "Water Tank", "Borehole", "Rainwater", "Water Quality Tested"),
        availability = c(68, 52, 35, 18, 42)
      )

      plot_ly(data, x = ~availability, y = ~reorder(item, availability), type = "bar",
              orientation = "h", marker = list(color = "#2E86AB"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Water and Sanitation Assessment",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$power_chart <- renderPlotly({
      data <- data.frame(
        item = c("Grid Electricity", "Generator", "Solar Power", "Inverter", "Power Backup"),
        availability = c(85, 48, 22, 35, 55)
      )

      plot_ly(data, x = ~availability, y = ~reorder(item, availability), type = "bar",
              orientation = "h", marker = list(color = "#F18F01"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Power Supply Assessment",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$communication_chart <- renderPlotly({
      data <- data.frame(
        item = c("Telephone", "Mobile Phone", "Internet", "Computer", "Radio"),
        availability = c(72, 95, 45, 52, 68)
      )

      plot_ly(data, x = ~availability, y = ~reorder(item, availability), type = "bar",
              orientation = "h", marker = list(color = "#28A745"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Communication Facilities Assessment",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    output$waste_chart <- renderPlotly({
      data <- data.frame(
        item = c("Waste Segregation", "Incinerator", "Placenta Pit", "Sharps Container",
                 "Waste Pit", "Medical Waste Management"),
        availability = c(55, 35, 42, 78, 58, 48)
      )

      plot_ly(data, x = ~availability, y = ~reorder(item, availability), type = "bar",
              orientation = "h", marker = list(color = "#795548"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Waste Management Assessment",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = ""))
    })

    # ========== LEVEL OF CARE OUTPUTS ==========

    output$level_pie_chart <- renderPlotly({
      data <- data.frame(
        level = c("Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
        count = c(5500, 4000, 2000, 800, 75)
      )

      plot_ly(data, labels = ~level, values = ~count, type = "pie",
             marker = list(colors = c("#E3F2FD", "#F3E5F5", "#FFF3E0", "#E8F5E9", "#FFCDD2")),
             textinfo = "label+percent+value") %>%
        layout(title = "Facilities by Level of Care")
    })

    output$level_bar_chart <- renderPlotly({
      data <- data.frame(
        level = c("Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
        count = c(5500, 4000, 2000, 800, 75)
      )

      plot_ly(data, x = ~reorder(level, count), y = ~count, type = "bar",
              marker = list(color = "#28A745"), text = ~count, textposition = "auto") %>%
        layout(title = "Facilities by Level of Care",
               xaxis = list(title = "Level of Care"),
               yaxis = list(title = "Number of Facilities"))
    })

    # ========== HUMAN RESOURCE OUTPUTS ==========

    output$total_staff <- renderText({
      format(sum(census_data$staff_count, na.rm = TRUE), big.mark = ",")
    })

    output$avg_staff_per_facility <- renderText({
      round(mean(census_data$staff_count, na.rm = TRUE), 1)
    })

    output$vacancy_rate <- renderText({
      paste0(round(15.5, 1), "%")
    })

    output$hr_distribution_chart <- renderPlotly({
      data <- data.frame(
        profession = c("Nurses", "Clinical Officers", "Medical Officers", "Pharmacists",
                        "Lab Technologists", "Administrative", "Support Staff"),
        count = c(28500, 15200, 8500, 4200, 5800, 6800, 15200)
      )

      plot_ly(data, x = ~count, y = ~reorder(profession, count), type = "bar",
              orientation = "h", marker = list(color = "#F18F01"),
              text = ~count, textposition = "auto") %>%
        layout(title = "Health Workforce Distribution",
               xaxis = list(title = "Number of Staff"),
               yaxis = list(title = "Professional Category"))
    })

    # ========== EQUIPMENT OUTPUTS ==========

    output$equipment_availability_chart <- renderPlotly({
      data <- data.frame(
        equipment = c("Stethoscope", "BP Apparatus", "Weighing Scale", "Thermometer",
                     "Microscope", "Refrigerator", "Autoclave", "Wheelchair",
                     "Delivery Kit", "Oxygen Cylinder"),
        availability = c(95, 92, 88, 98, 65, 82, 58, 45, 78, 52)
      )

      plot_ly(data, x = ~availability, y = ~reorder(equipment, availability), type = "bar",
              orientation = "h", marker = list(color = "#C73E1D"),
              text = ~paste0(availability, "%"), textposition = "auto") %>%
        layout(title = "Medical Equipment Availability",
               xaxis = list(title = "Availability (%)", range = c(0, 100)),
               yaxis = list(title = "Equipment"))
    })
  })
}
