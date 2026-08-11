# Basic Amenities Module UI
# Author: Cavin Otieno

basicAmenitiesTabUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Sub-tabs
    div(
      class = "container-fluid",
      style = "background-color: #f8f9fa; padding: 15px; margin-bottom: 10px;",
      div(
        class = "row",
        div(
          class = "col-md-12",
          strong("Health Facility Infrastructure Basic Amenities"),
          tags$hr()
        )
      )
    ),

    # Main content
    div(
      class = "container-fluid",

      # Filters row
      div(
        class = "row",
        style = "margin-bottom: 20px;",

        # Select Group dropdown
        div(
          class = "col-md-4",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Select Group")
            ),
            div(
              class = "panel-body",
              selectInput(
                ns("group_filter"),
                "",
                choices = c(
                  "Infrastructure" = "infrastructure",
                  "Fire safety/Risk/Security/Disaster management" = "fire_safety",
                  "Utilities" = "utilities",
                  "Registration/Training" = "registration"
                ),
                selected = "infrastructure",
                width = "100%"
              )
            )
          )
        ),

        # Select Name dropdown
        div(
          class = "col-md-8",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Select Indicator")
            ),
            div(
              class = "panel-body",
              selectInput(
                ns("indicator_filter"),
                "",
                choices = c(
                  "Reliable power source" = "power_source",
                  "Security mechanism in place" = "security",
                  "Reliable water source" = "water_source",
                  "Report through DHIS" = "dhis",
                  "Adequate signage" = "signage",
                  "Handwashing proximity" = "handwashing",
                  "Gender ablution" = "gender_ablution",
                  "Adequate staff toilets" = "staff_toilets",
                  "Service charter" = "service_charter",
                  "Fire control mechanism" = "fire_control",
                  "License displayed" = "license",
                  "Disability friendly infrastructure" = "disability_access",
                  "Disaster team" = "disaster_team",
                  "Disaster/Emergency management plan" = "emergency_plan",
                  "Backup power supply" = "backup_power",
                  "NHIF registered/Accredited" = "nhif",
                  "Electronic health information system" = "ehrs",
                  "Staff quarters" = "staff_quarters",
                  "Public health office" = "public_health_office",
                  "GBV case management room" = "gbv_room",
                  "On call duty rooms" = "oncall_rooms",
                  "Training centre for medical specialist" = "training_centre"
                ),
                selected = "ehrs",
                width = "100%"
              )
            )
          )
        )
      ),

      # National overview chart
      div(
        class = "row",
        style = "margin-bottom: 30px;",
        div(
          class = "col-md-12",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Nationwide Health Infrastructure Basic Amenities")
            ),
            div(
              class = "panel-body",
              plotlyOutput(ns("national_chart"), height = "600px")
            )
          )
        )
      ),

      # County breakdown chart
      div(
        class = "row",
        div(
          class = "col-md-12",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("County-Level Breakdown: Selected Indicator")
            ),
            div(
              class = "panel-body",
              plotlyOutput(ns("county_chart"), height = "700px")
            )
          )
        )
      ),

      # Data table
      div(
        class = "row",
        style = "margin-top: 20px;",
        div(
          class = "col-md-12",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Detailed County Data")
            ),
            div(
              class = "panel-body",
              DT::dataTableOutput(ns("county_table"))
            )
          )
        )
      )
    )
  )
}
